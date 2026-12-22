//! What an argument that states no mode does to its variable. See
//! `docs/design/class-members.md`, "What a call does to its arguments".
//!
//! The resolve pass applies a stated mode itself. It leaves the other calls open, because the
//! mode is then the one of the declaration that the call reaches, and the argument types can be
//! needed to say which one that is.

use std::borrow::Cow;

use oxabl_ast::{AstPools, ExprId, ExprList, ExpressionKind, NodeId, ParameterDirection};
use smallvec::SmallVec;

use crate::builtin::{BuiltinMemberKind, BuiltinTypeId, Catalog};
use crate::coercion::ClassLattice;
use crate::overload::{Fit, fit};
use crate::signature::{CallParam, ParamMode};
use crate::symbol::{Overload, Overloads, SymbolTable};
use crate::{NodeIndexVec, Resolution, ResolvedType, SymbolFlags, SymbolId, SymbolKind};

/// A call with an argument that states no mode and that a callee could write.
#[derive(Debug, Clone, Copy)]
pub(crate) struct OpenCall {
    /// The node of the call or `NEW` expression.
    pub(crate) call: NodeId,
    /// The receiver of a method call written with `:`.
    pub(crate) receiver: Option<ExprId>,
    pub(crate) arguments: ExprList,
}

pub(crate) type OpenCalls = SmallVec<[OpenCall; 2]>;

/// The node that an argument writes when the callee writes it back: the variable, field or
/// property, without any subscript. `None` for a value that nothing can write.
pub(crate) fn written_node(pools: &AstPools, argument: ExprId) -> Option<NodeId> {
    let mut expr = pools.expr(argument);
    loop {
        match expr.kind {
            ExpressionKind::ArrayAccess { array, .. } => expr = pools.expr(array),
            ExpressionKind::Identifier(_)
            | ExpressionKind::FieldAccess { .. }
            | ExpressionKind::MemberAccess { .. } => return Some(expr.id),
            _ => return None,
        }
    }
}

/// What the callee does with one argument.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Passing {
    Input,
    Output,
    /// Read and written, or not known: both are counted, so that no finding is a guess.
    Either,
}

impl Passing {
    fn of(mode: ParamMode) -> Passing {
        match mode {
            ParamMode::Input => Passing::Input,
            ParamMode::Output => Passing::Output,
            ParamMode::InputOutput => Passing::Either,
        }
    }
}

/// Where the modes of an open call come from. Finding it allocates nothing.
enum Source<'a> {
    /// Every argument is an input.
    Input,
    Unknown,
    /// A user function that writes back.
    Function(&'a [ParamMode]),
    /// The constructors of a built-in class.
    Constructors(BuiltinTypeId),
    Methods(Overloads<'a>),
}

/// Whether [`settle`] has something to do for `call`: `false` when the resolve pass can already
/// say that the callee writes back no argument.
pub(crate) fn may_write_back(
    pools: &AstPools,
    symbols: &SymbolTable,
    references: &NodeIndexVec<Resolution>,
    types: &NodeIndexVec<ResolvedType>,
    call: &OpenCall,
) -> bool {
    !matches!(
        source(pools, symbols, references, types, call),
        Source::Input
    )
}

/// What [`settle_call`] reads of a run.
struct Facts<'a> {
    pools: &'a AstPools,
    symbols: &'a SymbolTable,
    references: &'a NodeIndexVec<Resolution>,
    types: &'a NodeIndexVec<ResolvedType>,
}

/// Settle the open calls of the resolve pass, which counted each of their arguments as read.
/// `types` holds the argument types when the type check ran.
pub(crate) fn settle(
    pools: &AstPools,
    symbols: &mut SymbolTable,
    references: &NodeIndexVec<Resolution>,
    types: &NodeIndexVec<ResolvedType>,
) {
    let calls = symbols.take_open_calls();
    let mut writes: Vec<(SymbolId, Passing)> = Vec::new();
    let facts = Facts {
        pools,
        symbols,
        references,
        types,
    };
    for call in &calls {
        settle_call(&facts, call, &mut writes);
    }
    for (sym, passing) in writes {
        // A system handle and a built-in type keep no fact of a file.
        let Some(symbol) = symbols.arena_mut(sym) else {
            continue;
        };
        if passing == Passing::Output {
            symbol.read_count = symbol.read_count.saturating_sub(1);
        }
        symbol.write_count = symbol.write_count.saturating_add(1);
        symbol.flags |= SymbolFlags::PASSED_AS_OUTPUT_ARG;
    }
}

fn settle_call(facts: &Facts<'_>, call: &OpenCall, writes: &mut Vec<(SymbolId, Passing)>) {
    let &Facts {
        pools,
        symbols,
        references,
        types,
    } = facts;
    let arguments = pools.exprs(call.arguments);
    let source = source(pools, symbols, references, types, call);
    let lists = match &source {
        Source::Constructors(class) => Some(constructor_lists(symbols, *class)),
        Source::Methods(set) => method_lists(symbols, *set),
        Source::Input | Source::Unknown | Source::Function(_) => None,
    };
    let viable = match &lists {
        Some(lists) => viable(pools, symbols, types, arguments, lists),
        None => SmallVec::new(),
    };
    for (at, &argument) in arguments.iter().enumerate() {
        if pools.argument_mode(argument).is_some() {
            continue;
        }
        let Some(node) = written_node(pools, argument) else {
            continue;
        };
        let Some(Resolution::Resolved(sym)) = references.get(node) else {
            continue;
        };
        let passing = match source {
            Source::Input => Passing::Input,
            Source::Unknown => Passing::Either,
            Source::Function(modes) if modes.len() == arguments.len() => Passing::of(modes[at]),
            Source::Function(_) => Passing::Either,
            Source::Constructors(_) | Source::Methods(_) => agreed(&viable, at),
        };
        if passing != Passing::Input {
            writes.push((*sym, passing));
        }
    }
}

/// The parameter lists that have the call's argument count, agree with each stated mode, and that
/// no argument type rules out.
fn viable<'l>(
    pools: &AstPools,
    symbols: &SymbolTable,
    types: &NodeIndexVec<ResolvedType>,
    arguments: &[ExprId],
    lists: &'l [Cow<'l, [CallParam]>],
) -> SmallVec<[&'l [CallParam]; 4]> {
    let lattice = ClassLattice::new(symbols);
    lists
        .iter()
        .map(|list| &**list)
        .filter(|list| list.len() == arguments.len())
        .filter(|list| {
            list.iter().zip(arguments).all(|(param, &argument)| {
                let stated_agrees = pools
                    .argument_mode(argument)
                    .is_none_or(|stated| param.mode == mode_of(stated));
                let ty = types
                    .get(pools.expr(argument).id)
                    .unwrap_or(&ResolvedType::Unknown);
                stated_agrees && fit(param, ty, lattice) != Fit::No
            })
        })
        .collect()
}

fn mode_of(direction: ParameterDirection) -> ParamMode {
    match direction {
        ParameterDirection::Input | ParameterDirection::Return => ParamMode::Input,
        ParameterDirection::Output => ParamMode::Output,
        ParameterDirection::InputOutput => ParamMode::InputOutput,
    }
}

/// What every list of `viable` does with position `at`.
fn agreed(viable: &[&[CallParam]], at: usize) -> Passing {
    let mut modes = viable.iter().map(|list| Passing::of(list[at].mode));
    let Some(first) = modes.next() else {
        return Passing::Either;
    };
    if modes.all(|mode| mode == first) {
        first
    } else {
        Passing::Either
    }
}

fn source<'s>(
    pools: &AstPools,
    symbols: &'s SymbolTable,
    references: &NodeIndexVec<Resolution>,
    types: &NodeIndexVec<ResolvedType>,
    call: &OpenCall,
) -> Source<'s> {
    let Some(Resolution::Resolved(sym)) = references.get(call.call) else {
        return match call.receiver {
            Some(receiver) if is_handle(pools, symbols, references, types, receiver) => {
                Source::Input
            }
            _ => Source::Unknown,
        };
    };
    let sym = *sym;
    let symbol = symbols.get(sym);
    if call.receiver.is_none() {
        match symbol.kind {
            SymbolKind::Class | SymbolKind::Interface => return constructors(symbols, sym),
            // In an item list, `x (y)` is the value `x` and the next item.
            SymbolKind::Variable | SymbolKind::Parameter | SymbolKind::Property => {
                return Source::Input;
            }
            SymbolKind::Function => {
                if !symbols.is_method(sym) && symbol.declaration != NodeId::DUMMY {
                    return symbols
                        .write_back_modes(sym)
                        .map_or(Source::Input, Source::Function);
                }
            }
            _ => return Source::Unknown,
        }
    }
    // A marked call has candidates that may be incomplete.
    if symbols.is_untyped_member(call.call) {
        return Source::Unknown;
    }
    let set = symbols.overloads(sym);
    if set
        .iter()
        .all(|overload| takes_only_input(symbols, overload))
    {
        return Source::Input;
    }
    Source::Methods(set)
}

fn takes_only_input(symbols: &SymbolTable, overload: Overload) -> bool {
    match overload {
        Overload::Symbol(sym) => symbols
            .method_params(sym)
            .is_some_and(|params| params.iter().all(|param| param.mode == ParamMode::Input)),
        Overload::Row(row) => {
            let catalog = Catalog::shipped();
            !row.is_docs_only()
                && row.is_method()
                && catalog
                    .member(row.member())
                    .params()
                    .all(|param| param.mode == ParamMode::Input)
        }
    }
}

/// The parameter list of each method of `set`, or `None` when one is not known.
fn method_lists<'s>(
    symbols: &'s SymbolTable,
    set: Overloads<'s>,
) -> Option<SmallVec<[Cow<'s, [CallParam]>; 4]>> {
    let mut lists = SmallVec::new();
    for overload in set.iter() {
        if let Overload::Row(row) = overload
            && row.is_docs_only()
        {
            // A row that only the documentation lists has no runtime signature.
            if set.len() > 1 {
                continue;
            }
            return None;
        }
        lists.push(symbols.overload_params(overload, set.receiver())?);
    }
    Some(lists)
}

/// The constructors of the class `sym`, when they are the built-in ones. A class of the file or
/// of the workspace records no constructor.
fn constructors(symbols: &SymbolTable, sym: SymbolId) -> Source<'_> {
    let Some(class) = symbols.builtin_class(sym) else {
        return Source::Unknown;
    };
    let catalog = Catalog::shipped();
    if !catalog.ty(class).is_complete()
        || catalog
            .constructors(class)
            .into_iter()
            .any(|id| catalog.member(id).is_docs_only())
    {
        return Source::Unknown;
    }
    let writes = catalog.constructors(class).into_iter().any(|id| {
        catalog
            .member(id)
            .params()
            .any(|param| param.mode != ParamMode::Input)
    });
    if writes {
        Source::Constructors(class)
    } else {
        Source::Input
    }
}

fn constructor_lists(
    symbols: &SymbolTable,
    class: BuiltinTypeId,
) -> SmallVec<[Cow<'_, [CallParam]>; 4]> {
    let catalog = Catalog::shipped();
    catalog
        .constructors(class)
        .into_iter()
        .map(|id| catalog.member(id))
        .filter(|member| !member.is_static() && member.kind() == BuiltinMemberKind::Constructor)
        .map(|constructor| {
            let params: Vec<CallParam> = constructor
                .params()
                .map(|param| crate::misfit::call_param(symbols, param))
                .collect();
            Cow::Owned(params)
        })
        .collect()
}

/// Whether the receiver is a handle. A method of a system object takes no `OUTPUT` argument
/// (compiler error 12898). A `COM-HANDLE` is not one.
fn is_handle(
    pools: &AstPools,
    symbols: &SymbolTable,
    references: &NodeIndexVec<Resolution>,
    types: &NodeIndexVec<ResolvedType>,
    receiver: ExprId,
) -> bool {
    let object = pools.expr(receiver);
    let handle = ResolvedType::Primitive(crate::PrimitiveTy::Handle);
    let Some(Resolution::Resolved(sym)) = references.get(object.id) else {
        return types.get(object.id) == Some(&handle);
    };
    let symbol = symbols.get(*sym);
    if symbol.kind == SymbolKind::BuiltIn {
        // Not every seeded name is a system handle.
        return !["this-object", "super", "com-self"]
            .iter()
            .any(|name| (*symbol.name).eq_ignore_ascii_case(name));
    }
    types.get(object.id).or(symbol.data_type.as_ref()) == Some(&handle)
}
