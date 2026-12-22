//! Calls of a built-in method, and `NEW` of a built-in class, that no overload can take
//! (`member-call-mismatch`), and member names that a built-in type does not have
//! (`unknown-member`). See `docs/design/builtin-classes.md`, "When the new rules stay silent":
//! one fact that oxabl does not know gives no answer.
//!
//! Both read the facts that the resolve and type-check passes left: the overload set of a
//! call, the type of its receiver and of its arguments, and the reason a member did not
//! resolve. They add the one reading of the catalog that the passes do not make: whether the
//! type is complete.

use crate::surface::ClassRef;
use oxabl_ast::{Expression, ExpressionKind, Identifier, Span};

use crate::builtin::{
    BuiltinMemberKind, BuiltinParam, BuiltinShape, BuiltinType, BuiltinTypeId, Catalog, Tail,
};
use crate::coercion::ClassLattice;
use std::borrow::Cow;

use crate::overload::reachable_overloads;
use crate::row_types::wrap_builtin_extent;
use crate::signature::{CallParam, CallParamKind, ParamMode};
use crate::symbol::{Overload, SymbolTable};
use crate::{
    AnalysisContext, ClassKind, Resolution, ResolvedType, Semantic, SymbolId, UnresolvedReason,
};

/// A call that no overload of a built-in member or constructor can take.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallMisfit {
    /// The built-in type of the receiver, or the class of the `NEW`.
    pub class: BuiltinTypeId,
    /// The method as documented; `None` for a `NEW`.
    pub member: Option<&'static str>,
    pub kind: MisfitKind,
    /// The whole call or `NEW` expression.
    pub span: Span,
}

/// Why no overload takes the call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MisfitKind {
    /// No overload has this number of arguments.
    Count {
        passed: usize,
        /// The numbers of arguments that the overloads take, ascending.
        taken: Vec<usize>,
    },
    /// Each overload with this number of arguments has one whose type never converts.
    Types {
        /// The argument types, in order.
        arguments: Vec<ResolvedType>,
        /// Where every such overload stops first. `None` when they stop at different
        /// arguments.
        stop: Option<TypeStop>,
    },
    /// Each overload with this number of arguments refuses an argument: a constant stands at
    /// an `OUTPUT` or `INPUT-OUTPUT` position of one of them, and the types rule out the
    /// others. `position` counts from 1 and names the first such position.
    Mode { position: usize, mode: ParamMode },
}

/// The first argument that no overload with the number of arguments of the call takes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeStop {
    /// Counts from 1.
    pub position: usize,
    /// What the overloads take there, each once.
    pub wanted: Vec<CallParamKind>,
}

/// A member name that a complete built-in type does not have.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnknownBuiltinMember {
    /// The built-in type of the receiver.
    pub class: BuiltinTypeId,
    /// The member name in the source.
    pub span: Span,
    /// The member is written with parentheses.
    pub call: bool,
    /// The receiver is the name of the type, not a value of it.
    pub by_type_name: bool,
}

/// The misfit of the call or `NEW` at `expr`, when every fact it needs is known: the receiver
/// or class is a built-in type that the catalog has whole, no row of the name is a
/// documentation-only row, no argument is an include or a preprocessor reference that did not
/// expand, and the file is not an include analysed alone.
pub fn builtin_call_misfit(
    sem: &Semantic,
    ctx: &AnalysisContext,
    expr: &Expression,
) -> Option<CallMisfit> {
    if ctx.builtin_catalog_behind
        || ctx.source_context.is_include_fragment()
        || has_unexpanded_text(ctx, expr)
    {
        return None;
    }
    match expr.kind {
        ExpressionKind::MethodCall {
            object, arguments, ..
        } => method_misfit(sem, ctx, expr, object, arguments),
        ExpressionKind::New { arguments, .. } => new_misfit(sem, ctx, expr, arguments),
        _ => None,
    }
}

fn method_misfit(
    sem: &Semantic,
    ctx: &AnalysisContext,
    expr: &Expression,
    object: oxabl_ast::ExprId,
    arguments: oxabl_ast::ExprList,
) -> Option<CallMisfit> {
    let Some(Resolution::Resolved(anchor)) = sem.references.get(expr.id) else {
        return None;
    };
    let class = receiver_builtin(sem, ctx, object)?;
    let catalog = Catalog::shipped();
    if !catalog.ty(class).is_complete() {
        return None;
    }
    let set = sem.symbols.overloads(*anchor);
    let mut member = None;
    let mut owned: Vec<Cow<'_, [CallParam]>> = Vec::with_capacity(set.len());
    for overload in set.iter() {
        let Overload::Row(row) = overload else {
            return None;
        };
        let view = catalog.member(row.member());
        if view.is_docs_only() || view.kind() != BuiltinMemberKind::Method {
            return None;
        }
        member = member.or(Some(view.name()));
        owned.push(sem.symbols.overload_params(overload, set.receiver())?);
    }
    let lists: Vec<&[CallParam]> = owned.iter().map(|list| &**list).collect();
    let args = argument_types(sem, ctx, arguments);
    let constants = constant_arguments(ctx, arguments);
    let found = judge(&lists, &args, &constants, ClassLattice::new(&sem.symbols))?;
    // A set with static and instance candidates, or an open one, is judged by count alone.
    if !matches!(found, Verdict::Count { .. }) && sem.symbols.is_untyped_member(expr.id) {
        return None;
    }
    Some(misfit(class, member, found, args, expr.span))
}

fn new_misfit(
    sem: &Semantic,
    ctx: &AnalysisContext,
    expr: &Expression,
    arguments: oxabl_ast::ExprList,
) -> Option<CallMisfit> {
    let Some(Resolution::Resolved(sym)) = sem.references.get(expr.id) else {
        return None;
    };
    let class = sem.symbols.builtin_class(*sym)?;
    let catalog = Catalog::shipped();
    let view = catalog.ty(class);
    // A class that cannot be instantiated is reported by the compiler, for any arguments.
    if !view.is_complete() || !view.can_new() {
        return None;
    }
    let mut lists: Vec<Vec<CallParam>> = Vec::new();
    for id in catalog.constructors(class) {
        let ctor = catalog.member(id);
        if ctor.is_docs_only() {
            return None;
        }
        if ctor.is_static() || ctor.kind() != BuiltinMemberKind::Constructor {
            continue;
        }
        lists.push(ctor.params().map(|p| call_param(&sem.symbols, p)).collect());
    }
    let lists: Vec<&[CallParam]> = lists.iter().map(Vec::as_slice).collect();
    let args = argument_types(sem, ctx, arguments);
    let constants = constant_arguments(ctx, arguments);
    let found = judge(&lists, &args, &constants, ClassLattice::new(&sem.symbols))?;
    Some(misfit(class, None, found, args, expr.span))
}

/// The member name that `expr` writes after a colon, when the receiver is a complete built-in
/// type and no namespace, role or level of the type has the name. A name that the type has as
/// another kind of member (a property called as a method) or that its access hides is a name it
/// has, and gives no finding.
pub fn unknown_builtin_member(
    sem: &Semantic,
    ctx: &AnalysisContext,
    expr: &Expression,
) -> Option<UnknownBuiltinMember> {
    let (object, member, call): (_, Identifier, bool) = match expr.kind {
        ExpressionKind::MemberAccess { object, member } => (object, member, false),
        ExpressionKind::MethodCall { object, method, .. } => (object, method, true),
        _ => return None,
    };
    if ctx.builtin_catalog_behind || ctx.source_context.is_include_fragment() {
        return None;
    }
    // The resolve pass records a member that no lookup reached, and nothing for a receiver whose
    // class it does not know.
    let Some(Resolution::Unresolved {
        reason: UnresolvedReason::PresentButUnusable,
        ..
    }) = sem.references.get(expr.id)
    else {
        return None;
    };
    let class = receiver_builtin(sem, ctx, object)?;
    let catalog = Catalog::shipped();
    let view = catalog.ty(class);
    if !view.is_complete() {
        return None;
    }
    if let Some(name) = catalog.member_name(ctx.pools.ident(member)) {
        let in_tail = |tail| !catalog.tail_named(tail, name).is_empty();
        if !catalog.members_named(class, name).is_empty()
            || in_tail(Tail::Object)
            || (view.kind() == ClassKind::Enum && in_tail(Tail::Enum))
            || (view.is_flags_enum() && in_tail(Tail::FlagsEnum))
        {
            return None;
        }
    }
    let by_type_name = matches!(
        sem.references.get(ctx.pools.expr(object).id),
        Some(Resolution::Resolved(sym)) if sem.symbols.builtin_class(*sym).is_some()
    );
    Some(UnknownBuiltinMember {
        class,
        span: member.span,
        call,
        by_type_name,
    })
}

/// A member that the resolve pass did not reach on a class of the workspace
/// or of this file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnreachedMember {
    /// The receiver's class: [`ClassRef::Local`] or [`ClassRef::Named`].
    pub class: ClassRef,
    /// The member name in the source.
    pub span: Span,
}

/// The member name that `expr` writes after a colon, when the resolve pass knew the class of
/// the receiver and reached no member of the name. It may be there and be hidden by its
/// access: whether a class has it is for the caller to read.
pub fn unreached_member(
    sem: &Semantic,
    ctx: &AnalysisContext,
    expr: &Expression,
) -> Option<UnreachedMember> {
    let (object, member): (_, Identifier) = match expr.kind {
        ExpressionKind::MemberAccess { object, member } => (object, member),
        ExpressionKind::MethodCall { object, method, .. } => (object, method),
        _ => return None,
    };
    if ctx.parse_recovered || ctx.source_context.is_include_fragment() {
        return None;
    }
    let Some(Resolution::Unresolved {
        reason: UnresolvedReason::PresentButUnusable,
        ..
    }) = sem.references.get(expr.id)
    else {
        return None;
    };
    // A removed reference may be a part of the name.
    let start = ctx.elided.partition_point(|&o| o < expr.span.start);
    if ctx.elided.get(start).is_some_and(|&o| o <= expr.span.end) {
        return None;
    }
    let object = ctx.pools.expr(object);
    let class = match (sem.types.get(object.id), sem.references.get(object.id)) {
        (Some(ResolvedType::Class(class)), _) => ClassRef::of(&sem.symbols, *class)?,
        (_, Some(Resolution::Resolved(sym))) => ClassRef::of(&sem.symbols, *sym)?,
        _ => return None,
    };
    (!matches!(class, ClassRef::Builtin(_))).then_some(UnreachedMember {
        class,
        span: member.span,
    })
}

/// How the arguments of a call fail to meet every overload of its set.
enum Verdict {
    Count { taken: Vec<usize> },
    Types { stop: Option<TypeStop> },
    Mode { position: usize, mode: ParamMode },
}

/// Whether no overload of `lists` can take the arguments, and why. `None` when one may take
/// them. Only a `No` fit removes an overload, so a type that oxabl is not sure of never makes a
/// finding. A constant never meets an `OUTPUT` or `INPUT-OUTPUT` parameter: it is no variable.
fn judge(
    lists: &[&[CallParam]],
    args: &[ResolvedType],
    constants: &[bool],
    lattice: ClassLattice<'_>,
) -> Option<Verdict> {
    if lists.is_empty() {
        return None;
    }
    let counted: Vec<&[CallParam]> = lists
        .iter()
        .copied()
        .filter(|list| list.len() == args.len())
        .collect();
    if counted.is_empty() {
        let mut taken: Vec<usize> = lists.iter().map(|list| list.len()).collect();
        taken.sort_unstable();
        taken.dedup();
        return Some(Verdict::Count { taken });
    }
    let possible = |lists: &[&[CallParam]]| {
        let params: Vec<_> = lists.iter().map(|&list| (Some(list), true)).collect();
        !reachable_overloads(&params, args, lattice)
            .possible
            .is_empty()
    };
    if !possible(&counted) {
        return Some(Verdict::Types {
            stop: type_stop(&counted, args, lattice),
        });
    }
    // The overloads that a constant does not rule out by mode.
    let mut refused_by_mode = None;
    let mut left: Vec<&[CallParam]> = Vec::with_capacity(counted.len());
    for list in counted {
        match constant_at_output(list, constants) {
            Some(refusal) => refused_by_mode = refused_by_mode.or(Some(refusal)),
            None => left.push(list),
        }
    }
    let (position, mode) = refused_by_mode?;
    (left.is_empty() || !possible(&left)).then_some(Verdict::Mode { position, mode })
}

/// The first position that each list of `counted` refuses, when it is one and the same.
fn type_stop(
    counted: &[&[CallParam]],
    args: &[ResolvedType],
    lattice: ClassLattice<'_>,
) -> Option<TypeStop> {
    let refused = |list: &[CallParam], at: usize| {
        let one = [(Some(&list[at..=at]), true)];
        reachable_overloads(&one, &args[at..=at], lattice)
            .possible
            .is_empty()
    };
    let mut position = None;
    let mut wanted: Vec<CallParamKind> = Vec::new();
    for list in counted {
        let at = (0..args.len()).find(|&at| refused(list, at))?;
        if position.is_some_and(|position| position != at) {
            return None;
        }
        position = Some(at);
        if !wanted.contains(&list[at].kind) {
            wanted.push(list[at].kind.clone());
        }
    }
    Some(TypeStop {
        position: position? + 1,
        wanted,
    })
}

/// The first position of `list` where a constant meets an `OUTPUT` or `INPUT-OUTPUT` value
/// parameter, counted from 1.
fn constant_at_output(list: &[CallParam], constants: &[bool]) -> Option<(usize, ParamMode)> {
    list.iter()
        .zip(constants)
        .enumerate()
        .find_map(|(at, (param, &constant))| {
            (constant
                && param.mode != ParamMode::Input
                && matches!(param.kind, CallParamKind::Value(_)))
            .then_some((at + 1, param.mode))
        })
}

fn misfit(
    class: BuiltinTypeId,
    member: Option<&'static str>,
    found: Verdict,
    args: Vec<ResolvedType>,
    span: Span,
) -> CallMisfit {
    CallMisfit {
        class,
        member,
        kind: match found {
            Verdict::Count { taken } => MisfitKind::Count {
                passed: args.len(),
                taken,
            },
            Verdict::Types { stop } => MisfitKind::Types {
                arguments: args,
                stop,
            },
            Verdict::Mode { position, mode } => MisfitKind::Mode { position, mode },
        },
        span,
    }
}

/// The built-in type that a receiver evaluates to, for sure: a value of it, or its type name. A
/// class of the workspace that inherits a built-in class is not one.
fn receiver_builtin(
    sem: &Semantic,
    ctx: &AnalysisContext,
    object: oxabl_ast::ExprId,
) -> Option<BuiltinTypeId> {
    let object = ctx.pools.expr(object);
    if let Some(ResolvedType::Class(class)) = sem.types.get(object.id)
        && let Some(ty) = sem.symbols.builtin_class(*class)
    {
        return Some(ty);
    }
    match sem.references.get(object.id) {
        Some(Resolution::Resolved(sym)) => sem.symbols.builtin_class(*sym),
        _ => None,
    }
}

fn argument_types(
    sem: &Semantic,
    ctx: &AnalysisContext,
    arguments: oxabl_ast::ExprList,
) -> Vec<ResolvedType> {
    ctx.pools
        .exprs(arguments)
        .iter()
        .map(|&a| {
            sem.types
                .get(ctx.pools.expr(a).id)
                .cloned()
                .unwrap_or(ResolvedType::Unknown)
        })
        .collect()
}

/// Whether each argument is a constant: a literal. A negated literal is not read as one, so it
/// never rules out an overload by mode.
fn constant_arguments(ctx: &AnalysisContext, arguments: oxabl_ast::ExprList) -> Vec<bool> {
    ctx.pools
        .exprs(arguments)
        .iter()
        .map(|&a| matches!(ctx.pools.expr(a).kind, ExpressionKind::Literal(_)))
        .collect()
}

/// A constructor parameter in this file's symbol space. A catalog type that the file has no
/// symbol for is `Unknown`, which never removes a candidate.
pub(crate) fn call_param(symbols: &SymbolTable, param: BuiltinParam) -> CallParam {
    let kind = match param.ty {
        BuiltinType::Shape(shape) => match shape {
            BuiltinShape::Table => CallParamKind::Table,
            BuiltinShape::TableHandle => CallParamKind::TableHandle,
            BuiltinShape::Dataset => CallParamKind::Dataset,
            BuiltinShape::DatasetHandle => CallParamKind::DatasetHandle,
            BuiltinShape::Buffer => CallParamKind::Buffer,
        },
        BuiltinType::Primitive(p, extent) => {
            CallParamKind::Value(wrap_builtin_extent(ResolvedType::Primitive(p), extent))
        }
        BuiltinType::Class(ty, extent) if !Catalog::shipped().ty(ty).is_generic() => {
            let class = symbol_of(symbols, ty).map_or(ResolvedType::Unknown, ResolvedType::Class);
            CallParamKind::Value(wrap_builtin_extent(class, extent))
        }
        _ => CallParamKind::Value(ResolvedType::Unknown),
    };
    CallParam {
        mode: param.mode,
        kind,
    }
}

/// The symbol that the file made for the built-in type `ty`, if it made one: one read of the map
/// of the symbol table.
fn symbol_of(symbols: &SymbolTable, ty: BuiltinTypeId) -> Option<SymbolId> {
    symbols.builtin_type_symbol(ty)
}

/// Whether an argument is an include or a preprocessor reference, or the preprocessor replaced
/// a reference in the call with no text: the compiler may see other arguments there.
fn has_unexpanded_text(ctx: &AnalysisContext, expr: &Expression) -> bool {
    let arguments = match expr.kind {
        ExpressionKind::MethodCall { arguments, .. } | ExpressionKind::New { arguments, .. } => {
            arguments
        }
        _ => return false,
    };
    let unexpanded = ctx.pools.exprs(arguments).iter().any(|&a| {
        matches!(
            ctx.pools.expr(a).kind,
            ExpressionKind::IncludeReference { .. }
                | ExpressionKind::IncludeArgReference { .. }
                | ExpressionKind::PreprocReference(_)
        )
    });
    let start = ctx.elided.partition_point(|&o| o < expr.span.start);
    unexpanded || ctx.elided.get(start).is_some_and(|&o| o <= expr.span.end)
}
