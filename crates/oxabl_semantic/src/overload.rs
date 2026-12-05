//! The pick of a method overload: which declaration a call with these
//! argument types reaches, and so the type of the call.
//!
//! The rules are in `docs/design/class-members.md`, "Overloads". A fit that
//! oxabl is not sure of is `Maybe`, which never removes a candidate, so the
//! pick fails closed: when the arguments do not pick one declaration and the
//! candidates left do not agree on a type, the call is `Unknown`.

use smallvec::SmallVec;

use crate::builtin::{
    BuiltinMemberId, BuiltinMemberKind, BuiltinType, BuiltinTypeRef, Catalog, Extent,
};
use crate::coercion::{ClassLattice, Reach};
use crate::row_types::RowRef;
use crate::signature::{CallParam, CallParamKind, ParamMode};
use crate::symbol::{Overload, SymbolId, SymbolTable};
use crate::types::{PrimitiveTy, ResolvedType};

/// How one argument fits one parameter. The order is from worst to best, so
/// the worst fit of a candidate is the minimum.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Fit {
    /// The two types never convert: the candidate cannot take the argument.
    No,
    /// oxabl is not sure.
    Maybe,
    /// The argument widens to the parameter (or back, for `OUTPUT`).
    Widen,
    /// The same type.
    Exact,
}

/// The candidates that a pick holds with no allocation: an overload set of a built-in method has
/// up to 17 in the shipped catalog (`JsonObject:Add`).
const CANDIDATES_INLINE: usize = 24;

/// One declaration of a method as the pick reads it: its parameter count, the mode and the fit
/// of each parameter, and its return type. Implemented by a stored declaration
/// ([`Candidate`]) and by either a stored declaration or a row of the catalog read in place
/// ([`Declaration`]): a set of symbols is picked by code made for it, and a set of rows by
/// [`pick_rows`].
pub(crate) trait Pickable: Copy {
    /// The number of parameters, or `None` when the list is not known.
    fn count(&self) -> Option<usize>;
    /// The mode of the parameter at `at`.
    fn mode(&self, at: usize, context: &PickContext<'_>) -> Option<ParamMode>;
    /// How an argument of type `arg` fits the parameter at `at`, which the count admits;
    /// `any_mode` when the call may write another mode than the parameter's.
    fn fit(&self, at: usize, arg: &ResolvedType, any_mode: bool, context: &PickContext<'_>) -> Fit;
    /// The return type.
    fn ret(&self) -> Ret<'_>;
}

/// A declaration with a symbol: its return type (`None` for `VOID`) and its parameter list
/// (`None` when the list is not known).
#[derive(Debug, Clone, Copy)]
pub(crate) struct Candidate<'a> {
    pub ret: Option<&'a ResolvedType>,
    pub params: Option<&'a [CallParam]>,
}

/// A declaration of a set that has symbols and rows.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Declaration<'a> {
    Symbol(Candidate<'a>),
    Row(RowRef),
}

/// The return type of a candidate: the type of a symbol (`None` for `VOID`), or the type of a
/// row of the catalog, which is read only when the pick needs it.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Ret<'a> {
    Typed(Option<&'a ResolvedType>),
    Row(BuiltinMemberId),
}

impl Pickable for Candidate<'_> {
    #[inline]
    fn count(&self) -> Option<usize> {
        self.params.map(<[CallParam]>::len)
    }

    #[inline]
    fn mode(&self, at: usize, _context: &PickContext<'_>) -> Option<ParamMode> {
        self.params?.get(at).map(|param| param.mode)
    }

    #[inline]
    fn fit(&self, at: usize, arg: &ResolvedType, any_mode: bool, context: &PickContext<'_>) -> Fit {
        match self.params.and_then(|params| params.get(at)) {
            Some(param) if any_mode => fit_any_mode(param, arg, context.lattice()),
            Some(param) => fit(param, arg, context.lattice()),
            None => Fit::Maybe,
        }
    }

    #[inline]
    fn ret(&self) -> Ret<'_> {
        Ret::Typed(self.ret)
    }
}

impl Pickable for Declaration<'_> {
    fn count(&self) -> Option<usize> {
        match self {
            Declaration::Symbol(candidate) => candidate.count(),
            Declaration::Row(row) => Some(row.arity()),
        }
    }

    fn mode(&self, at: usize, context: &PickContext<'_>) -> Option<ParamMode> {
        match self {
            Declaration::Symbol(candidate) => candidate.mode(at, context),
            Declaration::Row(row) => {
                (at < row.arity()).then(|| context.catalog.param_mode(row.param_row(at)))
            }
        }
    }

    fn fit(&self, at: usize, arg: &ResolvedType, any_mode: bool, context: &PickContext<'_>) -> Fit {
        match self {
            Declaration::Symbol(candidate) => candidate.fit(at, arg, any_mode, context),
            Declaration::Row(row) => {
                assert!(at < row.arity(), "a fit reads a parameter of the list");
                context.fit_row(row.param_row(at), arg, any_mode)
            }
        }
    }

    fn ret(&self) -> Ret<'_> {
        match self {
            Declaration::Symbol(candidate) => candidate.ret(),
            Declaration::Row(row) => Ret::Row(row.member()),
        }
    }
}

/// What the pick reads besides its candidates: the symbols (for the class lattice and the types
/// of the rows) and the class whose member the set is.
#[derive(Clone, Copy)]
pub(crate) struct PickContext<'a> {
    symbols: &'a SymbolTable,
    receiver: SymbolId,
    catalog: &'static Catalog<'static>,
}

impl<'a> PickContext<'a> {
    pub(crate) fn new(symbols: &'a SymbolTable, receiver: SymbolId) -> Self {
        Self {
            symbols,
            receiver,
            catalog: Catalog::shipped(),
        }
    }

    fn lattice(&self) -> ClassLattice<'a> {
        ClassLattice::new(self.symbols)
    }

    /// The return type of `ret`, `Unknown` for none.
    #[inline]
    fn ret_type(&self, ret: Ret<'_>) -> ResolvedType {
        match ret {
            Ret::Typed(ty) => ty.cloned(),
            Ret::Row(row) => self.symbols.row_type(row, self.receiver),
        }
        .unwrap_or(ResolvedType::Unknown)
    }

    /// Whether two return types are the same, each `None` for `VOID`. Two rows with the same
    /// type reference are the same type with no type made.
    fn same_ret(&self, a: Ret<'_>, b: Ret<'_>) -> bool {
        let catalog = self.catalog;
        let plain_method = |row: BuiltinMemberId| {
            let view = catalog.member(row);
            view.kind() == BuiltinMemberKind::Method && !view.is_docs_only()
        };
        match (a, b) {
            (Ret::Typed(a), Ret::Typed(b)) => a == b,
            // The type of a method row is its type reference, read in the same file for the
            // same receiver.
            (Ret::Row(a), Ret::Row(b))
                if plain_method(a)
                    && plain_method(b)
                    && catalog.member(a).type_ref_id() == catalog.member(b).type_ref_id() =>
            {
                true
            }
            _ => self.typed(a) == self.typed(b),
        }
    }

    /// Whether `ret` is no type: `VOID`, or a declaration that has none. A row is read in place:
    /// [`SymbolTable::row_type`] gives `None` for a constructor, an event and a `VOID` row, and
    /// a type (`Unknown`) for a row that only the documentation lists.
    fn is_void(&self, ret: Ret<'_>) -> bool {
        match ret {
            Ret::Typed(ty) => ty.is_none(),
            Ret::Row(row) => {
                let view = self.catalog.member(row);
                !view.is_docs_only()
                    && match view.kind() {
                        BuiltinMemberKind::Constructor | BuiltinMemberKind::Event => true,
                        BuiltinMemberKind::EnumValue => false,
                        BuiltinMemberKind::Method
                        | BuiltinMemberKind::Property
                        | BuiltinMemberKind::Variable => view.ty() == BuiltinType::Void,
                    }
            }
        }
    }

    fn typed(&self, ret: Ret<'_>) -> Option<ResolvedType> {
        match ret {
            Ret::Typed(ty) => ty.cloned(),
            Ret::Row(row) => self.symbols.row_type(row, self.receiver),
        }
    }

    /// [`fit`] of the parameter at `row` of the parameter columns of the catalog, with no
    /// parameter list made: a scalar is fitted as a stored parameter of its type would be, and an
    /// array as [`fit_array`] says, so nothing is allocated.
    #[inline]
    fn fit_row(&self, row: u32, arg: &ResolvedType, any_mode: bool) -> Fit {
        let catalog = self.catalog;
        let ty = catalog.param_type(row);
        // Two scalar primitives, the common case: the rules of `primitive_fit` and no type made.
        if let (BuiltinType::Primitive(param, Extent::Scalar), ResolvedType::Primitive(arg)) =
            (ty, arg)
        {
            return if any_mode {
                primitive_fit(*arg, param, ParamMode::InputOutput).min(Fit::Maybe)
            } else {
                primitive_fit(*arg, param, catalog.param_mode(row))
            };
        }
        self.fit_row_slow(row, ty, arg, any_mode)
    }

    /// [`Self::fit_row`] of a parameter that is not a scalar primitive, or of an argument that
    /// is not one.
    #[inline(never)]
    fn fit_row_slow(&self, row: u32, ty: BuiltinType, arg: &ResolvedType, any_mode: bool) -> Fit {
        let mode = if any_mode {
            ParamMode::InputOutput
        } else {
            self.catalog.param_mode(row)
        };
        let fitted = match ty {
            BuiltinType::Shape(_) => Fit::Maybe,
            BuiltinType::Primitive(param, Extent::Scalar) => match arg {
                ResolvedType::Primitive(arg) => primitive_fit(*arg, param, mode),
                _ => self.fit_scalar(ResolvedType::Primitive(param), mode, arg),
            },
            BuiltinType::Primitive(param, extent) => fit_array(
                &ResolvedType::Primitive(param),
                extent,
                arg,
                mode,
                self.lattice(),
            ),
            BuiltinType::Class(_, extent @ (Extent::Fixed(_) | Extent::Indeterminate)) => {
                match self.symbols.builtin_value_type(scalar(ty), self.receiver) {
                    ResolvedType::Unknown => Fit::Maybe,
                    element => fit_array(&element, extent, arg, mode, self.lattice()),
                }
            }
            _ => self.fit_scalar(
                self.symbols.builtin_value_type(ty, self.receiver),
                mode,
                arg,
            ),
        };
        if any_mode {
            fitted.min(Fit::Maybe)
        } else {
            fitted
        }
    }

    /// [`fit`] of a scalar parameter of the type `ty`.
    fn fit_scalar(&self, ty: ResolvedType, mode: ParamMode, arg: &ResolvedType) -> Fit {
        let param = CallParam {
            mode,
            kind: CallParamKind::Value(ty),
        };
        fit(&param, arg, self.lattice())
    }
}

/// The type `ty` with no extent.
fn scalar(ty: BuiltinType) -> BuiltinType {
    match ty {
        BuiltinType::Class(id, _) => BuiltinType::Class(id, Extent::Scalar),
        BuiltinType::Primitive(primitive, _) => BuiltinType::Primitive(primitive, Extent::Scalar),
        other => other,
    }
}

/// [`fit`] of an argument to a parameter that is an array of `element` with `extent`, with no
/// array type made: the same answers as `fit` of `ResolvedType::Array`.
fn fit_array(
    element: &ResolvedType,
    extent: Extent,
    arg: &ResolvedType,
    mode: ParamMode,
    lattice: ClassLattice<'_>,
) -> Fit {
    let extent = match extent {
        Extent::Scalar => {
            return fit(
                &CallParam {
                    mode,
                    kind: CallParamKind::Value(element.clone()),
                },
                arg,
                lattice,
            );
        }
        Extent::Fixed(n) => Some(u32::from(n)),
        Extent::Indeterminate => None,
    };
    match arg {
        // An array of an element oxabl does not know is `Unknown` itself.
        _ if element.is_unknown() => Fit::Maybe,
        ResolvedType::Unknown | ResolvedType::Error => Fit::Maybe,
        ResolvedType::Array {
            element: arg_element,
            extent: arg_extent,
        } => {
            if **arg_element == *element && *arg_extent == extent {
                Fit::Exact
            } else if never_converts(arg_element, element, lattice, mode) {
                Fit::No
            } else {
                Fit::Maybe
            }
        }
        ResolvedType::Primitive(_) | ResolvedType::Class(_) => Fit::No,
        ResolvedType::Buffer(_) | ResolvedType::Table(..) => Fit::Maybe,
    }
}

/// The candidate of the declaration with a symbol `sym`.
fn candidate_of(symbols: &SymbolTable, sym: SymbolId) -> Candidate<'_> {
    Candidate {
        ret: symbols.get(sym).data_type.as_ref(),
        params: symbols.method_params(sym),
    }
}

/// The type of a call to the overload set of `anchor` with `args`. A built-in declaration is a
/// candidate like a workspace one: its parameters have the modes and extents of the catalog. A
/// row that only the documentation lists has no runtime signature, so it is no candidate of a
/// set of more than one: it would pick or remove a declaration on a parameter list that no
/// compiler has (alone, it gives the same answer in or out of the pick: its type is `Unknown`).
pub(crate) fn call_type(
    symbols: &SymbolTable,
    anchor: SymbolId,
    args: &[ResolvedType],
) -> ResolvedType {
    let set = symbols.overloads(anchor);
    let context = PickContext::new(symbols, set.receiver());
    // A set that is the rows of an inherited member and is sure takes the short way, with no
    // count of its rows first.
    if set.len() == set.inherited().len()
        && args.len() <= ROW_PICK_ARGS
        && sure_rows(set.inherited(), context.catalog)
    {
        return sure_pick(symbols, anchor, set.inherited(), args, &context);
    }
    let alone = set.len() < 2;
    let rows = set.row_count();
    if rows == 0 {
        let mut candidates: SmallVec<[Candidate<'_>; CANDIDATES_INLINE]> = SmallVec::new();
        for overload in set.iter() {
            if let Overload::Symbol(sym) = overload {
                candidates.push(candidate_of(symbols, sym));
            }
        }
        return pick(&candidates, args, context);
    }
    if rows == set.len() {
        return pick_rows(set.inherited(), alone, args, context);
    }
    let candidates: SmallVec<[Declaration<'_>; CANDIDATES_INLINE]> = set
        .iter()
        .filter_map(|o| match o {
            Overload::Symbol(sym) => Some(Declaration::Symbol(candidate_of(symbols, sym))),
            Overload::Row(row) if alone || !row.is_docs_only() => Some(Declaration::Row(row)),
            Overload::Row(_) => None,
        })
        .collect();
    pick(&candidates, args, context)
}

/// Whether the pick of the set `rows`, every one a row of the catalog, is sure: every row is a
/// method that the runtime has, with one type reference for its return type, and every parameter
/// of every row reads as `INPUT`. Rules 3 to 6 then all come to that one type, or to `Unknown`
/// when no row takes the arguments, and no position has mixed modes.
fn sure_rows(rows: &[Overload], catalog: &Catalog<'_>) -> bool {
    let mut returned: Option<BuiltinTypeRef> = None;
    for overload in rows {
        let Overload::Row(row) = *overload else {
            return false;
        };
        if !row.is_method() || row.is_docs_only() || !catalog.params_all_input(row.param_rows()) {
            return false;
        }
        let ty = catalog.member_type_ref(row.member());
        if returned.is_some_and(|first| first != ty) {
            return false;
        }
        returned = Some(ty);
    }
    returned.is_some()
}

/// The positions of a call whose modes no candidate mixes: every parameter of a sure set reads
/// as `INPUT`.
const NO_MIXED: [bool; ROW_PICK_ARGS] = [false; ROW_PICK_ARGS];

/// [`pick_rows`] of a sure set ([`sure_rows`]) of the anchor `anchor`: the first row that takes as
/// many parameters as `args` and that no argument rules out gives the type of the call, which is
/// the type of the anchor (every row returns it), else the call is `Unknown`.
fn sure_pick(
    symbols: &SymbolTable,
    anchor: SymbolId,
    rows: &[Overload],
    args: &[ResolvedType],
    context: &PickContext<'_>,
) -> ResolvedType {
    assert!(
        args.len() <= ROW_PICK_ARGS,
        "the positions are on the stack"
    );
    let taken = rows.iter().find_map(|overload| match *overload {
        Overload::Row(row)
            if row.arity() == args.len()
                && fit_row_args(row, args, &NO_MIXED, context) != Fit::No =>
        {
            Some(row)
        }
        _ => None,
    });
    let Some(row) = taken else {
        return ResolvedType::Unknown;
    };
    let ty = symbols.get(anchor).data_type.clone();
    debug_assert_eq!(
        ty,
        symbols.row_type(row.member(), context.receiver),
        "the anchor has the type of every row of a sure set"
    );
    ty.unwrap_or(ResolvedType::Unknown)
}

/// A candidate that the arguments leave possible: its index in the candidates, and its worst
/// fit. Two words, so the list of a set of 17 candidates is small to keep and to scan.
#[derive(Debug, Clone, Copy)]
struct Kept {
    at: u16,
    fit: Fit,
}

/// The candidates that `args` leave possible, each with its worst fit: rules
/// 1 and 2 of the design. A list that is not known fits `Maybe`.
fn fitted<P: Pickable>(
    candidates: &[P],
    args: &[ResolvedType],
    context: &PickContext<'_>,
) -> SmallVec<[Kept; CANDIDATES_INLINE]> {
    assert!(
        candidates.len() <= usize::from(u16::MAX),
        "an overload set is far below u16::MAX declarations"
    );
    // Rule 1: the parameter count must match.
    let counted = |c: &P| c.count().is_none_or(|n| n == args.len());
    let mixed = mixed_modes(
        candidates.iter().filter(|c| counted(c)),
        args.len(),
        context,
    );
    let mut kept: SmallVec<[Kept; CANDIDATES_INLINE]> = SmallVec::new();
    for (at, candidate) in candidates.iter().enumerate() {
        let fit = match candidate.count() {
            Some(n) if n != args.len() => continue,
            None => Fit::Maybe,
            Some(_) => {
                let mut worst = Fit::Exact;
                for (position, arg) in args.iter().enumerate() {
                    let any_mode = mixed.get(position).copied().unwrap_or(false);
                    worst = worst.min(candidate.fit(position, arg, any_mode, context));
                    if worst == Fit::No {
                        break;
                    }
                }
                worst
            }
        };
        // Rule 2: a candidate with a `No` cannot take the arguments.
        if fit != Fit::No {
            let at = u16::try_from(at).unwrap_or(u16::MAX);
            kept.push(Kept { at, fit });
        }
    }
    kept
}

/// The index of the one candidate rule 3 or rule 4 picks.
fn picked_index(kept: &[Kept]) -> Option<usize> {
    let (mut exact, mut widen, mut maybe) = (0u32, 0u32, 0u32);
    let (mut first_exact, mut first_widen) = (None, None);
    for kept in kept {
        match kept.fit {
            Fit::Exact => {
                exact += 1;
                first_exact = first_exact.or(Some(usize::from(kept.at)));
            }
            Fit::Widen => {
                widen += 1;
                first_widen = first_widen.or(Some(usize::from(kept.at)));
            }
            Fit::Maybe => maybe += 1,
            Fit::No => {}
        }
    }
    if exact == 1 && maybe == 0 {
        // Rule 3.
        first_exact
    } else if exact == 0 && widen == 1 && maybe == 0 {
        // Rule 4.
        first_widen
    } else {
        None
    }
}

/// Rules 1 to 6 of the design.
pub(crate) fn pick<P: Pickable>(
    candidates: &[P],
    args: &[ResolvedType],
    context: PickContext<'_>,
) -> ResolvedType {
    let kept = fitted(candidates, args, &context);
    decide(candidates, &kept, &context)
}

/// The most arguments that [`pick_rows`] holds in arrays on the stack; a call with more goes
/// through the generic [`pick`].
const ROW_PICK_ARGS: usize = 16;

/// The direction of the mode bits of a parameter, as [`ParamMode`] reads them: a `BUFFER`
/// parameter (3) reads `Input`.
const DIRECTIONS: [u8; 4] = [0, 1, 2, 0];

/// [`pick`] of a set of rows of the catalog: the same rules, with the modes read as bytes, the
/// fit of two scalar primitives read from [`PRIMITIVE_FITS`], the arrays of a position on the
/// stack and the candidates left as the bits of a word. `alone` keeps a row that only the
/// documentation lists (a set of one).
fn pick_rows(
    set: &[Overload],
    alone: bool,
    args: &[ResolvedType],
    context: PickContext<'_>,
) -> ResolvedType {
    let rows = PickRows { set, alone };
    if args.len() > ROW_PICK_ARGS || set.len() > ROW_PICK_SET {
        let candidates: SmallVec<[Declaration<'_>; CANDIDATES_INLINE]> =
            rows.iter().map(|(_, row)| Declaration::Row(row)).collect();
        return pick(&candidates, args, context);
    }
    // Rule 1 keeps the rows with as many parameters as arguments; the modes of those rows.
    let (mixed, one_return) = rows.mixed_modes_and_return(args.len(), context.catalog);
    if one_return {
        // Rules 3 to 6 all come to the one return type of the rows, or to `Unknown` when no row
        // is left: the first row that the arguments leave gives the answer.
        return first_row_left(rows, args, &mixed, &context).map_or(ResolvedType::Unknown, |row| {
            context.ret_type(Ret::Row(row.member()))
        });
    }
    // Rule 2: a candidate with a `No` cannot take the arguments. The candidates left are the
    // bits of `kept`, with the counts that rules 3 and 4 read.
    let mut kept = 0u64;
    let (mut exact, mut widen, mut maybe) = (0u32, 0u32, 0u32);
    let (mut first_exact, mut first_widen) = (None, None);
    for (index, overload) in set.iter().enumerate() {
        let Overload::Row(row) = *overload else {
            continue;
        };
        if row.arity() != args.len() || (!alone && row.is_docs_only()) {
            continue;
        }
        match fit_row_args(row, args, &mixed, &context) {
            Fit::No => continue,
            Fit::Maybe => maybe += 1,
            Fit::Widen => {
                widen += 1;
                first_widen = first_widen.or(Some(row));
            }
            Fit::Exact => {
                exact += 1;
                first_exact = first_exact.or(Some(row));
            }
        }
        kept |= 1 << index;
    }
    // Rules 3 and 4.
    let picked = if exact == 1 && maybe == 0 {
        first_exact
    } else if exact == 0 && widen == 1 && maybe == 0 {
        first_widen
    } else {
        None
    };
    match picked {
        Some(row) => context.ret_type(Ret::Row(row.member())),
        None => agreed_row_type(rows, kept, &context),
    }
}

/// The first row of `rows` that takes as many parameters as `args` and that no argument rules
/// out (rules 1 and 2).
fn first_row_left(
    rows: PickRows<'_>,
    args: &[ResolvedType],
    mixed: &[bool; ROW_PICK_ARGS],
    context: &PickContext<'_>,
) -> Option<RowRef> {
    rows.iter().map(|(_, row)| row).find(|row| {
        row.arity() == args.len() && fit_row_args(*row, args, mixed, context) != Fit::No
    })
}

/// Rules 5 and 6 over the rows of `rows` whose place is a bit of `kept`: the type that every
/// row left returns, else `Unknown`.
fn agreed_row_type(rows: PickRows<'_>, kept: u64, context: &PickContext<'_>) -> ResolvedType {
    let mut agreed: Option<Ret<'_>> = None;
    for (index, row) in rows.iter() {
        if kept & (1 << index) == 0 {
            continue;
        }
        let ret = Ret::Row(row.member());
        if context.is_void(ret) {
            return ResolvedType::Unknown;
        }
        match agreed {
            None => agreed = Some(ret),
            Some(seen) if context.same_ret(seen, ret) => {}
            Some(_) => return ResolvedType::Unknown,
        }
    }
    agreed.map_or(ResolvedType::Unknown, |ret| context.ret_type(ret))
}

/// The rows of a set that the pick reads: every row but one that only the documentation lists,
/// which a set of one (`alone`) keeps.
#[derive(Clone, Copy)]
struct PickRows<'a> {
    set: &'a [Overload],
    alone: bool,
}

impl<'a> PickRows<'a> {
    /// The rows, each with its place in the set.
    #[inline]
    fn iter(self) -> impl Iterator<Item = (usize, RowRef)> + 'a {
        let alone = self.alone;
        self.set
            .iter()
            .enumerate()
            .filter_map(move |(index, overload)| match overload {
                Overload::Row(row) if alone || !row.is_docs_only() => Some((index, *row)),
                _ => None,
            })
    }

    /// For each argument position, whether the rows of `count` parameters do not all declare
    /// the same mode there ([`mixed_modes`]), and whether every row of `count` parameters is a method that is
    /// not documentation only, with one type reference for its return type: rows that rules 5 and
    /// 6 always find to agree ([`PickContext::same_ret`]), so any row left gives the type of the
    /// call.
    #[inline]
    fn mixed_modes_and_return(
        self,
        count: usize,
        catalog: &Catalog<'_>,
    ) -> ([bool; ROW_PICK_ARGS], bool) {
        assert!(
            count <= ROW_PICK_ARGS,
            "the caller holds the positions on the stack"
        );
        let mut seen = [u8::MAX; ROW_PICK_ARGS];
        let mut mixed = [false; ROW_PICK_ARGS];
        let mut returned: Option<BuiltinTypeRef> = None;
        let mut one_return = true;
        for (_, row) in self.iter() {
            if row.arity() != count {
                continue;
            }
            if one_return {
                let ty = catalog.member(row.member()).type_ref_id();
                one_return = row.is_method()
                    && !row.is_docs_only()
                    && returned.is_none_or(|first| first == ty);
                returned = Some(ty);
            }
            for at in 0..count {
                let bits = catalog.param_mode_bits(row.param_row(at)) & 3;
                let direction = DIRECTIONS[usize::from(bits)];
                if seen[at] == u8::MAX {
                    seen[at] = direction;
                } else if seen[at] != direction {
                    mixed[at] = true;
                }
            }
        }
        (mixed, one_return)
    }
}

/// The most declarations that [`pick_rows`] holds as the bits of a word.
const ROW_PICK_SET: usize = 64;

/// The worst fit of `args` to the parameters of `row`, which has as many: a position of `mixed`
/// is fitted in any mode.
#[inline]
fn fit_row_args(
    row: RowRef,
    args: &[ResolvedType],
    mixed: &[bool; ROW_PICK_ARGS],
    context: &PickContext<'_>,
) -> Fit {
    let catalog = context.catalog;
    let mut worst = Fit::Exact;
    for (at, arg) in args.iter().enumerate() {
        let param = row.param_row(at);
        let fit = match (catalog.param_type(param), arg) {
            (BuiltinType::Primitive(to, Extent::Scalar), ResolvedType::Primitive(from)) => {
                if mixed[at] {
                    primitive_fit(*from, to, ParamMode::InputOutput).min(Fit::Maybe)
                } else {
                    let direction = catalog.param_mode_bits(param) & 3;
                    primitive_fit(*from, to, MODE_OF[usize::from(direction)])
                }
            }
            // A class and a primitive never convert, in any mode (`never_converts`): the class of
            // a scalar parameter is a known type unless it is generic.
            (BuiltinType::Class(class, Extent::Scalar), ResolvedType::Primitive(_))
                if !catalog.ty(class).is_generic() =>
            {
                Fit::No
            }
            (BuiltinType::SelfType, ResolvedType::Primitive(_)) => Fit::No,
            (ty, _) => context.fit_row_slow(param, ty, arg, mixed[at]),
        };
        worst = worst.min(fit);
        if worst == Fit::No {
            break;
        }
    }
    worst
}

/// The mode of the direction bits of a parameter: a `BUFFER` parameter (3) reads `Input`.
const MODE_OF: [ParamMode; 4] = [
    ParamMode::Input,
    ParamMode::Output,
    ParamMode::InputOutput,
    ParamMode::Input,
];

/// Rules 3 to 6 of the design, over the candidates that `kept` left.
fn decide<P: Pickable>(candidates: &[P], kept: &[Kept], context: &PickContext<'_>) -> ResolvedType {
    if let Some(at) = picked_index(kept) {
        return context.ret_type(candidates[at].ret());
    }
    // Rule 5: every candidate left returns the same type.
    let mut agreed: Option<Ret<'_>> = None;
    for kept in kept {
        let ret = candidates[usize::from(kept.at)].ret();
        if context.is_void(ret) {
            return ResolvedType::Unknown;
        }
        match agreed {
            None => agreed = Some(ret),
            Some(seen) if context.same_ret(seen, ret) => {}
            Some(_) => return ResolvedType::Unknown,
        }
    }
    // Rule 6.
    agreed.map_or(ResolvedType::Unknown, |ret| context.ret_type(ret))
}

/// The declarations of a call that its arguments leave possible, as indices
/// into the parameter lists given.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallReach {
    /// Every declaration the arguments do not rule out, in order.
    pub possible: Vec<usize>,
    /// The declaration the call reaches, when it is sure: the only one left,
    /// or the one rule 3 or 4 of the overload pick chooses.
    pub picked: Option<usize>,
}

/// Which of `params` (one list per declaration; `None` when a list is not
/// known, and whether the list states the modes of its parameters) a call
/// with arguments of type `args` can reach. Fails closed: a declaration is
/// dropped only when no argument could ever fit it, and one is picked only
/// when the compiler must pick it.
pub fn reachable_overloads(
    params: &[(Option<&[CallParam]>, bool)],
    args: &[ResolvedType],
    lattice: ClassLattice<'_>,
) -> CallReach {
    let candidates: Vec<Candidate<'_>> = params
        .iter()
        .map(|&(params, _modes_known)| Candidate { ret: None, params })
        .collect();
    let context = PickContext::new(lattice.symbols(), SymbolId::new(0));
    let kept = fitted(&candidates, args, &context);
    let picked = match kept.as_slice() {
        [only] => Some(usize::from(only.at)),
        _ => picked_index(&kept),
    };
    CallReach {
        possible: kept.iter().map(|kept| usize::from(kept.at)).collect(),
        picked,
    }
}

/// For each argument position, whether the candidates do not all declare the
/// same mode there. The AST does not keep the mode written at the call, and
/// the compiler matches it, so at such a position oxabl does not know which
/// candidates the call can reach.
fn mixed_modes<'c, P: Pickable + 'c>(
    candidates: impl Iterator<Item = &'c P>,
    count: usize,
    context: &PickContext<'_>,
) -> SmallVec<[bool; 8]> {
    let mut seen: SmallVec<[Option<ParamMode>; 8]> = SmallVec::from_elem(None, count);
    let mut mixed: SmallVec<[bool; 8]> = SmallVec::from_elem(false, count);
    for candidate in candidates {
        for at in 0..candidate.count().unwrap_or(0).min(count) {
            let Some(mode) = candidate.mode(at, context) else {
                continue;
            };
            match seen[at] {
                None => seen[at] = Some(mode),
                Some(earlier) if earlier != mode => mixed[at] = true,
                Some(_) => {}
            }
        }
    }
    mixed
}

/// How an argument fits `param` when the call may write another mode than
/// the parameter's: only a `No` that holds in every mode, else `Maybe`.
fn fit_any_mode(param: &CallParam, arg: &ResolvedType, lattice: ClassLattice<'_>) -> Fit {
    let any = CallParam {
        mode: ParamMode::InputOutput,
        kind: param.kind.clone(),
    };
    fit(&any, arg, lattice).min(Fit::Maybe)
}

/// How an argument of type `arg` fits `param`.
pub(crate) fn fit(param: &CallParam, arg: &ResolvedType, lattice: ClassLattice<'_>) -> Fit {
    let CallParamKind::Value(ty) = &param.kind else {
        return Fit::Maybe;
    };
    // Two primitives, the common case: the rules below with no call.
    if let (ResolvedType::Primitive(from), ResolvedType::Primitive(to)) = (arg, ty) {
        return primitive_fit(*from, *to, param.mode);
    }
    if matches!(arg, ResolvedType::Unknown | ResolvedType::Error)
        || matches!(ty, ResolvedType::Unknown | ResolvedType::Error)
    {
        return Fit::Maybe;
    }
    if arg == ty {
        return Fit::Exact;
    }
    if never_converts(arg, ty, lattice, param.mode) {
        return Fit::No;
    }
    let widens = match param.mode {
        ParamMode::Input => widens(arg, ty, lattice),
        ParamMode::Output => widens(ty, arg, lattice),
        ParamMode::InputOutput => false,
    };
    if widens { Fit::Widen } else { Fit::Maybe }
}

/// [`fit`] of an argument of the primitive `arg` to a parameter of the primitive `param`: one
/// load of [`PRIMITIVE_FITS`].
#[inline]
fn primitive_fit(arg: PrimitiveTy, param: PrimitiveTy, mode: ParamMode) -> Fit {
    PRIMITIVE_FITS[arg as usize][param as usize][mode as usize]
}

/// The primitives, in the order of their discriminants.
const PRIMITIVE_COUNT: usize = crate::builtin::format::PRIMITIVES.len();

/// The modes, in the order of their discriminants.
const MODES: [ParamMode; 3] = [ParamMode::Input, ParamMode::Output, ParamMode::InputOutput];

/// The fit of an argument of each primitive to a parameter of each primitive in each mode,
/// `PRIMITIVE_FITS[arg][param][mode]`: the rules of [`primitive_fit_rule`], made when the crate is
/// compiled.
static PRIMITIVE_FITS: [[[Fit; MODES.len()]; PRIMITIVE_COUNT]; PRIMITIVE_COUNT] = primitive_fits();

const fn primitive_fits() -> [[[Fit; MODES.len()]; PRIMITIVE_COUNT]; PRIMITIVE_COUNT] {
    let primitives = crate::builtin::format::PRIMITIVES;
    let mut table = [[[Fit::No; MODES.len()]; PRIMITIVE_COUNT]; PRIMITIVE_COUNT];
    let mut arg = 0;
    while arg < PRIMITIVE_COUNT {
        // The table is indexed by discriminant.
        assert!(primitives[arg] as usize == arg);
        let mut param = 0;
        while param < PRIMITIVE_COUNT {
            let mut mode = 0;
            while mode < MODES.len() {
                assert!(MODES[mode] as usize == mode);
                table[arg][param][mode] =
                    primitive_fit_rule(primitives[arg], primitives[param], MODES[mode]);
                mode += 1;
            }
            param += 1;
        }
        arg += 1;
    }
    table
}

/// The rule of [`primitive_fit`]: the same type is `Exact`, two known families that differ are
/// `No`, a sure widening in the direction of the mode is `Widen`, and anything else `Maybe`.
const fn primitive_fit_rule(arg: PrimitiveTy, param: PrimitiveTy, mode: ParamMode) -> Fit {
    if arg as u8 == param as u8 {
        return Fit::Exact;
    }
    if let (Some(from), Some(to)) = (family(arg), family(param))
        && from != to
    {
        return Fit::No;
    }
    let widens = match mode {
        ParamMode::Input => primitive_widens(arg, param),
        ParamMode::Output => primitive_widens(param, arg),
        ParamMode::InputOutput => false,
    };
    if widens { Fit::Widen } else { Fit::Maybe }
}

/// Whether the primitive `from` widens to the primitive `to` for sure.
const fn primitive_widens(from: PrimitiveTy, to: PrimitiveTy) -> bool {
    use PrimitiveTy::*;
    matches!(
        (from, to),
        (Integer, Int64)
            | (Integer, Decimal)
            | (Int64, Decimal)
            | (Character, Longchar)
            | (Date, Datetime)
            | (Date, DatetimeTz)
            | (Datetime, DatetimeTz)
    )
}

/// Whether `from` widens to `to` for sure.
fn widens(from: &ResolvedType, to: &ResolvedType, lattice: ClassLattice<'_>) -> bool {
    match (from, to) {
        (ResolvedType::Primitive(f), ResolvedType::Primitive(t)) => primitive_widens(*f, *t),
        (ResolvedType::Class(f), ResolvedType::Class(t)) => {
            lattice.reaches(*f, *t) == Reach::Widens
        }
        _ => false,
    }
}

/// Whether the two types are of families that never convert. Only answers
/// `true` when that is sure.
fn never_converts(
    arg: &ResolvedType,
    param: &ResolvedType,
    lattice: ClassLattice<'_>,
    mode: ParamMode,
) -> bool {
    use ResolvedType::{Array, Class, Primitive};
    match (arg, param) {
        (Class(_), Primitive(_)) | (Primitive(_), Class(_)) => true,
        // Two arrays never convert when their elements never convert, whatever their extents.
        (Array { element: a, .. }, Array { element: p, .. }) => never_converts(a, p, lattice, mode),
        (Array { .. }, Primitive(_) | Class(_)) | (Primitive(_) | Class(_), Array { .. }) => true,
        (Class(a), Class(p)) => {
            // The class that must widen to the other one.
            let (from, to) = match mode {
                ParamMode::Input => (*a, *p),
                ParamMode::Output => (*p, *a),
                // Either direction may compile for all oxabl knows.
                ParamMode::InputOutput => return false,
            };
            lattice.reaches(from, to) == Reach::DoesNot
        }
        (Primitive(a), Primitive(p)) => {
            let (fa, fp) = (family(*a), family(*p));
            fa.is_some() && fp.is_some() && fa != fp
        }
        _ => false,
    }
}

/// The family of a primitive that the never-converts rule knows.
const fn family(ty: PrimitiveTy) -> Option<u8> {
    use PrimitiveTy::*;
    match ty {
        Integer | Int64 | Decimal => Some(0),
        Character | Longchar => Some(1),
        Date | Datetime | DatetimeTz => Some(2),
        Logical => Some(3),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn prim(t: PrimitiveTy) -> ResolvedType {
        ResolvedType::Primitive(t)
    }

    fn input(ty: ResolvedType) -> CallParam {
        CallParam {
            mode: ParamMode::Input,
            kind: CallParamKind::Value(ty),
        }
    }

    fn with_mode(mode: ParamMode, ty: ResolvedType) -> CallParam {
        CallParam {
            mode,
            kind: CallParamKind::Value(ty),
        }
    }

    /// Run the pick over `(return type, parameters)` rows.
    fn pick_of(rows: &[(ResolvedType, Vec<CallParam>)], args: &[ResolvedType]) -> ResolvedType {
        let table = SymbolTable::new();
        let candidates: Vec<Candidate<'_>> = rows
            .iter()
            .map(|(ret, params)| Candidate {
                ret: Some(ret),
                params: Some(params),
            })
            .collect();
        pick(
            &candidates,
            args,
            PickContext::new(&table, SymbolId::new(0)),
        )
    }

    use PrimitiveTy::*;

    #[test]
    fn the_fit_of_an_argument() {
        let table = SymbolTable::new();
        let lattice = ClassLattice::new(&table);
        let cases = [
            (input(prim(Integer)), prim(Integer), Fit::Exact),
            (input(prim(Int64)), prim(Integer), Fit::Widen),
            (input(prim(Integer)), prim(Decimal), Fit::Maybe),
            (input(prim(Logical)), prim(Integer), Fit::No),
            (input(prim(Character)), prim(Date), Fit::No),
            (input(prim(Date)), prim(Decimal), Fit::No),
            (input(prim(Integer)), ResolvedType::Unknown, Fit::Maybe),
            (input(prim(Handle)), prim(Integer), Fit::Maybe),
            (
                with_mode(ParamMode::Output, prim(Integer)),
                prim(Decimal),
                Fit::Widen,
            ),
            (
                with_mode(ParamMode::Output, prim(Decimal)),
                prim(Integer),
                Fit::Maybe,
            ),
            (
                with_mode(ParamMode::InputOutput, prim(Decimal)),
                prim(Integer),
                Fit::Maybe,
            ),
            (
                input(ResolvedType::Array {
                    element: Box::new(prim(Integer)),
                    extent: Some(2),
                }),
                prim(Integer),
                Fit::No,
            ),
            (
                CallParam {
                    mode: ParamMode::Input,
                    kind: CallParamKind::Buffer,
                },
                prim(Integer),
                Fit::Maybe,
            ),
        ];
        for (param, arg, want) in cases {
            assert_eq!(fit(&param, &arg, lattice), want, "{param:?} <- {arg:?}");
        }
    }

    #[test]
    fn the_rows_of_the_design_example_table() {
        let score = [
            (prim(Integer), vec![input(prim(Integer))]),
            (prim(Character), vec![input(prim(Character))]),
        ];
        assert_eq!(pick_of(&score, &[prim(Integer)]), prim(Integer));
        assert_eq!(pick_of(&score, &[prim(Character)]), prim(Character));
        assert_eq!(
            pick_of(&score, &[ResolvedType::Unknown]),
            ResolvedType::Unknown
        );
        assert_eq!(
            pick_of(&score, &[prim(Integer), prim(Integer)]),
            ResolvedType::Unknown
        );

        let widen = [
            (prim(Int64), vec![input(prim(Int64))]),
            (prim(Decimal), vec![input(prim(Decimal))]),
        ];
        assert_eq!(pick_of(&widen, &[prim(Integer)]), ResolvedType::Unknown);
        assert_eq!(pick_of(&widen, &[prim(Int64)]), prim(Int64));

        let same = [
            (prim(Logical), vec![input(prim(Integer))]),
            (prim(Logical), vec![input(prim(Character))]),
        ];
        assert_eq!(pick_of(&same, &[ResolvedType::Unknown]), prim(Logical));

        let fill = [
            (prim(Integer), vec![input(prim(Character))]),
            (
                prim(Character),
                vec![with_mode(ParamMode::Output, prim(Character))],
            ),
        ];
        assert_eq!(pick_of(&fill, &[prim(Character)]), ResolvedType::Unknown);
    }

    #[test]
    fn one_widen_and_no_exact_picks_the_widen() {
        let rows = [
            (prim(Decimal), vec![input(prim(Decimal))]),
            (prim(Logical), vec![input(prim(Logical))]),
        ];
        assert_eq!(pick_of(&rows, &[prim(Integer)]), prim(Decimal));
        let rows = [
            (prim(Int64), vec![input(prim(Int64))]),
            (prim(Logical), vec![input(prim(Logical))]),
        ];
        assert_eq!(pick_of(&rows, &[prim(Integer)]), prim(Int64));
    }

    #[test]
    fn an_exact_with_a_maybe_beside_it_picks_nothing() {
        // The `HANDLE` parameter may take an `INTEGER` for all oxabl knows.
        let rows = [
            (prim(Integer), vec![input(prim(Integer))]),
            (prim(Character), vec![input(prim(Handle))]),
        ];
        assert_eq!(pick_of(&rows, &[prim(Integer)]), ResolvedType::Unknown);
    }

    #[test]
    fn candidates_of_other_modes_at_a_position_pick_nothing() {
        // `F(OUTPUT d)` reaches the `OUTPUT INTEGER` one, which the fit by
        // the parameter's own mode would rank below the `INPUT DECIMAL` one.
        let rows = [
            (prim(Integer), vec![input(prim(Decimal))]),
            (
                prim(Character),
                vec![with_mode(ParamMode::Output, prim(Integer))],
            ),
        ];
        assert_eq!(pick_of(&rows, &[prim(Decimal)]), ResolvedType::Unknown);
        assert_eq!(pick_of(&rows, &[prim(Integer)]), ResolvedType::Unknown);
        // A family that never converts still removes a candidate.
        assert_eq!(pick_of(&rows, &[prim(Logical)]), ResolvedType::Unknown);
        let rows = [
            (prim(Integer), vec![input(prim(Decimal))]),
            (
                prim(Character),
                vec![with_mode(ParamMode::Output, prim(Character))],
            ),
        ];
        assert_eq!(pick_of(&rows, &[prim(Character)]), prim(Character));
    }

    #[test]
    fn candidates_of_one_mode_keep_the_pick() {
        let rows = [
            (
                prim(Integer),
                vec![with_mode(ParamMode::Output, prim(Logical))],
            ),
            (
                prim(Character),
                vec![with_mode(ParamMode::Output, prim(Integer))],
            ),
        ];
        assert_eq!(pick_of(&rows, &[prim(Integer)]), prim(Character));
        // A position where the modes agree still picks when another differs.
        let rows = [
            (
                prim(Integer),
                vec![input(prim(Integer)), input(prim(Decimal))],
            ),
            (
                prim(Character),
                vec![
                    input(prim(Character)),
                    with_mode(ParamMode::Output, prim(Decimal)),
                ],
            ),
        ];
        assert_eq!(
            pick_of(&rows, &[prim(Integer), prim(Decimal)]),
            prim(Integer)
        );
    }

    #[test]
    fn an_unknown_parameter_list_is_a_maybe() {
        let table = SymbolTable::new();
        let int = prim(Integer);
        let chr = prim(Character);
        let params = [input(prim(Integer))];
        let candidates = [
            Candidate {
                ret: Some(&int),
                params: Some(&params),
            },
            Candidate {
                ret: Some(&chr),
                params: None,
            },
        ];
        assert_eq!(
            pick(
                &candidates,
                &[prim(Integer)],
                PickContext::new(&table, SymbolId::new(0))
            ),
            ResolvedType::Unknown
        );
    }

    #[test]
    fn a_void_candidate_gives_no_type() {
        let table = SymbolTable::new();
        let candidates = [Candidate {
            ret: None,
            params: Some(&[]),
        }];
        assert_eq!(
            pick(&candidates, &[], PickContext::new(&table, SymbolId::new(0))),
            ResolvedType::Unknown
        );
    }

    fn array(element: PrimitiveTy, extent: Option<u32>) -> ResolvedType {
        ResolvedType::Array {
            element: Box::new(prim(element)),
            extent,
        }
    }

    #[test]
    fn two_arrays_never_convert_when_their_elements_never_convert() {
        let table = SymbolTable::new();
        let lattice = ClassLattice::new(&table);
        let param = input(array(Date, None));
        // The elements are of families that never convert: no extent can help.
        assert_eq!(fit(&param, &array(Character, None), lattice), Fit::No);
        assert_eq!(fit(&param, &array(Character, Some(3)), lattice), Fit::No);
        // The elements may convert: oxabl is not sure.
        assert_eq!(
            fit(
                &input(array(Longchar, None)),
                &array(Character, None),
                lattice
            ),
            Fit::Maybe
        );
    }

    #[test]
    fn the_extents_of_two_arrays_fit_as_the_design_says() {
        let table = SymbolTable::new();
        let lattice = ClassLattice::new(&table);
        let cases = [
            // The same element and the same extent, fixed or indeterminate.
            (array(Integer, Some(3)), array(Integer, Some(3)), Fit::Exact),
            (array(Integer, None), array(Integer, None), Fit::Exact),
            // A fixed extent against an indeterminate one, or two fixed ones that differ: the
            // elements are the same, so the arrays may convert.
            (array(Integer, None), array(Integer, Some(3)), Fit::Maybe),
            (array(Integer, Some(3)), array(Integer, None), Fit::Maybe),
            (array(Integer, Some(3)), array(Integer, Some(4)), Fit::Maybe),
        ];
        for (param, arg, want) in cases {
            assert_eq!(
                fit(&input(param.clone()), &arg, lattice),
                want,
                "{param:?} <- {arg:?}"
            );
        }
    }

    #[test]
    fn a_documentation_only_row_is_no_candidate() {
        use crate::builtin::{BuiltinMemberKind, BuiltinType};
        let catalog = Catalog::shipped();
        // Two methods with no parameter: one that returns a scalar primitive, and one that only
        // the documentation lists, whose type is `Unknown`.
        let method = |docs_only: bool| {
            catalog
                .members()
                .find(|&id| {
                    let row = catalog.member(id);
                    row.kind() == BuiltinMemberKind::Method
                        && row.is_docs_only() == docs_only
                        && row.params().len() == 0
                        && (docs_only
                            || matches!(row.ty(), BuiltinType::Primitive(_, Extent::Scalar)))
                })
                .expect("the catalog has such a method row")
        };
        let (reflected, docs_only) = (method(false), method(true));
        let BuiltinType::Primitive(returned, _) = catalog.member(reflected).ty() else {
            unreachable!("the row returns a primitive");
        };
        let mut table = SymbolTable::new();
        let anchor = table.insert(crate::Symbol::synthesized(
            crate::IndexName::new("m").as_atom().clone(),
            crate::NamespaceId::Functions,
            crate::SymbolKind::Function,
            oxabl_common::VirtualSpan::new(0, 0),
        ));
        let set = [
            Overload::Row(crate::row_types::RowRef::new(reflected)),
            Overload::Row(crate::row_types::RowRef::new(docs_only)),
        ];
        table.record_inherited_set(anchor, &set, anchor);
        // The documentation-only row would make the call `Unknown` if it were a candidate.
        assert_eq!(call_type(&table, anchor, &[]), prim(returned));
        // The signature readers still see it: it is a declaration of the name.
        let read: Vec<Overload> = table.overloads(anchor).iter().collect();
        assert_eq!(read, set);
    }

    /// The rows of the member `name` of `JsonObject`, as a set holds them.
    fn json_object_rows(name: &str) -> Vec<Overload> {
        let catalog = Catalog::shipped();
        let ty = catalog
            .type_named("Progress.Json.ObjectModel", "JsonObject")
            .expect("the catalog has JsonObject");
        let name = catalog.member_name(name).expect("the catalog has the name");
        catalog
            .members_named(ty, name)
            .into_iter()
            .map(|id| Overload::Row(crate::row_types::RowRef::new(id)))
            .collect()
    }

    #[test]
    fn a_set_whose_rows_mix_the_modes_of_a_position_is_not_sure() {
        // `Write` returns LOGICAL in each of its 11 rows, and its first parameter is `OUTPUT` in
        // one row and `INPUT-OUTPUT` in another: the pick must fit that position in any mode,
        // which the short way of a sure set does not.
        let write = json_object_rows("Write");
        assert!(write.len() > 1);
        assert!(!sure_rows(&write, Catalog::shipped()));
        // `Add` returns LOGICAL in each of its rows, all of whose parameters are `INPUT`.
        let add = json_object_rows("Add");
        assert!(add.len() > 1);
        assert!(sure_rows(&add, Catalog::shipped()));
    }
}
