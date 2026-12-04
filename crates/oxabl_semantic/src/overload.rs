//! The pick of a method overload: which declaration a call with these
//! argument types reaches, and so the type of the call.
//!
//! The rules are in `docs/design/class-members.md`, "Overloads". A fit that
//! oxabl is not sure of is `Maybe`, which never removes a candidate, so the
//! pick fails closed: when the arguments do not pick one declaration and the
//! candidates left do not agree on a type, the call is `Unknown`.

use smallvec::SmallVec;

use crate::builtin::Catalog;
use crate::coercion::{ClassLattice, Reach};
use crate::signature::{CallParam, CallParamKind, ParamMode};
use crate::symbol::{SymbolId, SymbolTable};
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

/// One declaration of a method: its return type and its parameter list
/// (`None` when the list is not known).
#[derive(Debug, Clone, Copy)]
pub(crate) struct Candidate<'a> {
    pub ret: Option<&'a ResolvedType>,
    pub params: Option<&'a [CallParam]>,
}

/// The candidates of the overload set that `anchor` resolves to: its own
/// declarations and, for a method of a class of the analysed file, the
/// declarations it inherits.
pub(crate) fn candidates_of(symbols: &SymbolTable, anchor: SymbolId) -> SmallVec<[SymbolId; 8]> {
    let mut out: SmallVec<[SymbolId; 8]> = SmallVec::new();
    match symbols.method_overloads(anchor) {
        Some(members) => out.extend_from_slice(members),
        None => out.push(anchor),
    }
    out.extend_from_slice(symbols.inherited_candidates(anchor));
    out
}

/// Whether the symbol `id`, of the type `ty`, stands for a row that only the documentation
/// lists. Such a row has no runtime signature, so it is no candidate of the pick: it would pick
/// or remove a declaration on a parameter list that no compiler has. The resolve pass gives its
/// symbol the type `Unknown`, so a symbol of any other type is read no further.
fn is_docs_only(symbols: &SymbolTable, id: SymbolId, ty: Option<&ResolvedType>) -> bool {
    matches!(ty, Some(ResolvedType::Unknown))
        && symbols
            .builtin_member(id)
            .is_some_and(|row| Catalog::shipped().member(row).is_docs_only())
}

/// The type of a call to the overload set of `anchor` with `args`. A built-in declaration is a
/// candidate like a workspace one: its parameters have the modes and extents of the catalog.
pub(crate) fn call_type(
    symbols: &SymbolTable,
    anchor: SymbolId,
    args: &[ResolvedType],
) -> ResolvedType {
    // The declarations of `candidates_of`, read in place.
    let own = symbols
        .method_overloads(anchor)
        .unwrap_or(std::slice::from_ref(&anchor));
    let inherited = symbols.inherited_candidates(anchor);
    // A lone documentation-only row gives the same answer in or out of the pick (its type is
    // `Unknown`), so only an overload set pays for the test.
    let alone = own.len() + inherited.len() < 2;
    let mut candidates: SmallVec<[Candidate<'_>; CANDIDATES_INLINE]> = SmallVec::new();
    for &id in own.iter().chain(inherited) {
        let ret = symbols.get(id).data_type.as_ref();
        if !alone && is_docs_only(symbols, id, ret) {
            continue;
        }
        candidates.push(Candidate {
            ret,
            params: symbols.method_params(id),
        });
    }
    pick(&candidates, args, ClassLattice::new(symbols))
}

/// The candidates that `args` leave possible, each with its worst fit: rules
/// 1 and 2 of the design. `Candidate::params` of `None` fits `Maybe`.
fn fitted<'a>(
    candidates: &[Candidate<'a>],
    args: &[ResolvedType],
    lattice: ClassLattice<'_>,
) -> SmallVec<[(usize, Candidate<'a>, Fit); CANDIDATES_INLINE]> {
    // Rule 1: the parameter count must match.
    let counted = |c: &&Candidate<'_>| c.params.is_none_or(|p| p.len() == args.len());
    let mixed = mixed_modes(candidates.iter().filter(counted), args.len());
    let mut kept: SmallVec<[(usize, Candidate<'_>, Fit); CANDIDATES_INLINE]> = SmallVec::new();
    for (at, candidate) in candidates.iter().enumerate().filter(|(_, c)| counted(c)) {
        let fit = match candidate.params {
            Some(params) => params
                .iter()
                .zip(args)
                .enumerate()
                .map(|(at, (param, arg))| {
                    if mixed.get(at).copied().unwrap_or(false) {
                        fit_any_mode(param, arg, lattice)
                    } else {
                        fit(param, arg, lattice)
                    }
                })
                .min()
                .unwrap_or(Fit::Exact),
            None => Fit::Maybe,
        };
        // Rule 2: a candidate with a `No` cannot take the arguments.
        if fit != Fit::No {
            kept.push((at, *candidate, fit));
        }
    }
    kept
}

/// The index of the one candidate rule 3 or rule 4 picks.
fn picked_index(kept: &[(usize, Candidate<'_>, Fit)]) -> Option<usize> {
    let of = |f: Fit| kept.iter().filter(move |(_, _, fit)| *fit == f);
    let (exact, widen, maybe) = (
        of(Fit::Exact).count(),
        of(Fit::Widen).count(),
        of(Fit::Maybe).count(),
    );
    if exact == 1 && maybe == 0 {
        // Rule 3.
        of(Fit::Exact).next().map(|(at, _, _)| *at)
    } else if exact == 0 && widen == 1 && maybe == 0 {
        // Rule 4.
        of(Fit::Widen).next().map(|(at, _, _)| *at)
    } else {
        None
    }
}

/// Rules 1 to 6 of the design.
pub(crate) fn pick(
    candidates: &[Candidate<'_>],
    args: &[ResolvedType],
    lattice: ClassLattice<'_>,
) -> ResolvedType {
    let kept = fitted(candidates, args, lattice);
    if let Some(at) = picked_index(&kept) {
        return candidates[at].ret.cloned().unwrap_or(ResolvedType::Unknown);
    }
    // Rule 5: every candidate left returns the same type.
    let mut agreed: Option<&ResolvedType> = None;
    for (_, candidate, _) in &kept {
        let Some(ret) = candidate.ret else {
            return ResolvedType::Unknown;
        };
        match agreed {
            None => agreed = Some(ret),
            Some(seen) if seen == ret => {}
            Some(_) => return ResolvedType::Unknown,
        }
    }
    // Rule 6.
    agreed.cloned().unwrap_or(ResolvedType::Unknown)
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
    let kept = fitted(&candidates, args, lattice);
    let picked = match kept.as_slice() {
        [(at, _, _)] => Some(*at),
        _ => picked_index(&kept),
    };
    CallReach {
        possible: kept.iter().map(|(at, _, _)| *at).collect(),
        picked,
    }
}

/// The declarations of the overload set that `anchor` resolves to, as
/// [`candidates_of`] finds them.
pub fn call_candidates(symbols: &SymbolTable, anchor: SymbolId) -> Vec<SymbolId> {
    candidates_of(symbols, anchor).into_vec()
}

/// For each argument position, whether the candidates do not all declare the
/// same mode there. The AST does not keep the mode written at the call, and
/// the compiler matches it, so at such a position oxabl does not know which
/// candidates the call can reach.
fn mixed_modes<'c, 'a: 'c>(
    candidates: impl Iterator<Item = &'c Candidate<'a>>,
    count: usize,
) -> SmallVec<[bool; 8]> {
    let mut seen: SmallVec<[Option<ParamMode>; 8]> = SmallVec::from_elem(None, count);
    let mut mixed: SmallVec<[bool; 8]> = SmallVec::from_elem(false, count);
    for params in candidates.filter_map(|c| c.params) {
        for (at, param) in params.iter().enumerate() {
            match seen[at] {
                None => seen[at] = Some(param.mode),
                Some(mode) if mode != param.mode => mixed[at] = true,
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

/// [`fit`] of an argument of the primitive `arg` to a parameter of the primitive `param`.
fn primitive_fit(arg: PrimitiveTy, param: PrimitiveTy, mode: ParamMode) -> Fit {
    if arg == param {
        return Fit::Exact;
    }
    let (from, to) = (family(arg), family(param));
    if from.is_some() && to.is_some() && from != to {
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
fn primitive_widens(from: PrimitiveTy, to: PrimitiveTy) -> bool {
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
fn family(ty: PrimitiveTy) -> Option<u8> {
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
        pick(&candidates, args, ClassLattice::new(&table))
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
            pick(&candidates, &[prim(Integer)], ClassLattice::new(&table)),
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
            pick(&candidates, &[], ClassLattice::new(&table)),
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

    /// A symbol that stands for the catalog row `row`, with the given parameters and type.
    fn built_in_method(
        table: &mut SymbolTable,
        row: crate::builtin::BuiltinMemberId,
        ty: ResolvedType,
    ) -> SymbolId {
        use crate::{IndexName, NamespaceId, Symbol, SymbolKind};
        let sym = table.insert(Symbol {
            data_type: Some(ty),
            ..Symbol::synthesized(
                IndexName::new("m").as_atom().clone(),
                NamespaceId::Functions,
                SymbolKind::Function,
                oxabl_common::VirtualSpan::new(0, 0),
            )
        });
        table.record_builtin_member(sym, row);
        table.record_method_params(sym, Vec::new().into());
        sym
    }

    #[test]
    fn a_documentation_only_row_is_no_candidate() {
        use crate::builtin::BuiltinMemberKind;
        let catalog = Catalog::shipped();
        let method = |docs_only: bool| {
            catalog
                .members()
                .find(|&id| {
                    let row = catalog.member(id);
                    row.kind() == BuiltinMemberKind::Method && row.is_docs_only() == docs_only
                })
                .expect("the catalog has such a method row")
        };
        let mut table = SymbolTable::new();
        let reflected = built_in_method(&mut table, method(false), prim(Character));
        let docs_only = built_in_method(&mut table, method(true), ResolvedType::Unknown);
        table.record_method_overload(reflected, docs_only);
        // The documentation-only row has the same empty parameter list and the type `Unknown`,
        // as the resolve pass gives it. It would make the call `Unknown` if it were a candidate.
        assert_eq!(call_type(&table, reflected, &[]), prim(Character));
        // The signature readers still see it: it is a declaration of the name.
        assert_eq!(call_candidates(&table, reflected), [reflected, docs_only]);
    }
}
