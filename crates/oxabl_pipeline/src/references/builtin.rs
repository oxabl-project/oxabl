//! Find references of a built-in type or member (`docs/design/builtin-data-layout.md`,
//! "References").
//!
//! The referent of a built-in name is the id of its row in the catalog. In one unit, a use is a
//! navigation site whose symbol has that id in the side map of the symbol table. A member is
//! searched with its family: the rows of the same name that a type, its supertypes and its
//! subtypes declare, because a call through a subclass, an interface or a `CATCH` variable of a
//! supertype reaches the same method. A built-in name has no declaration in the workspace, so the
//! referent has no key and a search finds no declaration.
//!
//! Other files are not found through the dependency graph. The workspace pass keeps the built-in
//! uses of each file, and the daemon gives the files that hold the id to
//! [`Referent::search_builtin`].

use std::collections::HashMap;
use std::path::{Path, PathBuf};

use oxabl_common::VirtualSpan;
use oxabl_index::search;
use oxabl_semantic::builtin::{BuiltinMemberId, BuiltinTypeId, Catalog, Tail};
use oxabl_semantic::{Resolution, Site, SiteTarget, SymbolFlags, SymbolId, SymbolTable};
use oxabl_workspace::is_include_fragment;

use super::{
    BlockerGaps, Gap, Occurrence, ReferenceMemo, Referent, ReverseGraph, Search, contains_folded,
};
use crate::Navigation;

/// What a built-in referent is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum BuiltinReferent {
    /// A type, by its id.
    Type(BuiltinTypeId),
    /// A member: its family, sorted. The row that the cursor named is one of them.
    Member(Box<[BuiltinMemberId]>),
}

impl BuiltinReferent {
    /// Whether the symbol `sym` is a use of this referent.
    fn names(&self, symbols: &SymbolTable, sym: SymbolId) -> bool {
        match self {
            BuiltinReferent::Type(ty) => symbols.builtin_class(sym) == Some(*ty),
            BuiltinReferent::Member(rows) => symbols
                .builtin_member(sym)
                .is_some_and(|row| rows.binary_search(&row).is_ok()),
        }
    }
}

/// The member rows that a call through any type of the family of `row` reaches: the rows of
/// the same name and kind whose declaring type is a supertype or a subtype of the declaring
/// type of `row` (an override, an implementation, an interface member). The result is sorted
/// and holds `row`.
///
/// The types read are the declaring type, its supertypes (the ancestors of the catalog) and its
/// subtypes (a walk of the direct subtypes), not every type of the catalog.
fn family(catalog: &Catalog<'_>, row: BuiltinMemberId) -> Box<[BuiltinMemberId]> {
    let member = catalog.member(row);
    let (name, kind, owner) = (member.name_id(), member.kind(), member.owner());
    let owner_view = catalog.ty(owner);
    let related = |ty: BuiltinTypeId| {
        ty == owner || catalog.ty(ty).is_subtype_of(owner) || owner_view.is_subtype_of(ty)
    };
    let same = |candidate: BuiltinMemberId| {
        let candidate = catalog.member(candidate);
        candidate.kind() == kind && related(candidate.owner())
    };
    let mut rows = vec![row];
    for ty in related_types(catalog, owner) {
        rows.extend(
            catalog
                .members_named(ty, name)
                .into_iter()
                .filter(|candidate| same(*candidate)),
        );
    }
    // The shared tails are not in a surface.
    for tail in [Tail::Object, Tail::Enum, Tail::FlagsEnum] {
        rows.extend(
            catalog
                .tail_named(tail, name)
                .into_iter()
                .filter(|candidate| same(*candidate)),
        );
    }
    rows.sort_unstable();
    rows.dedup();
    assert!(
        rows.binary_search(&row).is_ok(),
        "a family holds its own row"
    );
    rows.into()
}

/// `owner`, its supertypes and its subtypes, each once: the types `ty` with `ty == owner`,
/// `ty.is_subtype_of(owner)` or `owner.is_subtype_of(ty)`. The subtypes are the walk of the direct
/// subtypes, which are the reverse of the direct supertypes whose closure the ancestors are.
fn related_types(catalog: &Catalog<'_>, owner: BuiltinTypeId) -> Vec<BuiltinTypeId> {
    let mut types: Vec<BuiltinTypeId> = vec![owner];
    // The walk visits a type once: the catalog has a bounded count of types.
    let mut seen = vec![false; catalog.type_count() as usize];
    seen[owner.index() as usize] = true;
    let mut next = 0;
    while next < types.len() {
        for sub in catalog.ty(types[next]).subtypes() {
            if !std::mem::replace(&mut seen[sub.index() as usize], true) {
                types.push(sub);
            }
        }
        next += 1;
    }
    assert!(types.len() <= catalog.type_count() as usize);
    types.extend(catalog.ty(owner).ancestors());
    types
}

impl Referent {
    /// The built-in type that this referent is, if it is one.
    pub fn builtin_type(&self) -> Option<BuiltinTypeId> {
        match self.builtin.as_ref()? {
            BuiltinReferent::Type(ty) => Some(*ty),
            BuiltinReferent::Member(_) => None,
        }
    }

    /// The rows of the member family that this referent is, sorted. Empty for any other
    /// referent.
    pub fn builtin_members(&self) -> &[BuiltinMemberId] {
        match self.builtin.as_ref() {
            Some(BuiltinReferent::Member(rows)) => rows,
            _ => &[],
        }
    }

    /// Whether this referent is a built-in type or member.
    pub fn is_builtin(&self) -> bool {
        self.builtin.is_some()
    }

    /// The other files that can name this built-in referent, from `holders`: the files that
    /// the workspace pass found to use its id. The unit that asked and the include files are
    /// left out, and at most `limit` are kept. The gaps are those of the workspace as a whole:
    /// a file that could not be analysed has no recorded uses.
    pub fn search_builtin(
        &self,
        graph: &ReverseGraph,
        (origin, workspace_root): (&Path, Option<&Path>),
        holders: &[PathBuf],
        limit: usize,
    ) -> Search {
        assert!(
            self.is_builtin(),
            "search_builtin is for a built-in referent"
        );
        let origin = search::normalize_lexically(origin);
        let mut units: Vec<PathBuf> = holders
            .iter()
            .filter(|file| !is_include_fragment(file) && **file != origin)
            .cloned()
            .collect();
        units.sort_unstable();
        units.dedup();
        let found = units.len();
        units.truncate(limit);
        let mut gaps = Vec::new();
        if found > limit {
            gaps.push(Gap::of_referent(format!(
                "the search stopped after {limit} of the {found} files that use `{}`",
                self.name
            )));
        }
        let BlockerGaps {
            gaps: workspace_gaps,
            blocking_files,
            skipped,
        } = BlockerGaps::of(graph, false, workspace_root);
        gaps.extend(workspace_gaps);
        Search {
            units,
            gaps,
            counts: Vec::new(),
            hidden: Vec::new(),
            blocking_files,
            skipped,
        }
    }
}

impl Navigation<'_, '_> {
    /// The built-in type or member that the name at byte `offset` of `file` is, or `None` for
    /// any other name. A workspace declaration of the same name is not built in: it is found
    /// by [`referent_at`](Self::referent_at).
    pub fn builtin_referent_at(&self, file: &Path, offset: u32) -> Option<Referent> {
        let file = search::normalize_lexically(file);
        let symbols = &self.model.semantic.symbols;
        let catalog = Catalog::shipped();
        for at in [Some(offset), offset.checked_sub(1)].into_iter().flatten() {
            let Some(virt) = self.expanded_at(&file, at) else {
                continue;
            };
            let Some((sym, span)) = self.innermost_symbol(virt) else {
                continue;
            };
            if let Some(ty) = symbols.builtin_class(sym) {
                let name = simple_name(catalog.ty(ty).name());
                return Some(builtin_referent(name, BuiltinReferent::Type(ty)));
            }
            let row = symbols.builtin_member(sym)?;
            let name = catalog.member(row).name().to_string();
            // The cursor must be on the name, not on the arguments of the call.
            let on_name = self.narrow(span, &name);
            if virt < on_name.start || virt > on_name.end {
                return None;
            }
            let family = BuiltinReferent::Member(family(catalog, row));
            return Some(builtin_referent(name, family));
        }
        None
    }

    /// The symbol that the innermost navigation site holding expanded offset `virt` names, with
    /// the span of the site. A site that names nothing is passed over, as go to definition
    /// does; the first that names a symbol answers, so a variable inside a call hides the call.
    fn innermost_symbol(&self, virt: u32) -> Option<(SymbolId, VirtualSpan)> {
        let mut held: Vec<_> = self
            .model
            .semantic
            .symbols
            .sites()
            .iter()
            .filter(|site| site.span.start <= virt && virt <= site.span.end)
            .collect();
        held.sort_by_key(|site| (site.span.end - site.span.start, site.span.start));
        held.into_iter()
            .find_map(|site| Some((self.site_symbol(&site.target)?, site.span)))
    }

    /// The symbol that a site resolved to.
    fn site_symbol(&self, target: &SiteTarget) -> Option<SymbolId> {
        let semantic = &self.model.semantic;
        let resolved = |node| match semantic.references.get(node)? {
            Resolution::Resolved(sym) => Some(*sym),
            Resolution::Unresolved { .. } => None,
        };
        match target {
            SiteTarget::Symbol(sym) | SiteTarget::Type(Resolution::Resolved(sym)) => Some(*sym),
            SiteTarget::Reference(node) | SiteTarget::Run(node) | SiteTarget::Using(node) => {
                resolved(*node)
            }
            _ => None,
        }
    }

    /// Whether a site resolved to a built-in type or member. Such a name has no key, but it is
    /// not a name that oxabl failed to resolve: it is another referent.
    pub(super) fn resolves_to_builtin(&self, target: &SiteTarget) -> bool {
        let symbols = &self.model.semantic.symbols;
        self.site_symbol(target).is_some_and(|sym| {
            symbols.builtin_class(sym).is_some() || symbols.builtin_member(sym).is_some()
        })
    }

    /// The occurrences of the built-in `referent` in this unit, how many sites named it in text
    /// that has no place in a file, and how many names spelled like it did not resolve. A
    /// built-in name has no declaration, so no occurrence is one.
    pub(super) fn builtin_occurrences(
        &self,
        referent: &Referent,
        builtin: &BuiltinReferent,
    ) -> (Vec<Occurrence>, usize, usize) {
        let symbols = &self.model.semantic.symbols;
        let mut found: Vec<Occurrence> = Vec::new();
        let mut unplaced = 0;
        // Names spelled like the referent, by the place they name: whether some site there
        // resolved.
        let mut spelled: HashMap<(u32, u32), bool> = HashMap::new();
        for site in symbols.sites() {
            let written = self
                .text(site.span)
                .is_some_and(|text| contains_folded(text, &referent.name));
            if !written {
                continue;
            }
            let sym = self.site_symbol(&site.target);
            let unresolved_name = matches!(
                site.target,
                SiteTarget::Reference(_) | SiteTarget::Type(Resolution::Unresolved { .. })
            );
            let span = self.narrow(site.span, &referent.name);
            if (sym.is_some() || unresolved_name) && self.spells(site.span, &referent.name) {
                *spelled.entry((span.start, span.end)).or_default() |= sym.is_some();
            }
            if !sym.is_some_and(|sym| builtin.names(symbols, sym)) {
                continue;
            }
            match self.place_or_site(span) {
                Some(place) => found.push(Occurrence {
                    place,
                    declaration: false,
                    abbreviated: false,
                    write: false,
                    uncertain: false,
                    expanded: span,
                }),
                None => unplaced += 1,
            }
        }
        found.sort_by_key(|occurrence| {
            (
                occurrence.place.path.clone(),
                occurrence.place.span.map(|span| (span.start, span.end)),
            )
        });
        found.dedup_by(|later, kept| later.place == kept.place);
        let unresolved = spelled.values().filter(|resolved| !**resolved).count();
        (found, unplaced, unresolved)
    }

    /// The places in this unit that spell the name of `referent` and that a site resolved to a
    /// symbol that is not the referent: a call there is not one through an object whose class
    /// oxabl does not know. For a built-in referent that is any symbol that no occurrence
    /// covers; for any other referent it is a built-in type or member, which has no key and so
    /// no other answer.
    pub(super) fn resolved_to_other_symbol(
        &self,
        referent: &Referent,
        memo: &mut ReferenceMemo,
    ) -> Vec<(u32, u32)> {
        let sites = self.model.semantic.symbols.sites().iter();
        let place = |site: &Site| {
            let span = self.narrow(site.span, &referent.name);
            (span.start, span.end)
        };
        if referent.is_builtin() {
            return sites
                .filter(|site| self.spells(site.span, &referent.name))
                .filter(|site| self.site_symbol(&site.target).is_some())
                .map(place)
                .collect();
        }
        // Few sites are of a built-in type, and they are the same for each
        // referent of the unit.
        memo.builtin_sites
            .get_or_insert_with(|| {
                sites
                    .filter(|site| self.resolves_to_builtin(&site.target))
                    .cloned()
                    .collect()
            })
            .iter()
            .filter(|site| self.spells(site.span, &referent.name))
            .map(place)
            .collect()
    }

    /// Whether a statement that oxabl recognizes and does not model touched a symbol that is
    /// the built-in `referent`: the names in it are not sites.
    pub(super) fn builtin_named_by_unmodelled_statement(&self, builtin: &BuiltinReferent) -> bool {
        let symbols = &self.model.semantic.symbols;
        symbols.iter().any(|(id, symbol)| {
            symbol
                .flags
                .contains(SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT)
                && builtin.names(symbols, id)
        })
    }
}

/// A referent that is a built-in name: it has no key, no reach and no declaration.
fn builtin_referent(name: String, builtin: BuiltinReferent) -> Referent {
    Referent {
        keys: Vec::new(),
        name,
        reach: Vec::new(),
        gaps: Vec::new(),
        whole_name: true,
        builtin: Some(builtin),
        judged_by_word: false,
    }
}

/// The last part of a qualified type name.
fn simple_name(qualified: &str) -> String {
    qualified
        .rsplit('.')
        .next()
        .unwrap_or(qualified)
        .to_string()
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_semantic::builtin::BuiltinMemberKind;

    fn member(catalog: &Catalog<'_>, ty: &str, name: &str) -> BuiltinMemberId {
        let (package, simple) = ty.rsplit_once('.').expect("a qualified name");
        let ty = catalog
            .type_named(package, simple)
            .expect("a built-in type");
        let name = catalog.member_name(name).expect("a member name");
        catalog
            .members_named(ty, name)
            .into_iter()
            .next()
            .expect("a row of that name")
    }

    fn owners(catalog: &Catalog<'_>, rows: &[BuiltinMemberId]) -> Vec<String> {
        let mut owners: Vec<String> = rows
            .iter()
            .map(|row| catalog.ty(catalog.member(*row).owner()).name().to_string())
            .collect();
        owners.sort();
        owners.dedup();
        owners
    }

    #[test]
    fn a_family_holds_the_supertypes_and_the_subtypes_of_the_declaring_type() {
        let catalog = Catalog::shipped();
        let rows = family(
            catalog,
            member(catalog, "Progress.Lang.AppError", "GetMessage"),
        );
        let owners = owners(catalog, &rows);
        for wanted in ["Progress.Lang.Error", "Progress.Lang.ProError"] {
            assert!(
                owners.iter().any(|owner| owner == wanted),
                "{wanted} in {owners:?}"
            );
        }
    }

    #[test]
    fn a_family_has_one_name_and_one_kind() {
        let catalog = Catalog::shipped();
        let row = member(catalog, "Progress.Lang.AppError", "GetMessage");
        let kind = catalog.member(row).kind();
        let rows = family(catalog, row);
        for member in rows.iter() {
            let member = catalog.member(*member);
            assert_eq!(member.name(), "GetMessage");
            assert_eq!(member.kind(), kind);
            assert_ne!(kind, BuiltinMemberKind::Constructor);
        }
    }

    /// The types that `family` reads are those of a scan of every type of the catalog with the
    /// subtype tests, for every type.
    #[test]
    fn the_related_types_are_those_of_a_scan_of_every_type() {
        let catalog = Catalog::shipped();
        for owner in catalog.types() {
            let owner_view = catalog.ty(owner);
            let scanned: Vec<BuiltinTypeId> = catalog
                .types()
                .filter(|&ty| {
                    ty == owner
                        || catalog.ty(ty).is_subtype_of(owner)
                        || owner_view.is_subtype_of(ty)
                })
                .collect();
            let mut walked = related_types(catalog, owner);
            walked.sort_unstable();
            let len = walked.len();
            walked.dedup();
            assert_eq!(walked.len(), len, "{} has a type twice", owner_view.name());
            assert_eq!(walked, scanned, "{}", owner_view.name());
        }
    }

    #[test]
    fn two_siblings_that_both_have_a_method_are_not_one_family() {
        let catalog = Catalog::shipped();
        let object = member(catalog, "Progress.Json.ObjectModel.JsonObject", "Add");
        // `JsonArray` has a method of the same name: it is no supertype or subtype of
        // `JsonObject`, so its row is another referent.
        let array = member(catalog, "Progress.Json.ObjectModel.JsonArray", "Add");
        assert_ne!(
            catalog.member(array).owner(),
            catalog.member(object).owner()
        );
        let family = family(catalog, object);
        assert!(!family.contains(&array));
        assert_eq!(
            owners(catalog, &family),
            ["Progress.Json.ObjectModel.JsonObject"]
        );
    }
}
