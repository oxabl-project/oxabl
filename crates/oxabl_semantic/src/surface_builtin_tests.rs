//! The surface of a built-in class and the resolve pass read one table. For every class of the
//! shipped catalog and each role, the names that `class_surface` lists are the names that the
//! resolve pass finds for a receiver of that role.

use std::collections::BTreeSet;

use oxabl_common::FileId;
use oxabl_schema::Schema;

use crate::builtin::{BuiltinTypeId, Catalog, Tail};
use crate::surface::tail_rows;
use crate::{
    AnalysisContext, ClassKind, ClassRef, MemberOrigin, MemberReach, NullIndex, Resolution,
    Semantic, SymbolFlags, SymbolKind, WorkspaceClasses, analyze_file, class_surface,
};

fn analyze(source: &str) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);
    analyze_file(program.statements, &ctx)
}

/// Whether a row can be the target of a plain reference: an event cannot (a value reference
/// finds no event), so the test leaves the events out on both sides.
fn is_value_row(catalog: &'static Catalog<'static>, id: crate::builtin::BuiltinMemberId) -> bool {
    catalog.member(id).kind() != crate::builtin::BuiltinMemberKind::Event
}

/// Every member name that any row of the surface of `ty` or of a tail has, folded and sorted.
fn candidate_names(catalog: &'static Catalog<'static>, ty: BuiltinTypeId) -> BTreeSet<String> {
    let mut names: BTreeSet<String> = catalog
        .surface(ty)
        .into_iter()
        .filter(|id| is_value_row(catalog, *id))
        .map(|id| catalog.member(id).name().to_ascii_lowercase())
        .collect();
    for tail in [Tail::Object, Tail::Enum, Tail::FlagsEnum] {
        names.extend(
            tail_rows(catalog, tail).map(|id| catalog.member(id).name().to_ascii_lowercase()),
        );
    }
    names
}

/// The names of the built-in rows that the references of `sem` resolved to, when the row is
/// static as the role wants (`statik`). The resolve pass keeps the resolution of the other
/// combinations with no type, so that go to definition still works; a list of members does not
/// offer them.
fn resolved_names(sem: &Semantic, statik: bool) -> BTreeSet<String> {
    let catalog = Catalog::shipped();
    let mut names = BTreeSet::new();
    for (_, resolution) in sem.references.iter() {
        let Resolution::Resolved(anchor) = resolution else {
            continue;
        };
        // The candidates of a method are the overload set of the first symbol.
        for overload in sem.symbols.overloads(*anchor).iter() {
            let crate::Overload::Row(row) = overload else {
                continue;
            };
            if sem
                .symbols
                .overload_flags(overload)
                .contains(SymbolFlags::STATIC)
                == statik
            {
                names.insert(catalog.member(row.member()).name().to_ascii_lowercase());
            }
        }
    }
    names
}

/// The folded names of a surface, with the members that no row of the catalog gave left out.
fn surface_names(surface: &crate::ClassSurface) -> BTreeSet<String> {
    surface
        .members
        .iter()
        .filter(|member| {
            member.kind != SymbolKind::Event
                && matches!(member.origin, MemberOrigin::Builtin { .. })
        })
        .map(|member| member.name.to_ascii_lowercase())
        .collect()
}

/// A program with the references of each name: a call when a row of the name is a method, and a
/// plain access when a row of it is another member, with `receiver` before the colon.
fn references(
    catalog: &'static Catalog<'static>,
    ty: BuiltinTypeId,
    names: &BTreeSet<String>,
    receiver: &str,
) -> String {
    let rows = |name: &str| -> Vec<crate::builtin::BuiltinMemberKind> {
        catalog
            .surface(ty)
            .into_iter()
            .chain(tail_rows(catalog, Tail::Object))
            .chain(tail_rows(catalog, Tail::Enum))
            .chain(tail_rows(catalog, Tail::FlagsEnum))
            .map(|id| catalog.member(id))
            .filter(|row| row.name().eq_ignore_ascii_case(name))
            .map(|row| row.kind())
            .collect()
    };
    let mut text = String::new();
    for name in names {
        let kinds = rows(name);
        let method = |yes: bool| {
            kinds
                .iter()
                .any(|kind| (*kind == crate::builtin::BuiltinMemberKind::Method) == yes)
        };
        if method(true) {
            text.push_str(&format!("    x = {receiver}:{name}().\n"));
        }
        if method(false) {
            text.push_str(&format!("    x = {receiver}:{name}.\n"));
        }
    }
    text
}

/// The types that a test reads: the classes and the interfaces of the catalog whose type
/// answers for itself, which is every type that is not generic.
fn reflected_types(catalog: &'static Catalog<'static>) -> Vec<BuiltinTypeId> {
    catalog
        .types()
        .filter(|ty| {
            let view = catalog.ty(*ty);
            view.is_reflected() && !view.is_generic() && !view.name().contains('<')
        })
        .collect()
}

#[test]
fn the_names_of_a_surface_are_the_names_the_resolve_pass_finds_for_a_value_and_a_type_name() {
    let catalog = Catalog::shipped();
    let types = reflected_types(catalog);
    assert!(types.len() > 1000, "{} types", types.len());
    let mut compared = 0usize;
    for ty in types {
        let view = catalog.ty(ty);
        let names = candidate_names(catalog, ty);
        for (reach, role) in [
            (MemberReach::Instance, "value"),
            (MemberReach::TypeName, "type name"),
        ] {
            let receiver = if reach == MemberReach::Instance {
                "o"
            } else {
                view.name()
            };
            let source = format!(
                "DEFINE VARIABLE o AS {} NO-UNDO.\nDEFINE VARIABLE x AS CHARACTER NO-UNDO.\n{}",
                view.name(),
                references(catalog, ty, &names, receiver)
            );
            let sem = analyze(&source);
            let surface = class_surface(
                &sem,
                &WorkspaceClasses(&NullIndex),
                ClassRef::Builtin(ty),
                reach,
                false,
            );
            let listed = surface_names(&surface);
            let found = resolved_names(&sem, reach == MemberReach::TypeName);
            assert_eq!(
                listed,
                found,
                "{}: the surface of a {role} and the resolve pass differ",
                view.name()
            );
            compared += listed.len();
        }
    }
    assert!(compared > 20_000, "{compared} names compared");
}

#[test]
fn the_names_of_a_surface_are_the_names_the_resolve_pass_finds_inside_a_subclass() {
    let catalog = Catalog::shipped();
    let mut compared = 0usize;
    let mut classes = 0usize;
    for ty in reflected_types(catalog) {
        let view = catalog.ty(ty);
        if view.kind() != ClassKind::Class
            || view.is_final()
            || view.name() == "Progress.Lang.Object"
        {
            continue;
        }
        let names = candidate_names(catalog, ty);
        for (reach, receiver) in [
            (MemberReach::ThisObject, "THIS-OBJECT"),
            (MemberReach::Super, "SUPER"),
            (MemberReach::TypeName, view.name()),
        ] {
            let source = format!(
                "CLASS app.Sub INHERITS {}:\n  METHOD PUBLIC VOID Go():\n    DEFINE VARIABLE x AS CHARACTER NO-UNDO.\n{}  END METHOD.\nEND CLASS.\n",
                view.name(),
                references(catalog, ty, &names, receiver)
            );
            let sem = analyze(&source);
            let sub = sem
                .symbols
                .iter()
                .find(|(_, s)| s.kind == SymbolKind::Class)
                .map(|(sym, _)| sym)
                .expect("the class of the file");
            // The resolve pass reads the type name of a built-in parent from outside: it reaches
            // the `PUBLIC` static members only.
            let reach_of = reach;
            let surface = class_surface(
                &sem,
                &WorkspaceClasses(&NullIndex),
                ClassRef::Local(sub),
                reach_of,
                false,
            );
            assert_eq!(
                surface.complete,
                view.is_complete(),
                "{}: a class that inherits it is whole when it is",
                view.name()
            );
            let listed = surface_names(&surface);
            let found = resolved_names(&sem, reach == MemberReach::TypeName);
            assert_eq!(
                listed,
                found,
                "{}: the surface of `{receiver}` in a subclass and the resolve pass differ",
                view.name()
            );
            compared += listed.len();
        }
        classes += 1;
    }
    assert!(classes > 500, "{classes} classes");
    assert!(compared > 20_000, "{compared} names compared");
}

/// The rows that `tail_rows` reads from the owners of the tails are the rows that the catalog
/// calls its tails: for each member name, `Catalog::tail_named` gives the same rows.
#[test]
fn the_tail_rows_are_the_rows_of_the_catalog_tails() {
    let catalog = Catalog::shipped();
    let mut names: Vec<_> = catalog
        .members()
        .map(|id| catalog.member(id).name_id())
        .collect();
    names.sort();
    names.dedup();
    let mut seen = [0usize; 3];
    for (at, tail) in [Tail::Object, Tail::Enum, Tail::FlagsEnum]
        .into_iter()
        .enumerate()
    {
        let rows: Vec<_> = tail_rows(catalog, tail).collect();
        assert_eq!(
            catalog.tail(tail).into_iter().collect::<Vec<_>>(),
            rows,
            "{tail:?}: Catalog::tail"
        );
        for name in &names {
            let by_name: Vec<_> = rows
                .iter()
                .copied()
                .filter(|id| catalog.member(*id).name_id() == *name)
                .collect();
            let named: Vec<_> = catalog.tail_named(tail, *name).into_iter().collect();
            assert_eq!(named, by_name, "{tail:?}: {}", catalog.name_text(*name));
            seen[at] += by_name.len();
        }
    }
    // Every row of each tail was compared: the 6 members of `Progress.Lang.Object`, the 2
    // `GetEnum` rows of an enum and the 3 flag methods of a flags enum.
    assert_eq!(seen, [6, 2, 3]);
}

/// A source that has no class, and says whether its miss is a fact.
struct Empty {
    searched: bool,
}

impl crate::ClassSource for Empty {
    fn class(
        &self,
        _name: &crate::IndexName,
    ) -> crate::IndexAnswer<std::sync::Arc<crate::ClassDescriptor>> {
        crate::IndexAnswer::NotFound
    }

    fn class_members(
        &self,
        _name: &crate::IndexName,
    ) -> crate::IndexAnswer<std::sync::Arc<crate::ClassMembers>> {
        crate::IndexAnswer::NotFound
    }

    fn classes_in(&self, _package: &str) -> crate::ClassList {
        crate::ClassList::default()
    }

    fn searches_paths(&self) -> bool {
        self.searched
    }
}

#[test]
fn a_built_in_parent_is_read_only_after_a_miss_that_is_a_fact() {
    // `AppError` can be `app.models.AppError` first: a source that did not look for it on its
    // paths gives no fact, so the built-in class is not sure and the class is not read.
    let sem = analyze("USING app.models.*.\nCLASS app.Sub INHERITS AppError:\nEND CLASS.\n");
    let sub = sem
        .symbols
        .iter()
        .find(|(_, s)| s.kind == SymbolKind::Class)
        .map(|(sym, _)| sym)
        .expect("the class of the file");
    let names = |searched: bool| {
        let surface = class_surface(
            &sem,
            &Empty { searched },
            ClassRef::Local(sub),
            MemberReach::ThisObject,
            true,
        );
        (surface_names(&surface), surface.complete)
    };
    let (listed, complete) = names(true);
    assert!(listed.contains("getmessage"), "{listed:?}");
    assert!(complete);
    let (listed, complete) = names(false);
    assert!(!listed.contains("getmessage"), "{listed:?}");
    assert!(!complete);
}

/// The chain of the records a class inherits ends at a built-in class other than
/// `Progress.Lang.Object`: such a class may define any other name. The root of every chain
/// hides nothing.
#[test]
fn a_chain_of_records_ends_opaque_at_a_built_in_class_but_the_root() {
    let opaque = |parent: &str| {
        let source = format!("CLASS app.Sub INHERITS {parent}:\nEND CLASS.\n");
        let tokens = oxabl_lexer::tokenize(&source);
        let program = oxabl_parser::Parser::new(&tokens, &source).parse_program();
        crate::inherited_records(program.statements, &program.pools, &NullIndex).opaque
    };
    assert!(!opaque("Progress.Lang.Object"));
    assert!(opaque("Progress.Lang.AppError"));
}

/// An index of one class, `pkg.base`, that inherits `parent`.
struct Base {
    parent: &'static str,
}

impl crate::WorkspaceIndex for Base {
    fn class(
        &self,
        name: &crate::IndexName,
    ) -> crate::IndexAnswer<std::sync::Arc<crate::ClassDescriptor>> {
        if name.as_atom().as_str() != "pkg.base" {
            return crate::IndexAnswer::NotFound;
        }
        crate::IndexAnswer::Found(std::sync::Arc::new(crate::ClassDescriptor {
            name: name.clone(),
            file: crate::IndexedFileId::new(1),
            kind: ClassKind::Class,
            inherits: Some(crate::IndexName::new(self.parent)),
            implements: Vec::new(),
            imports: Default::default(),
            members_complete: true,
            other_names: Vec::new(),
            is_abstract: false,
        }))
    }

    fn class_members(
        &self,
        _name: &crate::IndexName,
    ) -> crate::IndexAnswer<std::sync::Arc<crate::ClassMembers>> {
        crate::IndexAnswer::Found(std::sync::Arc::default())
    }

    fn program(&self, _target: &crate::IndexName) -> crate::IndexAnswer<crate::IndexedFileId> {
        crate::IndexAnswer::NotFound
    }

    fn shared_producer(
        &self,
        _name: &crate::IndexName,
    ) -> crate::IndexAnswer<crate::IndexedFileId> {
        crate::IndexAnswer::NotFound
    }

    fn revision(&self) -> crate::IndexRevision {
        crate::IndexRevision::new(1)
    }
}

#[test]
fn a_chain_of_records_through_the_workspace_ends_opaque_at_a_built_in_class_but_the_root() {
    let opaque = |parent: &'static str| {
        let source = "CLASS app.Sub INHERITS pkg.base:\nEND CLASS.\n";
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        crate::inherited_records(program.statements, &program.pools, &Base { parent }).opaque
    };
    assert!(!opaque("Progress.Lang.Object"));
    assert!(opaque("Progress.Lang.AppError"));
}

#[test]
fn a_bare_supertype_name_is_a_built_in_type_only_when_no_import_was_left_unread() {
    use crate::resolve::{SupertypeLookup, lookup_supertype_in};
    let source = Empty { searched: true };
    let read = crate::ImportContext::default();
    assert!(matches!(
        lookup_supertype_in(&source, &read, "AppError"),
        SupertypeLookup::Builtin(_)
    ));
    // The file may import a class of that name that the index never read.
    let unread = crate::ImportContext::default().with_unseen_imports();
    assert!(matches!(
        lookup_supertype_in(&source, &unread, "AppError"),
        SupertypeLookup::Missing { .. }
    ));
    // A name with its package is sure.
    assert!(matches!(
        lookup_supertype_in(&source, &unread, "Progress.Lang.AppError"),
        SupertypeLookup::Builtin(_)
    ));
}

/// A source that has a class of every name.
struct Everything;

impl crate::ClassSource for Everything {
    fn class(
        &self,
        name: &crate::IndexName,
    ) -> crate::IndexAnswer<std::sync::Arc<crate::ClassDescriptor>> {
        crate::IndexAnswer::Found(std::sync::Arc::new(crate::ClassDescriptor {
            name: name.clone(),
            file: crate::IndexedFileId::new(1),
            kind: ClassKind::Class,
            inherits: None,
            implements: Vec::new(),
            imports: Default::default(),
            members_complete: true,
            other_names: Vec::new(),
            is_abstract: false,
        }))
    }

    fn class_members(
        &self,
        _name: &crate::IndexName,
    ) -> crate::IndexAnswer<std::sync::Arc<crate::ClassMembers>> {
        crate::IndexAnswer::NotFound
    }

    fn classes_in(&self, _package: &str) -> crate::ClassList {
        crate::ClassList::default()
    }
}

#[test]
fn a_progress_type_is_the_built_in_one_and_a_workspace_class_wins_for_the_others() {
    use crate::resolve::{SupertypeLookup, lookup_supertype_in};
    let imports = crate::ImportContext::default();
    // The AVM implements `Progress.*`: no file of the workspace replaces it.
    assert!(matches!(
        lookup_supertype_in(&Everything, &imports, "Progress.Lang.AppError"),
        SupertypeLookup::Builtin(_)
    ));
    // `OpenEdge.*` is ABL source on the path, where the workspace comes first.
    assert!(matches!(
        lookup_supertype_in(&Everything, &imports, "OpenEdge.Core.String"),
        SupertypeLookup::Class(_)
    ));
}
