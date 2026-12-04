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
        // The candidates of a method are linked under the first symbol.
        let candidates = sem
            .symbols
            .method_overloads(*anchor)
            .map_or_else(|| vec![*anchor], <[crate::SymbolId]>::to_vec);
        for sym in candidates {
            let Some(row) = sem.symbols.builtin_member(sym) else {
                continue;
            };
            if sem.symbols.get(sym).flags.contains(SymbolFlags::STATIC) == statik {
                names.insert(catalog.member(row).name().to_ascii_lowercase());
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
