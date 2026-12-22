//! Built-in types in the resolve pass: which answers are sure, the one symbol of each built-in
//! type a file uses, and the class lattice over them. The source of the answer is the shipped
//! catalog; no supertype of a built-in type gets a symbol.

use std::sync::Arc;

use oxabl_common::FileId;
use oxabl_schema::Schema;

use crate::builtin::{BuiltinTypeId, Catalog};
use crate::coercion::{ClassLattice, Reach};
use crate::{
    AnalysisContext, ClassDescriptor, ClassKind, ClassMembers, ImportContext, IndexAnswer,
    IndexName, IndexRevision, IndexedFileId, ResolvedType, Semantic, SymbolId, SymbolKind,
    WorkspaceIndex, analyze_file,
};

/// An index over a few classes. Every other name is a miss, and every candidate that is a miss
/// was looked up, unless `searches_paths` is false: an index with no path to look on.
struct Workspace {
    classes: &'static [&'static str],
    searches_paths: bool,
}

impl WorkspaceIndex for Workspace {
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        let folded = name.as_atom().as_ref();
        if !self.classes.iter().any(|c| c.eq_ignore_ascii_case(folded)) {
            return IndexAnswer::NotFound;
        }
        IndexAnswer::Found(Arc::new(ClassDescriptor {
            name: name.clone(),
            file: IndexedFileId::new(1),
            kind: ClassKind::Class,
            inherits: None,
            implements: Vec::new(),
            imports: Arc::new(ImportContext::default()),
            members_complete: true,
            other_names: Vec::new(),
            is_abstract: false,
        }))
    }
    fn class_members(&self, _class: &IndexName) -> IndexAnswer<Arc<ClassMembers>> {
        IndexAnswer::NotFound
    }
    fn program(&self, _target: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }
    fn shared_producer(&self, _name: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }
    fn revision(&self) -> IndexRevision {
        IndexRevision::new(1)
    }
    fn searches_any_path(&self) -> bool {
        self.searches_paths
    }
}

/// An index that looked on its paths and found nothing.
const SEARCHED: Workspace = Workspace {
    classes: &[],
    searches_paths: true,
};

/// The same index with no path to look on: nothing was looked up.
const PATHLESS: Workspace = Workspace {
    classes: &[],
    searches_paths: false,
};

fn analyze_with(source: &str, index: Option<&dyn WorkspaceIndex>) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);
    let ctx = match index {
        Some(index) => ctx.with_index(index),
        None => ctx,
    };
    analyze_file(program.statements, &ctx)
}

fn analyze(source: &str) -> Semantic {
    analyze_with(source, None)
}

/// The declared type of the variable `name`.
fn var_type(sem: &Semantic, name: &str) -> ResolvedType {
    sem.symbols
        .iter()
        .find(|(_, s)| s.kind == SymbolKind::Variable && s.name.as_str() == name)
        .and_then(|(_, s)| s.data_type.clone())
        .expect("the variable is declared")
}

/// The documented name of the built-in type of the variable `name`, if its type is one.
fn builtin_of(sem: &Semantic, name: &str) -> Option<&'static str> {
    match var_type(sem, name) {
        ResolvedType::Class(sym) => sem
            .symbols
            .builtin_class(sym)
            .map(|ty| Catalog::shipped().ty(ty).name()),
        _ => None,
    }
}

fn class_of(sem: &Semantic, name: &str) -> SymbolId {
    match var_type(sem, name) {
        ResolvedType::Class(sym) => sym,
        other => panic!("`{name}` has the type {other:?}"),
    }
}

/// The symbols that stand for a built-in type, by documented name.
/// The built-in types that the file names: each has the symbol that every file shares, and the
/// arena holds none.
fn type_symbols(sem: &Semantic) -> Vec<&'static str> {
    assert!(
        sem.symbols
            .iter()
            .all(|(sym, _)| sem.symbols.builtin_class(sym).is_none()),
        "the arena holds no symbol of a built-in type"
    );
    let mut names: Vec<_> = sem
        .builtin_uses()
        .types
        .iter()
        .map(|ty| Catalog::shipped().ty(*ty).name())
        .collect();
    names.sort_unstable();
    names
}

#[test]
fn a_qualified_name_is_sure_with_no_index() {
    let sem = analyze(
        "DEFINE VARIABLE e AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE s AS OpenEdge.Core.String NO-UNDO.\n\
         e = NEW Progress.Lang.AppError().\n",
    );
    assert_eq!(builtin_of(&sem, "e"), Some("Progress.Lang.AppError"));
    assert_eq!(builtin_of(&sem, "s"), Some("OpenEdge.Core.String"));
}

#[test]
fn the_first_wildcard_is_sure() {
    let sem = analyze("USING Progress.Lang.*.\nDEFINE VARIABLE e AS AppError NO-UNDO.\n");
    assert_eq!(builtin_of(&sem, "e"), Some("Progress.Lang.AppError"));
}

#[test]
fn an_earlier_import_that_was_not_looked_up_is_not_sure() {
    let source = "USING acme.*.\nUSING Progress.Lang.*.\nDEFINE VARIABLE e AS AppError NO-UNDO.\n";
    assert_eq!(var_type(&analyze(source), "e"), ResolvedType::Unknown);
    assert_eq!(
        var_type(&analyze_with(source, Some(&PATHLESS)), "e"),
        ResolvedType::Unknown
    );
    // An index that searched every candidate makes it sure.
    let searched = analyze_with(source, Some(&SEARCHED));
    assert_eq!(builtin_of(&searched, "e"), Some("Progress.Lang.AppError"));

    let explicit = "USING acme.AppError.\nDEFINE VARIABLE e AS AppError NO-UNDO.\n";
    assert_eq!(var_type(&analyze(explicit), "e"), ResolvedType::Unknown);
}

#[test]
fn a_bare_name_is_not_sure_before_the_unnamed_package_was_looked_up() {
    let source = "DEFINE VARIABLE e AS AppError NO-UNDO.\n";
    assert_eq!(var_type(&analyze(source), "e"), ResolvedType::Unknown);
    let searched = analyze_with(source, Some(&SEARCHED));
    assert_eq!(builtin_of(&searched, "e"), Some("Progress.Lang.AppError"));
}

#[test]
fn an_answer_that_is_not_sure_still_names_the_built_in_type_for_completion() {
    let sem = analyze("DEFINE VARIABLE e AS AppError NO-UNDO.\n");
    let decl = sem
        .symbols
        .iter()
        .find(|(_, s)| s.name.as_str() == "e")
        .map(|(sym, _)| sym)
        .expect("the variable is declared");
    let ty = sem.symbols.builtin_type(decl).expect("a built-in type");
    assert_eq!(Catalog::shipped().ty(ty).name(), "Progress.Lang.AppError");
    assert!(
        sem.symbols.builtin_class(decl).is_none(),
        "a variable is no type symbol"
    );
    assert!(type_symbols(&sem).is_empty());
}

#[test]
fn a_class_of_the_file_named_like_a_built_in_type_wins() {
    let sem = analyze(
        "CLASS AppError:\n\
         METHOD PUBLIC VOID Go():\n\
         DEFINE VARIABLE e AS AppError NO-UNDO.\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    let sym = class_of(&sem, "e");
    assert!(sem.symbols.builtin_class(sym).is_none());
}

#[test]
fn a_progress_type_is_the_built_in_one_whatever_the_workspace_holds() {
    let workspace = Workspace {
        classes: &["Progress.Lang.AppError", "OpenEdge.Core.String"],
        searches_paths: true,
    };
    let sem = analyze_with(
        "DEFINE VARIABLE e AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE s AS OpenEdge.Core.String NO-UNDO.\n",
        Some(&workspace),
    );
    assert_eq!(builtin_of(&sem, "e"), Some("Progress.Lang.AppError"));
    // An `OpenEdge.*` copy in the workspace wins: the index is asked first.
    let workspace_class = class_of(&sem, "s");
    assert!(sem.symbols.builtin_class(workspace_class).is_none());
    assert_eq!(
        sem.symbols.get(workspace_class).name.as_str(),
        "openedge.core.string"
    );
}

#[test]
fn the_unnamed_package_comes_before_the_implicit_import_and_after_a_wildcard() {
    let workspace = Workspace {
        classes: &["AppError"],
        searches_paths: true,
    };
    let bare = analyze_with("DEFINE VARIABLE e AS AppError NO-UNDO.\n", Some(&workspace));
    assert!(
        sem_class_is_workspace(&bare, "e"),
        "the unnamed package answers first"
    );
    let wildcard = analyze_with(
        "USING Progress.Lang.*.\nDEFINE VARIABLE e AS AppError NO-UNDO.\n",
        Some(&workspace),
    );
    assert_eq!(builtin_of(&wildcard, "e"), Some("Progress.Lang.AppError"));
    // With no unnamed-package class, the implicit import gives the built-in type.
    let implicit = analyze_with("DEFINE VARIABLE e AS AppError NO-UNDO.\n", Some(&SEARCHED));
    assert_eq!(builtin_of(&implicit, "e"), Some("Progress.Lang.AppError"));
}

fn sem_class_is_workspace(sem: &Semantic, name: &str) -> bool {
    let sym = class_of(sem, name);
    sem.symbols.builtin_class(sym).is_none() && sem.symbols.indexed_class_name(sym).is_some()
}

#[test]
fn a_generic_type_has_no_type() {
    let sem =
        analyze("DEFINE VARIABLE l AS Progress.Collections.List<OpenEdge.Core.String> NO-UNDO.\n");
    assert_eq!(var_type(&sem, "l"), ResolvedType::Unknown);
}

#[test]
fn a_file_has_one_symbol_for_each_built_in_type_and_none_for_a_supertype() {
    let sem = analyze(
        "DEFINE VARIABLE a AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE b AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE s AS Progress.Lang.SysError NO-UNDO.\n\
         a = NEW Progress.Lang.AppError().\n",
    );
    assert_eq!(class_of(&sem, "a"), class_of(&sem, "b"));
    // `ProError`, `Error` and `Object` are the supertypes of the two classes: none of them
    // is a symbol.
    assert_eq!(
        type_symbols(&sem),
        ["Progress.Lang.AppError", "Progress.Lang.SysError"]
    );
}

#[test]
fn a_file_with_no_built_in_type_makes_no_built_in_symbol() {
    let sem = analyze(
        "DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE c AS Customer NO-UNDO.\n\
         n = 1.\n",
    );
    assert!(type_symbols(&sem).is_empty());
}

#[test]
fn the_symbol_of_a_built_in_type_has_its_kind() {
    let sem = analyze("DEFINE VARIABLE a AS Progress.Lang.AppError NO-UNDO.\n");
    let app = class_of(&sem, "a");
    assert_eq!(sem.symbols.get(app).kind, SymbolKind::Class);
    let catalog = Catalog::shipped();
    let interface = catalog
        .types()
        .map(|id| catalog.ty(id))
        .find(|ty| ty.kind() == ClassKind::Interface && !ty.is_generic() && ty.is_reflected())
        .expect("the catalog has an interface");
    let source = format!("DEFINE VARIABLE i AS {} NO-UNDO.\n", interface.name());
    let sem = analyze(&source);
    assert_eq!(
        sem.symbols.get(class_of(&sem, "i")).kind,
        SymbolKind::Interface
    );
}

/// The catalog id of the documented type `name`.
fn type_id(name: &str) -> BuiltinTypeId {
    Catalog::shipped()
        .type_named("", name)
        .expect("the type is documented")
}

#[test]
fn the_lattice_climbs_the_catalog_and_every_class_widens_to_object() {
    let sem = analyze(
        "CLASS Thing:\n\
         METHOD PUBLIC VOID Go():\n\
         DEFINE VARIABLE t AS Thing NO-UNDO.\n\
         DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\n\
         DEFINE VARIABLE a AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE e AS Progress.Lang.Error NO-UNDO.\n\
         DEFINE VARIABLE s AS Progress.Lang.SysError NO-UNDO.\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    let lattice = ClassLattice::new(&sem.symbols);
    let [t, o, a, e, s] = ["t", "o", "a", "e", "s"].map(|n| class_of(&sem, n));
    // Every class symbol widens to `Progress.Lang.Object`, written in its chain or not.
    assert_eq!(lattice.reaches(t, o), Reach::Widens);
    assert_eq!(lattice.reaches(a, o), Reach::Widens);
    assert_eq!(lattice.reaches(s, o), Reach::Widens);
    // A built-in chain climbs the rows of the catalog.
    assert_eq!(lattice.reaches(a, e), Reach::Widens);
    assert_eq!(lattice.reaches(s, a), Reach::DoesNot);
    assert_eq!(lattice.reaches(o, a), Reach::DoesNot);
    // A built-in type never widens to a class of the workspace.
    assert_eq!(lattice.reaches(a, t), Reach::DoesNot);
    assert_eq!(lattice.reaches(o, t), Reach::DoesNot);
    // The catalog and the lattice agree.
    let catalog = Catalog::shipped();
    assert!(
        catalog
            .ty(type_id("Progress.Lang.AppError"))
            .is_subtype_of(type_id("Progress.Lang.Error"))
    );
}

#[test]
fn a_class_of_the_file_with_a_built_in_parent_climbs_into_the_catalog() {
    let sem = analyze(
        "CLASS OrderError INHERITS Progress.Lang.AppError:\n\
         METHOD PUBLIC VOID Go():\n\
         DEFINE VARIABLE me AS OrderError NO-UNDO.\n\
         DEFINE VARIABLE a AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE e AS Progress.Lang.Error NO-UNDO.\n\
         DEFINE VARIABLE s AS Progress.Lang.SysError NO-UNDO.\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    let lattice = ClassLattice::new(&sem.symbols);
    let [me, a, e, s] = ["me", "a", "e", "s"].map(|n| class_of(&sem, n));
    assert_eq!(lattice.reaches(me, a), Reach::Widens);
    assert_eq!(lattice.reaches(me, e), Reach::Widens);
    assert_eq!(lattice.reaches(me, s), Reach::DoesNot);
    assert_eq!(lattice.reaches(a, me), Reach::DoesNot);
}

#[test]
fn a_built_in_parent_that_is_not_sure_leaves_the_chain_open() {
    let sem = analyze(
        "USING acme.*.\n\
         USING Progress.Lang.*.\n\
         CLASS OrderError INHERITS AppError:\n\
         METHOD PUBLIC VOID Go():\n\
         DEFINE VARIABLE me AS OrderError NO-UNDO.\n\
         DEFINE VARIABLE s AS Progress.Lang.SysError NO-UNDO.\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    let lattice = ClassLattice::new(&sem.symbols);
    assert_eq!(
        lattice.reaches(class_of(&sem, "me"), class_of(&sem, "s")),
        Reach::NotKnown
    );
}

#[test]
fn a_chain_that_leaves_the_catalog_is_not_known() {
    let catalog = Catalog::shipped();
    let sys_error = type_id("Progress.Lang.SysError");
    // A type that does not load has its header from the documentation, which can name a
    // supertype that the catalog does not hold.
    let unloaded = catalog
        .types()
        .map(|id| catalog.ty(id))
        .find(|ty| {
            ty.kind() == ClassKind::Class
                && !ty.is_reflected()
                && !ty.is_generic()
                && !ty.is_subtype_of(sys_error)
                && !ty.name().contains('<')
        })
        .expect("a documented class does not load");
    let source = format!(
        "DEFINE VARIABLE u AS {} NO-UNDO.\n\
         DEFINE VARIABLE s AS Progress.Lang.SysError NO-UNDO.\n",
        unloaded.name()
    );
    let sem = analyze(&source);
    let lattice = ClassLattice::new(&sem.symbols);
    assert_eq!(
        lattice.reaches(class_of(&sem, "u"), class_of(&sem, "s")),
        Reach::NotKnown,
        "{}",
        unloaded.name()
    );
}

#[test]
fn a_catch_variable_has_its_class_type() {
    let sem = analyze(
        "DO ON ERROR UNDO, LEAVE:\n\
         CATCH err AS Progress.Lang.Error:\n\
         END CATCH.\n\
         END.\n",
    );
    assert_eq!(builtin_of(&sem, "err"), Some("Progress.Lang.Error"));
}

#[test]
fn a_new_of_a_built_in_class_is_a_value_of_its_type() {
    let sem = analyze(
        "DEFINE VARIABLE e AS Progress.Lang.Error NO-UNDO.\n\
         e = NEW Progress.Lang.AppError().\n",
    );
    let resolved: Vec<_> = sem
        .references
        .iter()
        .filter_map(|(_, r)| match r {
            crate::Resolution::Resolved(sym) => sem.symbols.builtin_class(*sym),
            _ => None,
        })
        .map(|ty| Catalog::shipped().ty(ty).name())
        .collect();
    assert_eq!(resolved, ["Progress.Lang.AppError"]);
}

#[test]
fn a_member_of_a_built_in_type_is_read_from_the_catalog() {
    // The members of a built-in class are read by name from the catalog, with no index: a
    // name the type has resolves to a symbol for its row, and one it does not have records
    // the reason that a workspace class gives for a name it does not have.
    let sem = analyze(
        "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         c = oErr:GetMessage(1).\n\
         c = Progress.Lang.AppError:Foo.\n\
         MESSAGE oErr:NumMessages c.\n",
    );
    let catalog = Catalog::shipped();
    let rows: Vec<_> = sem
        .references
        .iter()
        .filter_map(|(_, r)| match r {
            crate::Resolution::Resolved(sym) => sem.symbols.builtin_member(*sym),
            crate::Resolution::Unresolved { .. } => None,
        })
        .map(|row| {
            let view = catalog.member(row);
            (catalog.ty(view.owner()).name(), view.name())
        })
        .collect();
    assert_eq!(
        rows,
        [
            ("Progress.Lang.ProError", "GetMessage"),
            ("Progress.Lang.ProError", "NumMessages"),
        ]
    );
    let unresolved: Vec<_> = sem
        .references
        .iter()
        .filter_map(|(_, r)| match r {
            crate::Resolution::Unresolved { name, reason } => Some((name.to_string(), *reason)),
            crate::Resolution::Resolved(_) => None,
        })
        .filter(|(_, reason)| *reason == crate::UnresolvedReason::PresentButUnusable)
        .collect();
    assert_eq!(
        unresolved,
        [(
            "foo".to_string(),
            crate::UnresolvedReason::PresentButUnusable
        )]
    );
}

// ---------------------------------------------------------------------------
// Members: the rows of the catalog on the resolve path
// ---------------------------------------------------------------------------

/// The `(owner, name)` of the row of each reference of the file that resolved to a built-in
/// member, in the order of the walk, and the symbols that carry them.
fn member_rows(sem: &Semantic) -> Vec<(&'static str, &'static str, SymbolId)> {
    let catalog = Catalog::shipped();
    let mut rows: Vec<_> = sem
        .references
        .iter()
        .filter_map(|(_, r)| match r {
            crate::Resolution::Resolved(sym) => {
                let row = sem.symbols.builtin_member(*sym)?;
                let view = catalog.member(row);
                Some((catalog.ty(view.owner()).name(), view.name(), *sym))
            }
            crate::Resolution::Unresolved { .. } => None,
        })
        .collect();
    rows.dedup();
    rows
}

#[test]
fn a_member_name_is_one_symbol_for_each_receiver() {
    let sem = analyze(
        "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         n = oErr:NumMessages.\n\
         n = oErr:NumMessages + oErr:NumMessages.\n",
    );
    let rows = member_rows(&sem);
    assert_eq!(rows.len(), 1, "{rows:?}");
    assert_eq!(rows[0].1, "NumMessages");
    // Three uses, one symbol: the first use minted it.
    let uses = sem
        .references
        .iter()
        .filter(|(_, r)| matches!(r, crate::Resolution::Resolved(sym) if *sym == rows[0].2))
        .count();
    assert_eq!(uses, 3);
}

#[test]
fn a_member_of_a_built_in_receiver_is_shared_by_every_file_and_is_a_use_of_each() {
    // Two files name `NumMessages` of `AppError`: the member is one id that the catalog gives,
    // with no symbol of either file, and each file counts its rows as its built-in uses.
    let source = |n: &str| {
        format!(
            "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
             DEFINE VARIABLE {n} AS INTEGER NO-UNDO.\n\
             {n} = oErr:NumMessages.\n"
        )
    };
    let (a, b) = (analyze(&source("n")), analyze(&source("m")));
    let (rows_a, rows_b) = (member_rows(&a), member_rows(&b));
    assert_eq!(rows_a.len(), 1, "{rows_a:?}");
    assert_eq!(rows_a[0].1, "NumMessages");
    assert_eq!(rows_a[0].2, rows_b[0].2, "one id for every file");
    assert!(
        (rows_a[0].2.raw() as usize) >= a.symbols.len(),
        "no symbol of the file stands for the member"
    );
    let row = a.symbols.builtin_member(rows_a[0].2);
    assert!(row.is_some());
    for sem in [&a, &b] {
        assert!(
            row.is_some_and(|row| sem.symbols.builtin_uses().members.contains(&row)),
            "the row is a built-in use of the file"
        );
    }
}

#[test]
fn a_property_that_several_levels_declare_is_judged_by_its_whole_set() {
    // `EntrySet` declares `Size`, and so do the interfaces it implements: the surface keeps a
    // row of each, and a reference reads the set of its rows, which agree on the type. The check
    // pass reads that set through `overload_set_data_type`, for a member that is no method.
    let sem = analyze(
        "DEFINE VARIABLE oSet AS OpenEdge.Core.Collections.EntrySet NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         n = oSet:Size.\n",
    );
    let rows = member_rows(&sem);
    assert_eq!(rows.len(), 1, "{rows:?}");
    let anchor = rows[0].2;
    assert_eq!(rows[0].1, "Size");
    assert!(
        sem.symbols.overloads(anchor).len() > 1,
        "more than one level declares the property"
    );
    assert_eq!(
        sem.symbols.overload_set_data_type(anchor),
        Some(ResolvedType::Primitive(crate::PrimitiveTy::Integer)),
        "the rows of the set agree on the type"
    );
}

#[test]
fn every_member_name_is_one_symbol_past_the_names_the_memo_scans() {
    // More member names of one receiver than the scanned list of the memo holds (16), each
    // used twice: the second use of each finds the symbol of the first.
    const NAMES: [&str; 20] = [
        "Add",
        "Has",
        "GetCharacter",
        "GetLongchar",
        "GetInteger",
        "GetInt64",
        "GetDecimal",
        "GetLogical",
        "GetDate",
        "GetDatetime",
        "GetDatetimeTZ",
        "GetJsonObject",
        "GetJsonArray",
        "GetType",
        "IsNull",
        "Remove",
        "GetNames",
        "ToString",
        "GetClass",
        "Equals",
    ];
    let mut source =
        String::from("DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n");
    for _ in 0..2 {
        for name in NAMES {
            source.push_str(&format!("MESSAGE oJson:{name}(\"a\").\n"));
        }
    }
    let sem = analyze(&source);
    let rows = member_rows(&sem);
    let mut names: Vec<_> = rows.iter().map(|(_, name, _)| *name).collect();
    names.sort_unstable();
    names.dedup();
    assert_eq!(names.len(), NAMES.len(), "{rows:?}");
    let mut symbols: Vec<_> = rows.iter().map(|(_, _, sym)| *sym).collect();
    symbols.sort_unstable_by_key(|sym| sym.raw());
    symbols.dedup();
    assert_eq!(symbols.len(), NAMES.len(), "one symbol for each name");
}

#[test]
fn a_class_of_the_file_with_a_built_in_parent_finds_its_members_with_no_index() {
    let sem = analyze(
        "CLASS app.MyErr INHERITS Progress.Lang.AppError:\n\
         METHOD PUBLIC VOID Go():\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         c = GetMessage(1).\n\
         c = ToString().\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    let rows: Vec<_> = member_rows(&sem)
        .into_iter()
        .map(|(owner, name, _)| (owner, name))
        .collect();
    assert_eq!(
        rows,
        [
            ("Progress.Lang.ProError", "GetMessage"),
            ("Progress.Lang.Object", "ToString")
        ]
    );
}

#[test]
fn every_class_reaches_the_members_of_progress_lang_object_on_a_miss() {
    // A class with no ancestor, and an interface: no index, no built-in type named.
    let sem = analyze(
        "CLASS app.Plain:\n\
         METHOD PUBLIC VOID Go():\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         c = ToString().\n\
         c = THIS-OBJECT:ToString().\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    let owners: Vec<_> = member_rows(&sem)
        .into_iter()
        .map(|(owner, name, _)| (owner, name))
        .collect();
    assert_eq!(owners, [("Progress.Lang.Object", "ToString")]);
}

#[test]
fn a_file_with_no_built_in_name_uses_no_built_in_member() {
    let sem = analyze(
        "CLASS app.Plain:\n\
         METHOD PUBLIC VOID Go():\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         n = LENGTH(\"x\").\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    assert!(member_rows(&sem).is_empty());
    assert!(sem.builtin_uses().types.is_empty());
    assert!(sem.builtin_uses().members.is_empty());
}

#[test]
fn the_built_in_uses_of_a_file_are_its_types_and_member_rows_sorted() {
    let sem = analyze(
        "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         c = oErr:ToString().\n\
         n = oErr:NumMessages.\n\
         c = oErr:GetMessage(1).\n",
    );
    let catalog = Catalog::shipped();
    let uses = sem.builtin_uses();
    assert!(uses.types.windows(2).all(|pair| pair[0] < pair[1]));
    assert!(uses.members.windows(2).all(|pair| pair[0] < pair[1]));
    let types: Vec<_> = uses.types.iter().map(|ty| catalog.ty(*ty).name()).collect();
    assert!(types.contains(&"Progress.Lang.AppError"), "{types:?}");
    let members: Vec<_> = uses
        .members
        .iter()
        .map(|row| catalog.member(*row).name())
        .collect();
    for name in ["GetMessage", "NumMessages", "ToString"] {
        assert!(members.contains(&name), "{members:?}");
    }
}

#[test]
fn a_protected_member_is_reached_inside_a_subclass_and_not_through_an_instance() {
    let inside = analyze(
        "CLASS app.MyArray INHERITS OpenEdge.Core.Collections.Array:\n\
         METHOD PUBLIC INTEGER Go():\n\
         RETURN Length.\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    assert_eq!(
        member_rows(&inside)
            .into_iter()
            .map(|(owner, name, _)| (owner, name))
            .collect::<Vec<_>>(),
        [("OpenEdge.Core.Collections.Array", "Length")]
    );
    let outside = analyze(
        "DEFINE VARIABLE oArr AS OpenEdge.Core.Collections.Array NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         n = oArr:Length.\n\
         n = oArr:Size.\n",
    );
    let rows: Vec<_> = member_rows(&outside)
        .into_iter()
        .map(|(_, name, _)| name)
        .collect();
    assert_eq!(rows, ["Size"]);
}

#[test]
fn an_enum_value_is_a_static_property_of_the_enum_type() {
    let sem = analyze(
        "DEFINE VARIABLE n AS INT64 NO-UNDO.\n\
         n = OpenEdge.Core.HashAlgorithmEnum:SHA-256:GetValue().\n",
    );
    let rows: Vec<_> = member_rows(&sem)
        .into_iter()
        .map(|(owner, name, _)| (owner, name))
        .collect();
    assert_eq!(
        rows,
        [
            ("OpenEdge.Core.HashAlgorithmEnum", "SHA-256"),
            ("Progress.Lang.Enum", "GetValue")
        ]
    );
}

#[test]
fn a_type_that_does_not_load_gives_members_with_no_type() {
    // `ProviderConfig` is in the catalog from its documentation only: its rows resolve and
    // none has a type.
    let sem = analyze(
        "DEFINE VARIABLE oCfg AS OpenEdge.Security.Provider.ProviderConfig NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         n = oCfg:FileCheckInterval.\n",
    );
    let (.., sym) = member_rows(&sem)[0];
    assert_eq!(sem.symbols.get(sym).data_type, Some(ResolvedType::Unknown));
}

#[test]
fn two_variables_of_one_built_in_type_read_one_symbol_for_a_member() {
    let sem = analyze(
        "DEFINE VARIABLE oA AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE oB AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         n = oA:NumMessages + oB:NumMessages.\n",
    );
    // The receiver of both is the one symbol of the type: the two uses are one member symbol.
    assert_eq!(member_rows(&sem).len(), 1);
}
