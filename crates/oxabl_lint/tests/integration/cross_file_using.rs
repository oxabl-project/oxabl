//! `USING` imports, `NEW`, and member access across files: what a
//! package-qualified type name reaches once the workspace index can answer for
//! it, and what it must not.
//!
//! Same harness shape as `cross_file_inheritance.rs`, and for the same reason:
//! these run the real [`BatchIndex`] over an in-memory filesystem rather than a
//! hand-written stub, so what they pin is the resolution every client gets.
//!
//! Three properties recur, because they are the ones a later change is most
//! likely to break:
//!
//! 1. **With no index attached nothing changes.** Every scenario is run twice
//!    and the no-index run must produce today's answer — `External` where an
//!    entry exists at all, and *no entry* where none exists today. That is the
//!    R11 firewall.
//! 2. **The local scope tree wins.** A class declared in the file under analysis
//!    shadows a workspace class reachable under the same name.
//! 3. **A finding is stated, not assumed away.** Where a test says "produces no
//!    finding" it also asserts a sibling shape where the finding genuinely does
//!    fire, so the assertion cannot pass by the rule being inert. The suite used
//!    to require that *no* new finding ever arrived; a cross-file class is a real
//!    type now, so the two class-typed mismatch shapes are enumerated as findings,
//!    and so are the `:`-qualified member shapes, which have the member's type.

use crate::support;

use oxabl_ast::{AstPools, NodeId, RunTarget, StatementKind, StmtList};
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_lint::{LINT0001, LINT0004};
use oxabl_semantic::{
    NamespaceId, PrimitiveTy, Resolution, ResolvedType, SymbolKind, UnresolvedReason,
};

use support::*;

// ---------------------------------------------------------------------------
// Fixtures — synthetic ABL only
// ---------------------------------------------------------------------------

/// The workspace class every scenario imports: one public property, one public
/// method with a declared return type, one protected method, one private method.
const CACHE: &str = r#"CLASS myapp.cache:
    DEFINE PUBLIC PROPERTY entry-count AS INTEGER NO-UNDO GET. SET.
    METHOD PUBLIC CHARACTER fetch-label():
        RETURN "".
    END METHOD.
    METHOD PROTECTED INTEGER shared-slot():
        RETURN 0.
    END METHOD.
    METHOD PRIVATE INTEGER hidden-slot():
        RETURN 0.
    END METHOD.
END CLASS."#;

/// Path the batch index searches for [`CACHE`] under, given `/src` on the paths:
/// a qualified name maps to a relative path by replacing dots with separators.
const CACHE_PATH: &str = "/src/myapp/cache.cls";

/// The workspace as every scenario sees it.
const WORKSPACE: [(&str, &str); 1] = [(CACHE_PATH, CACHE)];

/// The `(node id, name span)` of the file's sole top-level `USING`.
fn sole_using(stmts: StmtList, pools: &AstPools) -> (NodeId, oxabl_ast::Span) {
    let mut hits: Vec<(NodeId, oxabl_ast::Span)> = pools
        .stmt_iter(stmts)
        .filter_map(|s| match &s.kind {
            StatementKind::Using { id, name_span, .. } => Some((*id, *name_span)),
            _ => None,
        })
        .collect();
    assert_eq!(hits.len(), 1, "fixture must carry exactly one USING");
    hits.pop().expect("checked above")
}

// ---------------------------------------------------------------------------
// The USING statement itself
// ---------------------------------------------------------------------------

#[test]
fn a_using_naming_a_class_that_exists_resolves_on_the_statement() {
    let source = "USING myapp.cache.\nDEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let stmts = program.statements;
    let (using_id, _) = sole_using(stmts, &program.pools);
    let sym = match sem.references.get(using_id) {
        Some(Resolution::Resolved(sym)) => *sym,
        other => panic!("the USING statement must carry a resolved reference, got {other:?}"),
    };
    assert_eq!(sem.symbols.get(sym).name, OxablAtom::from("myapp.cache"));
    assert_eq!(sem.symbols.get(sym).kind, SymbolKind::Class);
    assert_synthesized(&sem, sym, NamespaceId::Types);

    // An import is not a *use*: nothing bumps a count on the imported class, so
    // a future unused-import rule can still tell the two apart.
    assert_eq!(sem.symbols.get(sym).read_count, 0);

    // The firewall. Today a `USING` produces no reference entry at all, and an
    // `External` placeholder would add a row to the analyze envelope of every
    // file that imports anything, on a run where nothing was looked at.
    let (program, plain) = without_index(source);
    let stmts = program.statements;
    let (using_id, _) = sole_using(stmts, &program.pools);
    assert_eq!(plain.references.get(using_id), None);
    assert!(symbols_named(&plain, "myapp.cache").is_empty());
}

#[test]
fn a_using_naming_a_class_no_file_declares_is_reported_on_the_qualified_name() {
    let source = "USING myapp.absent-thing.\nDEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let stmts = program.statements;
    let (using_id, name_span) = sole_using(stmts, &program.pools);
    assert_eq!(
        sem.references.get(using_id),
        Some(&Resolution::Unresolved {
            name: OxablAtom::from("myapp.absent-thing"),
            // `AbsentFromWorkspace`, not `External`: an index was attached, it
            // looked on the configured paths, and no file declares this class.
            reason: UnresolvedReason::AbsentFromWorkspace,
        })
    );
    // The span is the load-bearing half, and this is the diagnostic it was kept
    // for: the finding points at the qualified name, not at the statement.
    assert_eq!(
        &source[name_span.start as usize..name_span.end as usize],
        "myapp.absent-thing"
    );
    let found = lint0001_with_index(source, &WORKSPACE);
    assert_eq!(found.len(), 1, "one finding: {found:?}");
    assert_eq!(
        found[0].span.span, name_span,
        "underlines the imported name"
    );
    assert!(found[0].help.is_some(), "and carries the search-path help");
    assert!(
        lint0001_without_index(source).is_empty(),
        "with nothing attached there is no import entry at all, so nothing fires"
    );

    let (program, plain) = without_index(source);

    let stmts = program.statements;
    let (using_id, _) = sole_using(stmts, &program.pools);
    assert_eq!(plain.references.get(using_id), None);
}

#[test]
fn an_assembly_using_is_external_to_the_source_workspace() {
    let source = "USING Acme.Widget FROM ASSEMBLY.\n\
                  DEFINE VARIABLE v-widget AS CLASS Widget NO-UNDO.\n\
                  v-widget = NEW Widget().\n";

    let (program, sem) = with_index(source, &[]);

    let stmts = program.statements;
    let (using_id, _) = sole_using(stmts, &program.pools);
    assert_eq!(
        sem.references.get(using_id),
        Some(&Resolution::Unresolved {
            name: OxablAtom::from("acme.widget"),
            reason: UnresolvedReason::External,
        })
    );
    assert_eq!(
        unresolved_reasons(&sem, "widget"),
        vec![UnresolvedReason::External]
    );
    assert!(
        lint0001_with_index(source, &[]).is_empty(),
        "assembly types are not expected to have a source file"
    );
}

#[test]
fn a_propath_using_still_reports_a_missing_source_class() {
    let source = "USING Acme.Widget FROM PROPATH.\n";
    assert_eq!(lint0001_with_index(source, &[]).len(), 1);
}

#[test]
fn a_wildcard_using_names_no_single_class_so_it_records_nothing() {
    // It is not a miss and it is not a resolution: `USING myapp.*` has no single
    // target for a reference to point at. Its whole effect is to widen the
    // prefixes a later unqualified name is tried against, which the `NEW` test
    // below observes.
    let source = "USING myapp.*.\nDEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n";
    let (program, sem) = with_index(source, &WORKSPACE);
    let stmts = program.statements;
    let (using_id, _) = sole_using(stmts, &program.pools);
    assert_eq!(sem.references.get(using_id), None);
}

// ---------------------------------------------------------------------------
// NEW
// ---------------------------------------------------------------------------

#[test]
fn new_after_an_explicit_using_resolves_to_that_class() {
    let source = "USING myapp.cache.\n\
                  DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
                  v-cache = NEW cache().\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let _stmts = program.statements;
    // One symbol, not two: the `USING` and the `NEW` share it, which is what
    // makes class identity comparable at all.
    let sym = sole_resolved(&sem, "myapp.cache");
    assert_eq!(sem.symbols.get(sym).kind, SymbolKind::Class);
    assert_synthesized(&sem, sym, NamespaceId::Types);

    let (program, plain) = without_index(source);

    let _stmts = program.statements;
    assert_eq!(
        unresolved_reasons(&plain, "cache"),
        vec![UnresolvedReason::External],
        "today's answer for `NEW` of a USING-imported class"
    );
    assert!(symbols_named(&plain, "myapp.cache").is_empty());
}

#[test]
fn new_fully_qualified_resolves_with_no_using_present() {
    let source = "DEFINE VARIABLE v-cache AS CLASS myapp.cache NO-UNDO.\n\
                  v-cache = NEW myapp.cache().\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let _stmts = program.statements;
    let sym = sole_resolved(&sem, "myapp.cache");
    assert_eq!(sem.symbols.get(sym).kind, SymbolKind::Class);

    let (program, plain) = without_index(source);

    let _stmts = program.statements;
    assert_eq!(
        unresolved_reasons(&plain, "myapp.cache"),
        vec![UnresolvedReason::External]
    );
}

#[test]
fn new_after_a_wildcard_using_resolves_through_the_wildcard() {
    let source = "USING myapp.*.\n\
                  DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
                  v-cache = NEW cache().\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let _stmts = program.statements;
    let sym = sole_resolved(&sem, "myapp.cache");
    assert_eq!(sem.symbols.get(sym).kind, SymbolKind::Class);

    let (program, plain) = without_index(source);

    let _stmts = program.statements;
    assert_eq!(
        unresolved_reasons(&plain, "cache"),
        vec![UnresolvedReason::External]
    );
}

#[test]
fn new_of_a_class_no_file_declares_is_reported() {
    let source = "USING myapp.*.\nv-x = NEW absent-thing().\n";
    let (program, sem) = with_index(source, &WORKSPACE);
    let _stmts = program.statements;
    assert!(
        unresolved_reasons(&sem, "absent-thing").contains(&UnresolvedReason::AbsentFromWorkspace),
        "a `NEW` operand is unambiguously a type name, so a miss is a fact about \
         the workspace rather than a shrug"
    );
    // Two findings: the undeclared `v-x`, and the class name itself. A `NEW`
    // operand is a type name and nothing else, so a miss on it is a name ABL could
    // not instantiate — the span is the whole `NEW absent-thing()` expression,
    // since `class_name` carries none of its own.
    let findings = lint0001_with_index(source, &WORKSPACE);
    assert_eq!(findings.len(), 2, "{findings:?}");
    let class = findings
        .iter()
        .find(|d| d.message.contains("absent-thing"))
        .expect("the class name is reported");
    assert!(class.help.is_some(), "with the search-path help line");
    assert_eq!(
        lint0001_without_index(source).len(),
        1,
        "without an index only the undeclared `v-x` fires — nobody looked for the class"
    );
}

#[test]
fn a_locally_declared_class_wins_over_a_workspace_class_of_the_same_name() {
    // Both are reachable: the wildcard import puts `myapp.cache` within reach
    // under the bare name `cache`, and the file declares its own `cache`.
    let source = "USING myapp.*.\n\
                  CLASS cache:\n\
                      METHOD PUBLIC VOID build():\n\
                          DEFINE VARIABLE v-own AS CLASS cache NO-UNDO.\n\
                          v-own = NEW cache().\n\
                      END METHOD.\n\
                  END CLASS.\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let _stmts = program.statements;
    let sym = sole_resolved(&sem, "cache");
    assert_ne!(
        sem.symbols.get(sym).declaration,
        NodeId::DUMMY,
        "the local declaration wins, so the resolved symbol is a real one"
    );
    assert!(
        symbols_named(&sem, "myapp.cache").is_empty(),
        "the workspace class must not even be synthesized: the scope tree \
         answered first, so the index was never asked"
    );
}

// ---------------------------------------------------------------------------
// Member access through a resolved class type
// ---------------------------------------------------------------------------

/// A `USING`-imported instance, its declaration, and the one statement under
/// test. Shared so each member scenario differs only in its last line.
fn instance_source(last_line: &str) -> String {
    format!(
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
         DEFINE VARIABLE v-label AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
         {last_line}\n"
    )
}

#[test]
fn a_method_call_on_a_using_imported_instance_resolves_with_its_return_type() {
    let source = instance_source("v-label = v-cache:fetch-label().");

    let (program, sem) = with_index(&source, &WORKSPACE);

    let _stmts = program.statements;
    let sym = sole_resolved(&sem, "fetch-label");
    assert_eq!(sem.symbols.get(sym).kind, SymbolKind::Function);
    assert_eq!(
        sem.symbols.get(sym).data_type.as_ref(),
        Some(&ResolvedType::Primitive(PrimitiveTy::Character)),
        "the resolved symbol carries the class's declared return type"
    );
    assert_synthesized(&sem, sym, NamespaceId::Functions);

    // The firewall: today a method name gets no reference entry at all.
    let (program, plain) = without_index(&source);
    let _stmts = program.statements;
    assert!(resolved_to(&plain, "fetch-label").is_empty());
    assert!(symbols_named(&plain, "fetch-label").is_empty());
}

#[test]
fn a_property_read_on_a_using_imported_instance_resolves_and_types() {
    let source = instance_source("v-count = v-cache:entry-count.");

    let (program, sem) = with_index(&source, &WORKSPACE);

    let _stmts = program.statements;
    let sym = sole_resolved(&sem, "entry-count");
    assert_eq!(sem.symbols.get(sym).kind, SymbolKind::Property);
    assert_eq!(
        sem.symbols.get(sym).data_type.as_ref(),
        Some(&ResolvedType::Primitive(PrimitiveTy::Integer))
    );
    assert_synthesized(&sem, sym, NamespaceId::Values);

    let (program, plain) = without_index(&source);

    let _stmts = program.statements;
    assert!(symbols_named(&plain, "entry-count").is_empty());
}

#[test]
fn a_method_call_through_a_using_imported_type_name_resolves() {
    // The receiver-softening path: `cache` is not a local symbol, so today it is
    // rewritten to `External` and the call goes nowhere. With an index it is
    // tried as a type name *first*, and only softened on a miss.
    let source = instance_source("v-label = cache:fetch-label().");

    let (program, sem) = with_index(&source, &WORKSPACE);

    let _stmts = program.statements;
    let class = sole_resolved(&sem, "myapp.cache");
    assert_eq!(sem.symbols.get(class).kind, SymbolKind::Class);
    let member = sole_resolved(&sem, "fetch-label");
    assert_eq!(
        sem.symbols.get(member).data_type.as_ref(),
        Some(&ResolvedType::Primitive(PrimitiveTy::Character))
    );

    let (program, plain) = without_index(&source);

    let _stmts = program.statements;
    assert_eq!(
        unresolved_reasons(&plain, "cache"),
        vec![UnresolvedReason::External],
        "today's answer: an unresolved receiver is softened, never reported"
    );
}

#[test]
fn a_local_variable_receiver_is_never_shadowed_by_a_workspace_class() {
    // The ordering rule, from the other side: a variable *named* like the
    // imported class must keep resolving to itself.
    let source = "USING myapp.cache.\n\
                  DEFINE VARIABLE cache AS CHARACTER NO-UNDO.\n\
                  DEFINE VARIABLE v-label AS CHARACTER NO-UNDO.\n\
                  v-label = cache.\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let _stmts = program.statements;
    let sym = sole_resolved(&sem, "cache");
    assert_eq!(sem.symbols.get(sym).kind, SymbolKind::Variable);
    assert_ne!(sem.symbols.get(sym).declaration, NodeId::DUMMY);
}

#[test]
fn a_method_the_class_does_not_declare_resolves_as_not_found_and_produces_no_finding() {
    let source = instance_source("v-label = v-cache:absent-method().");

    let (program, sem) = with_index(&source, &WORKSPACE);

    let _stmts = program.statements;
    assert!(resolved_to(&sem, "absent-method").is_empty());
    assert!(
        symbols_named(&sem, "absent-method").is_empty(),
        "nothing the class does not offer is synthesized"
    );
    assert_eq!(
        unresolved_reasons(&sem, "absent-method"),
        vec![UnresolvedReason::PresentButUnusable],
        "the class *was* located and consulted, so this is neither `NotInScope` \
         nor `AbsentFromWorkspace` — the two reasons LINT0001 renders"
    );
    assert!(
        lint0001_with_index(&source, &WORKSPACE).is_empty(),
        "a member the class does not declare is not an undefined symbol"
    );

    // The baseline that proves the rule is not simply inert on this fixture: the
    // same missing name called *unqualified* is a genuine undefined symbol, and
    // fires.
    let baseline = instance_source("v-label = absent-method().");
    let fires = lint0001_with_index(&baseline, &WORKSPACE);
    assert_eq!(
        fires.len(),
        1,
        "an unqualified call to a name nothing declares still fires: {fires:?}"
    );
}

#[test]
fn a_protected_or_private_member_is_not_reachable_from_outside_the_class() {
    // The accessibility split this pass owns rather than the index: a subclass
    // inherits `PROTECTED`, but a caller holding an instance does not see it.
    for member in ["shared-slot", "hidden-slot"] {
        let source = instance_source(&format!("v-count = v-cache:{member}()."));
        let (program, sem) = with_index(&source, &WORKSPACE);
        let _stmts = program.statements;
        assert!(
            resolved_to(&sem, member).is_empty(),
            "`{member}` is not part of the class's public surface"
        );
        assert!(
            symbols_named(&sem, member).is_empty(),
            "and nothing is synthesized for it, so a later access-check rule \
             sees a violation rather than a resolved reference"
        );
        assert_eq!(
            unresolved_reasons(&sem, member),
            vec![UnresolvedReason::PresentButUnusable]
        );
        assert!(lint0001_with_index(&source, &WORKSPACE).is_empty());
    }
}

#[test]
fn a_member_of_a_new_expression_resolves_without_an_intervening_variable() {
    let source = "USING myapp.cache.\n\
                  DEFINE VARIABLE v-label AS CHARACTER NO-UNDO.\n\
                  v-label = NEW cache():fetch-label().\n";

    let (program, sem) = with_index(source, &WORKSPACE);

    let _stmts = program.statements;
    let sym = sole_resolved(&sem, "fetch-label");
    assert_eq!(
        sem.symbols.get(sym).data_type.as_ref(),
        Some(&ResolvedType::Primitive(PrimitiveTy::Character))
    );
}

#[test]
fn twenty_references_to_one_member_synthesize_it_once() {
    // The memo, asserted through the symbol table rather than through a call
    // counter: the walk is memoized per class and the member symbol per name, so
    // twenty call sites cost one of each.
    let mut source = String::from(
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
         DEFINE VARIABLE v-label AS CHARACTER NO-UNDO.\n",
    );
    for _ in 0..20 {
        source.push_str("v-label = v-cache:fetch-label().\n");
    }
    let (program, sem) = with_index(&source, &WORKSPACE);
    let _stmts = program.statements;
    assert_eq!(symbols_named(&sem, "fetch-label").len(), 1);
    assert_eq!(symbols_named(&sem, "myapp.cache").len(), 1);
}

// ---------------------------------------------------------------------------
// A cross-file class is a type the lattice knows
// ---------------------------------------------------------------------------

#[test]
fn a_cross_file_class_is_judged_in_both_assignment_directions() {
    // The three shapes the old firewall was written to hold back, each a genuine
    // mistake `type-mismatch-assignment` reports the moment a cross-file class
    // becomes a real `ResolvedType::Class`. All three fire; the third is a
    // `:`-qualified method call, which has the method's return type.
    //
    // Both directions matter because the rule reads the target's type and the
    // value's type from different places — `target_type` off the symbol,
    // the value off the `types` side table — so one direction firing proves
    // nothing about the other.
    let judged = [
        // A `NEW` of a workspace class assigned to a primitive.
        (
            "USING myapp.cache.\n\
             DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
             v-count = NEW cache().\n",
            "INTEGER",
        ),
        // A primitive assigned to a workspace-class-typed variable.
        (
            "USING myapp.cache.\n\
             DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
             v-cache = 5.\n",
            "myapp.cache",
        ),
    ];
    for (source, expected_in_message) in judged {
        let found = lint0004_with_index(source, &WORKSPACE);
        assert_eq!(found.len(), 1, "one mismatch for:\n{source}\ngot {found:?}");
        assert!(
            found[0].message.contains(expected_in_message),
            "the message names the ABL type: {}",
            found[0].message
        );
        assert!(
            lint0004_without_index(source).is_empty(),
            "and it is the index that makes the verdict possible:\n{source}"
        );
    }

    // The third shape: a method return read through `:`-qualified access. The
    // call has the member's declared type, so the rule compares it.
    let colon_qualified = "USING myapp.cache.\n\
         DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
         DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
         v-count = v-cache:fetch-label().\n";
    let found = lint0004_with_index(colon_qualified, &WORKSPACE);
    assert_eq!(
        found.len(),
        1,
        "a `:`-qualified member call is typed: {found:?}"
    );
    assert!(
        found[0].message.contains("CHARACTER"),
        "{}",
        found[0].message
    );
    assert!(lint0004_without_index(colon_qualified).is_empty());
}

#[test]
fn a_locally_declared_class_still_types_as_itself() {
    // The baseline that proves the assertion above is not passing because
    // LINT0004 is inert on assignments involving classes: with the class
    // declared *in this file* the same shape fires, index or no index.
    let source = "CLASS cache:\n\
                  END CLASS.\n\
                  DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
                  v-count = NEW cache().\n";
    assert_eq!(
        lint0004_without_index(source).len(),
        1,
        "a local class produces a real `Class` type, so the mismatch is reported"
    );
    assert_eq!(
        lint0004_with_index(source, &WORKSPACE).len(),
        1,
        "and attaching an index does not change that"
    );
}

#[test]
fn attaching_an_index_adds_exactly_the_enumerated_diagnostics() {
    // Every `USING` / `NEW` / member-access fixture in this file, swept at once
    // across all six lint rules plus the semantic pass. It used to assert that
    // attaching an index added nothing anywhere; the enumeration below is what it
    // adds now: a *class* reaching the lattice produces findings, and so does a
    // *member* reached through `:`-qualified access, which has its declared
    // type. An instance member through the type name (`cache:fetch-label()`)
    // stays silent: oxabl does not say what the compiler accepts there.
    let mismatched = [
        // A `CHARACTER`-returning method on an imported instance, into an INTEGER.
        instance_source("v-count = v-cache:fetch-label()."),
        // The same, through the type name used as a static receiver.
        instance_source("v-count = cache:fetch-label()."),
        // The same, off a `NEW` with no intervening variable.
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
         v-count = NEW cache():fetch-label().\n"
            .to_string(),
        // An INTEGER property read into a CHARACTER, and written from one — both
        // directions, since the rule reads the target's type from one place and the
        // value's from another.
        instance_source("v-label = v-cache:entry-count."),
        instance_source("v-cache:entry-count = v-label."),
    ];

    let scenarios = [
        // Every fixture the tests above use, type-matched ones included, so a change
        // that shifts one of them shows up here too.
        "USING myapp.cache.\nDEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n".to_string(),
        "USING myapp.absent-thing.\nDEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n".to_string(),
        "USING myapp.*.\nDEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n".to_string(),
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
         v-cache = NEW cache().\n"
            .to_string(),
        "DEFINE VARIABLE v-cache AS CLASS myapp.cache NO-UNDO.\n\
         v-cache = NEW myapp.cache().\n"
            .to_string(),
        "USING myapp.*.\n\
         DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
         v-cache = NEW cache().\n"
            .to_string(),
        "USING myapp.*.\nv-x = NEW absent-thing().\n".to_string(),
        "USING myapp.*.\n\
         CLASS cache:\n\
             METHOD PUBLIC VOID build():\n\
                 DEFINE VARIABLE v-own AS CLASS cache NO-UNDO.\n\
                 v-own = NEW cache().\n\
             END METHOD.\n\
         END CLASS.\n"
            .to_string(),
        instance_source("v-label = v-cache:fetch-label()."),
        instance_source("v-count = v-cache:entry-count."),
        instance_source("v-label = cache:fetch-label()."),
        instance_source("v-label = v-cache:absent-method()."),
        instance_source("v-label = absent-method()."),
        // A `PROTECTED` and a `PRIVATE` member reached from outside the class.
        instance_source("v-count = v-cache:shared-slot()."),
        instance_source("v-count = v-cache:hidden-slot()."),
        "USING myapp.cache.\n\
         DEFINE VARIABLE cache AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE v-label AS CHARACTER NO-UNDO.\n\
         v-label = cache.\n"
            .to_string(),
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-label AS CHARACTER NO-UNDO.\n\
         v-label = NEW cache():fetch-label().\n"
            .to_string(),
        // The three class-typed shapes, and a locally declared class.
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
         v-count = NEW cache().\n"
            .to_string(),
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
         v-cache = 5.\n"
            .to_string(),
        "CLASS cache:\n\
         END CLASS.\n\
         DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
         v-count = NEW cache().\n"
            .to_string(),
        "DEFINE VARIABLE c-name AS CHARACTER NO-UNDO.\nRUN VALUE(c-name).\n".to_string(),
    ];

    // The two shapes that gain a finding, named by their source rather than by an
    // index into the list above, so the expectation survives a fixture being
    // reordered and reads as a statement about ABL rather than about array
    // positions.
    // Four shapes gain a finding, in two families. A cross-file *class* reaching
    // the type lattice gives the two LINT0004s; a class name no configured path
    // supplies gives the two LINT0001s — an import of one, and a `NEW` of one.
    let colon_judged = [
        instance_source("v-count = v-cache:fetch-label()."),
        "USING myapp.cache.\n\
         DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
         v-count = NEW cache():fetch-label().\n"
            .to_string(),
        instance_source("v-label = v-cache:entry-count."),
        instance_source("v-cache:entry-count = v-label."),
    ];
    let judged: [(&str, &str); 4] = [
        (
            "USING myapp.absent-thing.\nDEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n",
            LINT0001,
        ),
        ("USING myapp.*.\nv-x = NEW absent-thing().\n", LINT0001),
        (
            "USING myapp.cache.\n\
             DEFINE VARIABLE v-count AS INTEGER NO-UNDO.\n\
             v-count = NEW cache().\n",
            LINT0004,
        ),
        (
            "USING myapp.cache.\n\
             DEFINE VARIABLE v-cache AS CLASS cache NO-UNDO.\n\
             v-cache = 5.\n",
            LINT0004,
        ),
    ];

    let mut gained: Vec<(&str, Vec<&str>)> = Vec::new();
    for source in mismatched.iter().chain(&scenarios) {
        let added = codes_added_by_index(source, &WORKSPACE);
        if !added.is_empty() {
            gained.push((source.as_str(), added));
        }
    }
    let expected: Vec<(&str, Vec<&str>)> = colon_judged
        .iter()
        .map(|source| (source.as_str(), vec![LINT0004]))
        .chain(judged.iter().map(|(source, code)| (*source, vec![*code])))
        .collect();
    assert_eq!(
        gained, expected,
        "these and only these `USING` shapes gain a finding when an index is attached"
    );
}

#[test]
fn a_mismatch_through_a_colon_qualified_member_is_reported_at_the_call_site() {
    // Every ingredient is present and cross-file — the member resolves, its
    // declared `CHARACTER` is on the symbol, the target is a genuinely
    // incompatible `INTEGER` — and the type-check pass types the call with the
    // member's type, so LINT0004 reports it.
    let source = instance_source("v-count = v-cache:fetch-label().");
    let (program, sem) = with_index(&source, &WORKSPACE);
    let _stmts = program.statements;

    let member = sole_resolved(&sem, "fetch-label");
    assert_eq!(
        sem.symbols.get(member).data_type.as_ref(),
        Some(&ResolvedType::Primitive(PrimitiveTy::Character)),
        "the imported member carries its declared type, like any other symbol"
    );
    assert_eq!(
        sem.symbols.get(sole_symbol(&sem, "v-count")).data_type,
        Some(ResolvedType::Primitive(PrimitiveTy::Integer)),
        "and the target is a genuinely incompatible INTEGER"
    );
    assert_eq!(lint0004_with_index(&source, &WORKSPACE).len(), 1);
}

// ---------------------------------------------------------------------------
// Untouched by this unit
// ---------------------------------------------------------------------------

#[test]
fn run_value_still_produces_the_dynamic_arm() {
    // AE2, restated as a non-regression: a run-time-computed target is not a
    // name this unit resolves, and the expression inside it is walked exactly as
    // before — with an index attached and without.
    let source = "DEFINE VARIABLE c-name AS CHARACTER NO-UNDO.\nRUN VALUE(c-name).\n";

    for (label, (stmts, sem)) in [
        ("with an index", with_index(source, &WORKSPACE)),
        ("without one", without_index(source)),
    ] {
        let dynamic = stmts.top_level().any(|s| {
            matches!(
                &s.kind,
                StatementKind::Run {
                    target: RunTarget::Dynamic(_),
                    ..
                }
            )
        });
        assert!(dynamic, "{label}: RUN VALUE must stay the dynamic arm");
        let sym = sole_resolved(&sem, "c-name");
        assert_eq!(
            sem.symbols.get(sym).kind,
            SymbolKind::Variable,
            "{label}: the computed name's expression resolves normally"
        );
        assert!(
            unresolved_reasons(&sem, "c-name").is_empty(),
            "{label}: and carries no unresolved entry"
        );
    }
}
