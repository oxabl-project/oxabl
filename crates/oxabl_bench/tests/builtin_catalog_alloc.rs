//! The reads of the shipped built-in catalog allocate nothing
//! (`docs/design/builtin-data-layout.md`, "Targets" and "Cost"). The blob is static data that the
//! reader reads in place: a lookup, a walk of a surface or of the supertypes, and the decode with
//! every check make no allocation. Only `write_signature` and `write_page` write text, into a
//! buffer of the caller, and make none when the buffer is large enough.
//!
//! The resolve pass of a file with no built-in answer allocates what it allocated before the
//! catalog (`docs/design/builtin-classes-steps.md`, "The budget"): `tiny`, `medium` and
//! `class_members` of `semantic_bench` have budgets for the allocations and the bytes of one
//! `resolve_pass`, with the band of `alloc_budget.rs`. The count is for the system allocator on
//! x86-64 Linux with the stable Rust of CI; re-measure with
//! `cargo test -p oxabl_bench --test builtin_catalog_alloc -- --nocapture` after a toolchain
//! change.
//!
//! The counters are global, so the measurements run in one test, one after the other.

use oxabl_bench::alloc::{Counting, Usage, measure};
use oxabl_common::FileId;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_schema::Schema;
use oxabl_semantic::builtin::{BuiltinType, Catalog, Tail, shipped_bytes};
use oxabl_semantic::{AnalysisContext, declare_pass, resolve_pass};

#[global_allocator]
static ALLOCATOR: Counting = Counting;

#[test]
fn reads_of_the_shipped_catalog_allocate_nothing() {
    the_fixtures_are_those_of_the_bench();
    // The first call decodes the blob and keeps the view: it is not a read.
    let catalog = Catalog::shipped();
    let list = catalog
        .type_named("OpenEdge.Core.Collections", "IList")
        .expect("a built-in type");
    let name = catalog.member_name("Add").expect("a member name");
    let mut text = String::with_capacity(4096);

    let (reads, usage) = measure(|| {
        let mut reads = 0u64;
        reads += lookups(catalog);
        reads += walks(catalog);
        reads += rows(catalog, list, &mut text);
        reads += u64::from(catalog.members_named(list, name).len());
        reads += u64::from(catalog.tail_named(Tail::Object, name).len());
        reads += u64::from(catalog.tail(Tail::Enum).len());
        reads += u64::from(catalog.member_at(catalog.member_count() - 1).is_some());
        reads
    });
    assert!(reads > 10_000, "the reads did their work: {reads}");
    assert_eq!(usage.allocations, 0, "a read of the catalog allocated");
    assert_eq!(usage.bytes, 0);

    let (valid, usage) = measure(|| Catalog::decode(shipped_bytes()).is_some());
    assert!(valid);
    assert_eq!(usage.allocations, 0, "the decode allocated");

    // A read that makes an owned string is a read that allocates: the measure can fail.
    let (_, control) = measure(|| catalog.ty(list).name().to_string());
    assert!(control.allocations > 0, "the guard counts allocations");

    resolve_of_files_with_no_built_in_stays_in_budget();
    resolve_of_built_in_members_stays_in_budget();
}

/// The band around a budget, as a share of it, on both sides (`alloc_budget.rs`): a gain larger
/// than this must lower the budget.
const BAND: f64 = 0.005;

struct Budget {
    fixture: &'static str,
    source: &'static str,
    allocations: u64,
    bytes: u64,
}

/// The sources are those of `crates/oxabl_semantic/benches/semantic_fixtures/mod.rs`; the test
/// `the_fixtures_are_those_of_the_bench` fails when they differ.
const TINY: &str = r#"
DEFINE VARIABLE x AS INTEGER NO-UNDO.
DEFINE VARIABLE y AS CHARACTER NO-UNDO.
ASSIGN x = 42 y = "hello".
MESSAGE x y.
"#;
const MEDIUM: &str = r#"
DEFINE VARIABLE total AS DECIMAL NO-UNDO.
DEFINE VARIABLE count AS INTEGER NO-UNDO.

PROCEDURE sum-range:
    DEFINE INPUT PARAMETER a AS INTEGER NO-UNDO.
    DEFINE INPUT PARAMETER b AS INTEGER NO-UNDO.
    DEFINE OUTPUT PARAMETER result AS INTEGER NO-UNDO.
    ASSIGN result = a + b.
END PROCEDURE.

FUNCTION avg RETURNS DECIMAL (INPUT t AS DECIMAL, INPUT c AS INTEGER):
    RETURN t / c.
END FUNCTION.

DO count = 1 TO 10:
    ASSIGN total = total + count.
END.

MESSAGE total count.
PUT UNFORMATTED total " " count SKIP.
"#;
const CLASS_MEMBERS: &str = r#"
CLASS bench.Node:
    DEFINE PUBLIC PROPERTY Name AS CHARACTER NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Size AS INTEGER NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Tags AS CHARACTER EXTENT 3 NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Next AS bench.Node NO-UNDO GET. SET.
    DEFINE PUBLIC STATIC PROPERTY Count AS INTEGER NO-UNDO GET. SET.
    METHOD PUBLIC INTEGER Score(INPUT p AS INTEGER):
        RETURN p.
    END METHOD.
    METHOD PUBLIC CHARACTER Score(INPUT p AS CHARACTER):
        RETURN p.
    END METHOD.
    METHOD PUBLIC DECIMAL Score(INPUT p AS INTEGER, INPUT q AS INTEGER):
        RETURN p + q.
    END METHOD.
    METHOD PUBLIC bench.Node Link():
        RETURN Next.
    END METHOD.
    METHOD PUBLIC STATIC bench.Node Make(INPUT n AS CHARACTER):
        RETURN NEW bench.Node().
    END METHOD.
    METHOD PUBLIC VOID Walk():
        DEFINE VARIABLE c AS CHARACTER NO-UNDO.
        DEFINE VARIABLE i AS INTEGER NO-UNDO.
        DEFINE VARIABLE d AS DECIMAL NO-UNDO.
        c = THIS-OBJECT:Name.
        i = THIS-OBJECT:Size.
        c = THIS-OBJECT:Next:Name.
        c = THIS-OBJECT:Link():Link():Name.
        i = THIS-OBJECT:Score(1).
        c = THIS-OBJECT:Score("a").
        d = THIS-OBJECT:Score(1, 2).
        i = Score(i).
        c = Score(c).
        i = bench.Node:Count.
        c = bench.Node:Make("x"):Name.
        c = THIS-OBJECT:Tags[1].
        c = CAST(THIS-OBJECT, bench.Node):Name.
        MESSAGE c i d.
    END METHOD.
END CLASS.
"#;

/// The sources are those of `crates/oxabl_semantic/benches/semantic_fixtures/mod.rs`.
const BUILTIN_MEMBERS: &str = r#"
CLASS bench.OrderError INHERITS Progress.Lang.AppError:
    METHOD PUBLIC CHARACTER Describe():
        RETURN GetMessage(1) + STRING(NumMessages).
    END METHOD.
END CLASS.
DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.
DEFINE VARIABLE oErr AS bench.OrderError NO-UNDO.
DEFINE VARIABLE c AS CHARACTER NO-UNDO.
DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.
DEFINE VARIABLE l AS LOGICAL NO-UNDO.
oJson = NEW Progress.Json.ObjectModel.JsonObject().
oJson:Add("a", "b").
oJson:Add("n", 1).
c = oJson:GetCharacter("a").
lc = oJson:GetLongchar("a", "UTF-8").
l = oJson:Has("a").
l = OpenEdge.Core.String:IsQuoted(lc).
MESSAGE Progress.ApplicationServer.AdapterTypes:SOAP:GetValue().
c = oErr:Describe() + oErr:ToString().
DO ON ERROR UNDO, LEAVE:
    c = "x".
    CATCH e AS Progress.Lang.Error:
        c = e:GetMessage(1).
        MESSAGE e:GetMessageNum(1) e:NumMessages.
    END CATCH.
END.
MESSAGE c lc l.
"#;

const BUDGETS: [Budget; 3] = [
    Budget {
        fixture: "tiny",
        source: TINY,
        allocations: 2,
        bytes: 352,
    },
    Budget {
        fixture: "medium",
        source: MEDIUM,
        allocations: 2,
        bytes: 1088,
    },
    Budget {
        fixture: "class_members",
        source: CLASS_MEMBERS,
        allocations: 31,
        bytes: 5697,
    },
];

/// The resolve pass of `builtin_members`: a `CATCH` variable, `JsonObject` calls with overloads, a
/// static call, an enum member and a class of the file that inherits `Progress.Lang.AppError`.
/// Its allocations are the ones that the members cost (step 2 of
/// `docs/design/builtin-classes-steps.md`): the box and the vectors of the `BuiltinRun`, the
/// shared vector of the symbol table that holds the declarations of the overload sets (a row of
/// the catalog has no symbol), the memo of the members by ids, and the anchor symbols. The count
/// is the budget, with the same band: a pull request that makes the pass allocate less lowers
/// it, and one that makes it allocate more states why.
const MEMBERS_BUDGET: Budget = Budget {
    fixture: "builtin_members",
    source: BUILTIN_MEMBERS,
    allocations: 50,
    bytes: 16719,
};

/// One `resolve_pass`, with its `declare_pass` made before the measure.
fn resolve_usage(source: &str) -> Usage {
    let tokens = tokenize(source);
    let parsed = Parser::new(&tokens, source).parse_program();
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let program = parsed.statements;
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::new(1), source, &schema, &parsed.pools);
    let run = || {
        let (tree, mut symbols, _diags, revision) = declare_pass(program, &ctx);
        measure(|| {
            let out = resolve_pass(program, &ctx, &tree, &mut symbols, revision);
            std::hint::black_box(out)
        })
        .1
    };
    // One run first, so the atom table and the lazy statics are not counted.
    let _ = run();
    run()
}

fn within(measured: u64, limit: u64) -> Option<&'static str> {
    if measured as f64 > limit as f64 * (1.0 + BAND) {
        Some("over")
    } else if (measured as f64) < limit as f64 * (1.0 - BAND) {
        Some("below")
    } else {
        None
    }
}

fn resolve_of_files_with_no_built_in_stays_in_budget() {
    let mut problems = Vec::new();
    for budget in &BUDGETS {
        let usage = resolve_usage(budget.source);
        eprintln!("resolve {}: {usage:?}", budget.fixture);
        for (what, measured, limit) in [
            ("allocations", usage.allocations, budget.allocations),
            ("bytes", usage.bytes, budget.bytes),
        ] {
            if let Some(side) = within(measured, limit) {
                problems.push(format!(
                    "resolve {}: {measured} {what}, {side} the budget of {limit} by more than \
                     {}%: a file with no built-in answer allocates what it did before the \
                     catalog, and a gain lowers the budget in the same pull request",
                    budget.fixture,
                    BAND * 100.0
                ));
            }
        }
    }
    assert!(problems.is_empty(), "{}", problems.join("\n"));
}

fn resolve_of_built_in_members_stays_in_budget() {
    let usage = resolve_usage(MEMBERS_BUDGET.source);
    eprintln!("resolve {}: {usage:?}", MEMBERS_BUDGET.fixture);
    let mut problems = Vec::new();
    for (what, measured, limit) in [
        ("allocations", usage.allocations, MEMBERS_BUDGET.allocations),
        ("bytes", usage.bytes, MEMBERS_BUDGET.bytes),
    ] {
        if let Some(side) = within(measured, limit) {
            problems.push(format!(
                "resolve {}: {measured} {what}, {side} the budget of {limit} by more than {}%: \
                 the members of built-in types cost one box, its vectors, the shared vector of the \
                 symbol table, the memo of the members and one symbol for each name, and a \
                 change of that sets the budget again in the same pull request",
                MEMBERS_BUDGET.fixture,
                BAND * 100.0
            ));
        }
    }
    assert!(problems.is_empty(), "{}", problems.join("\n"));
}

/// The fixtures that the budgets count are the fixtures that `semantic_bench` measures. It runs
/// at the start of the one test: a test of its own would run beside the measures, and the
/// harness allocates when a test ends, so the global counter would sometimes count it (the guard
/// failed in 9 runs of 60 before this).
fn the_fixtures_are_those_of_the_bench() {
    let bench = include_str!("../../oxabl_semantic/benches/semantic_fixtures/mod.rs");
    for budget in BUDGETS.iter().chain([&MEMBERS_BUDGET]) {
        assert!(
            bench.contains(budget.source),
            "the fixture {} differs from the one in semantic_fixtures/mod.rs",
            budget.fixture
        );
    }
}

/// A lookup by name of a type, of a member name and of the candidates of a name.
fn lookups(catalog: &Catalog<'_>) -> u64 {
    let mut reads = 0u64;
    for ty in catalog.types() {
        let name = catalog.ty(ty).name();
        let (prefix, simple) = name.rsplit_once('.').unwrap_or(("", name));
        reads += u64::from(catalog.type_named(prefix, simple) == Some(ty));
        for member in catalog.surface(ty) {
            let member_name = catalog.member(member).name_id();
            reads += u64::from(catalog.members_named(ty, member_name).len());
            reads += u64::from(
                catalog
                    .member_name(catalog.name_text(member_name))
                    .is_some(),
            );
        }
    }
    reads
}

/// The walks of the type graph: parents, interfaces, ancestors, subtypes and the subtype test.
fn walks(catalog: &Catalog<'_>) -> u64 {
    let object = catalog
        .type_named("Progress.Lang", "Object")
        .expect("the root");
    let mut reads = 0u64;
    for ty in catalog.types() {
        let view = catalog.ty(ty);
        reads += u64::from(view.parent().is_some());
        reads += view.interfaces().len() as u64;
        reads += view.ancestors().len() as u64;
        reads += view.subtypes().len() as u64;
        reads += view.type_params().len() as u64;
        reads += u64::from(view.is_subtype_of(object));
        reads += u64::from(view.can_new()) + u64::from(view.is_complete());
        reads += view.enum_values().len() as u64;
        reads += u64::from(catalog.constructors(ty).len());
    }
    reads
}

/// The rows of one type, their types and parameters, and the text of a signature and a page.
fn rows(
    catalog: &Catalog<'_>,
    ty: oxabl_semantic::builtin::BuiltinTypeId,
    text: &mut String,
) -> u64 {
    let mut reads = 0u64;
    for member in catalog.ty(ty).own_members() {
        let row = catalog.member(member);
        reads += u64::from(row.is_static()) + u64::from(row.is_docs_only());
        reads += u64::from(!matches!(row.ty(), BuiltinType::Void));
        for param in row.params() {
            reads += catalog.str(param.name).len() as u64;
            reads += u64::from(!matches!(param.ty, BuiltinType::Void));
        }
        text.clear();
        row.write_signature(text);
        reads += text.len() as u64;
    }
    text.clear();
    catalog.ty(ty).write_page(text);
    reads + text.len() as u64
}
