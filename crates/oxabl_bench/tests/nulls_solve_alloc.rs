//! The solve of the facts after a failed `FIND` reuses its facts.
//!
//! A fact is four sets. The solver copies one for each edge that it takes,
//! again in each sweep over a loop. A copy that allocates its sets anew costs
//! four allocations for each edge. This test counts the allocations for each
//! statement that a long loop of failed finds gains.

use oxabl_bench::alloc::{Counting, measure_here};
use oxabl_nulls::NullOptions;

#[global_allocator]
static ALLOCATOR: Counting = Counting;

const BUFFERS: usize = 8;
const FEW: usize = 100;
const MANY: usize = 300;

/// The four sets of each node take 4.2 of this; with a copy that allocates it
/// is 8.5.
const MAX_ALLOCATIONS_PER_STATEMENT: f64 = 5.0;

/// `statements` finds, tests and reads of `BUFFERS` buffers in one loop.
fn program(statements: usize) -> String {
    let mut text = String::from("DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n");
    for b in 0..BUFFERS {
        text.push_str(&format!("DEFINE BUFFER b{b} FOR item.\n"));
    }
    text.push_str("REPEAT:\n");
    for s in 0..statements {
        let b = (s / 3) % BUFFERS;
        text.push_str(&match s % 3 {
            0 => format!("  FIND FIRST b{b} WHERE b{b}.f0 = c NO-LOCK NO-ERROR.\n"),
            1 => format!("  IF AVAILABLE b{b} THEN c = b{b}.f0.\n"),
            _ => format!("  c = b{b}.f0.\n"),
        });
    }
    text.push_str("END.\n");
    text
}

fn allocations(statements: usize) -> u64 {
    let schema = oxabl_schema::test_support::schema_from_df(
        "ADD TABLE \"item\"\n  AREA \"Data\"\n\nADD FIELD \"f0\" OF \"item\" AS character\n  FORMAT \"x(8)\"\n\n.\n",
    );
    let source = program(statements);
    let tokens = oxabl_lexer::tokenize(&source);
    let parsed = oxabl_parser::Parser::new(&tokens, &source).parse_program();
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let options = oxabl_scope::ScopeOptions::default();
    let flow = oxabl_flow::build_file_tokens(
        parsed.statements,
        &parsed.pools,
        &source,
        &tokens,
        &options.flow,
    );
    let scopes = oxabl_scope::analyze_flow(
        oxabl_flow::FileInput::new(parsed.statements, &parsed.pools, &source, &tokens),
        &flow,
        Some(&schema),
        &options,
    );
    let run =
        || oxabl_nulls::analyze_file(&source, &tokens, &flow, &scopes, &NullOptions::default());
    // One run first, so the lazy statics are not counted.
    drop(run());
    let (nulls, usage) = measure_here(run);
    assert!(nulls.exhausted().is_empty(), "the unit was solved");
    assert!(!nulls.missing().is_empty(), "a find can fail before a read");
    usage.allocations
}

#[test]
fn a_solve_copies_its_facts_without_allocating() {
    let few = allocations(FEW);
    let many = allocations(MANY);
    let each = many.saturating_sub(few) as f64 / (MANY - FEW) as f64;
    eprintln!("allocations: {few} for {FEW} statements, {many} for {MANY}: {each} each");
    assert!(
        each <= MAX_ALLOCATIONS_PER_STATEMENT,
        "{each} allocations for each statement, over {MAX_ALLOCATIONS_PER_STATEMENT}: \
         the solve allocates the sets of a fact for each edge that it takes"
    );
}
