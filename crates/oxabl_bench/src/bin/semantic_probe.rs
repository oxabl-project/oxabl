//! The warm, isolated measure of one pass of `oxabl_semantic` on one fixture of
//! `semantic_bench`: the gate of every step of the built-in classes
//! (`docs/design/builtin-classes-steps.md`, "Cost").
//!
//! Usage: semantic-probe --list
//!        semantic-probe <fixture> <resolve|analyze_file>
//!        semantic-probe --catalog <members_named|type_named|member_name|type_ref|params>
//!
//! The fixtures and the indexes are those of `semantic_bench.rs`: one source file
//! (`crates/oxabl_semantic/benches/semantic_fixtures/mod.rs`) that both include. The probe does
//! one warm-up pass, so the lazy statics and the atom table are not counted, and then one pass
//! that it measures: it prints the allocations and the bytes of that pass, and the pass runs
//! inside `probe_resolve` or `probe_analyze_file`, which callgrind can collect alone:
//!
//! ```text
//! valgrind --tool=callgrind --toggle-collect='*probe_resolve*' semantic-probe tiny resolve
//! ```

use std::process::ExitCode;

use oxabl_bench::alloc::{Counting, Usage, measure};
use oxabl_common::FileId;
use oxabl_schema::{Schema, SchemaLoader};
use oxabl_semantic::{AnalysisContext, Semantic, analyze_file, declare_pass, resolve_pass};
use oxabl_workspace::InMemoryFileSystem;

#[path = "../../../oxabl_semantic/benches/semantic_fixtures/mod.rs"]
mod semantic_fixtures;

#[path = "semantic_probe/catalog.rs"]
mod catalog;

use semantic_fixtures::{Environment, Fixture, bench_df, fixtures, parse_program};

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// The pass that the probe measures.
#[derive(Clone, Copy)]
enum Pass {
    Resolve,
    AnalyzeFile,
}

fn usage() -> ExitCode {
    eprintln!(
        "usage: semantic-probe --list | semantic-probe <fixture> <resolve|analyze_file> | \
         semantic-probe --catalog <{}>",
        catalog::READS.join("|")
    );
    ExitCode::from(2)
}

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    match args.as_slice() {
        [flag] if flag == "--list" => {
            for fixture in fixtures() {
                println!("{}/{}", fixture.group, fixture.name);
            }
            ExitCode::SUCCESS
        }
        [flag, read] if flag == "--catalog" => catalog::run(read),
        [name, pass] => {
            let pass = match pass.as_str() {
                "resolve" => Pass::Resolve,
                "analyze_file" => Pass::AnalyzeFile,
                _ => return usage(),
            };
            let Some(fixture) = fixtures().into_iter().find(|f| f.name == name) else {
                eprintln!("semantic-probe: no fixture named {name}");
                return ExitCode::from(2);
            };
            run(&fixture, pass)
        }
        _ => usage(),
    }
}

/// The schema of a fixture: the two tables of the schema fixture, else none.
fn schema_of(fixture: &Fixture) -> Result<Schema, String> {
    if !matches!(fixture.environment, Environment::Schema) {
        return Ok(Schema::empty());
    }
    let path = std::path::PathBuf::from("/probe.df");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(path.clone(), bench_df());
    let (schema, diagnostics) = SchemaLoader::load_files(&[path], &fs);
    if diagnostics.is_empty() {
        Ok(schema)
    } else {
        Err(format!("the schema fixture did not load: {diagnostics:?}"))
    }
}

fn run(fixture: &Fixture, pass: Pass) -> ExitCode {
    let schema = match schema_of(fixture) {
        Ok(schema) => schema,
        Err(message) => {
            eprintln!("semantic-probe: {message}");
            return ExitCode::FAILURE;
        }
    };
    let parsed = parse_program(&fixture.source);
    let program = parsed.statements;
    let ctx = AnalysisContext::new(FileId::new(1), &fixture.source, &schema, &parsed.pools);
    let ctx = match fixture.environment.index() {
        Some(index) => ctx.with_index(index),
        None => ctx,
    };
    // The same pass once before the measure: the first read of the catalog and the atom table
    // belong to the process, not to the pass.
    match pass {
        Pass::Resolve => warm_resolve(program, &ctx),
        Pass::AnalyzeFile => warm_analyze_file(program, &ctx),
    }
    let used = match pass {
        Pass::Resolve => {
            let (tree, mut symbols, _diagnostics, revision) = declare_pass(program, &ctx);
            measure(|| probe_resolve(program, &ctx, &tree, &mut symbols, revision)).1
        }
        Pass::AnalyzeFile => measure(|| probe_analyze_file(program, &ctx)).1,
    };
    // A twin that its index does not serve would measure the unresolved names, not the surface
    // walk (`semantic_bench.rs` asserts the same).
    if let Environment::Twin(index) = &fixture.environment
        && index.member_calls() == 0
    {
        eprintln!("semantic-probe: {}: the index gave no member", fixture.name);
        return ExitCode::FAILURE;
    }
    print_usage(fixture, pass, used);
    ExitCode::SUCCESS
}

fn print_usage(fixture: &Fixture, pass: Pass, used: Usage) {
    let pass = match pass {
        Pass::Resolve => "resolve",
        Pass::AnalyzeFile => "analyze_file",
    };
    println!(
        "{} {pass} allocations={} bytes={}",
        fixture.name, used.allocations, used.bytes
    );
}

/// The warm-up of `resolve`: its own function, so callgrind does not collect it.
#[inline(never)]
fn warm_resolve(program: oxabl_ast::StmtList, ctx: &AnalysisContext<'_>) {
    let (tree, mut symbols, _diagnostics, revision) = declare_pass(program, ctx);
    let (references, types, ..) = resolve_pass(program, ctx, &tree, &mut symbols, revision);
    std::hint::black_box((&references, &types, &symbols));
}

/// The warm-up of `analyze_file`.
#[inline(never)]
fn warm_analyze_file(program: oxabl_ast::StmtList, ctx: &AnalysisContext<'_>) {
    std::hint::black_box(analyze_file(program, ctx));
}

/// The measured `resolve_pass`.
#[inline(never)]
fn probe_resolve(
    program: oxabl_ast::StmtList,
    ctx: &AnalysisContext<'_>,
    tree: &oxabl_semantic::ScopeTree,
    symbols: &mut oxabl_semantic::SymbolTable,
    revision: oxabl_schema::SchemaRevision,
) {
    let out = resolve_pass(program, ctx, tree, symbols, revision);
    std::hint::black_box(&out);
}

/// The measured `analyze_file`.
#[inline(never)]
fn probe_analyze_file(program: oxabl_ast::StmtList, ctx: &AnalysisContext<'_>) -> Semantic {
    std::hint::black_box(analyze_file(program, ctx))
}
