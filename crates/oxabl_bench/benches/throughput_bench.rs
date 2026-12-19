//! The throughput of the front end in bytes per second: the lex, the lex and
//! the parse, and the preprocess, the lex and the parse.
//!
//! - `throughput/lex/{lsp_bench_expanded,1mb}`: `tokenize`.
//! - `throughput/lex_parse/{lsp_bench_expanded,1mb}`: `tokenize`, then
//!   `parse_program`, with the drop of the tree.
//! - `throughput/front_end/lsp_bench`: the preprocessor on `lsp_bench.p` and
//!   its two includes in memory, then the lex and the parse of the text.
//!
//! `lsp_bench_expanded` is `resources/lsp_bench.p` with its includes expanded
//! (about 130 KB), and `1mb` the input of `lexer/large_mixed/1mb`. Each bench
//! sets Criterion's `Throughput::Bytes` to the bytes that the lexer reads (for
//! `front_end`, the expanded text), so Criterion prints MiB/s. The binary uses
//! the system allocator, not the counting one of the other benches, so the
//! numbers have no atomic operation for each allocation.

use std::hint::black_box;

use criterion::{Criterion, Throughput, criterion_group, criterion_main};
use oxabl_bench::fixtures;
use oxabl_common::FileId;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::FileSystem;

fn expand(fs: &dyn FileSystem, include_paths: &[std::path::PathBuf], source: &str) -> String {
    match Preprocessor::new(fs, include_paths).process(FileId::new(1), source) {
        Ok(preprocessed) => preprocessed.to_text().to_string(),
        Err(err) => panic!("lsp_bench.p does not preprocess: {err:?}"),
    }
}

fn lex_parse(source: &str) -> usize {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    program.statements.len()
}

fn bench_throughput(c: &mut Criterion) {
    let (fs, config, _path, root) = fixtures::lsp_bench();
    let expanded = expand(&fs, &config.include_paths, &root);
    let inputs = [
        ("lsp_bench_expanded", expanded.clone()),
        ("1mb", fixtures::large_mixed()),
    ];
    for (_, source) in &inputs {
        lex_parse(source);
    }

    let mut group = c.benchmark_group("throughput");
    group.sample_size(20);
    for (name, source) in &inputs {
        group.throughput(Throughput::Bytes(source.len() as u64));
        group.bench_function(format!("lex/{name}"), |b| {
            b.iter(|| tokenize(black_box(source)).len());
        });
        group.bench_function(format!("lex_parse/{name}"), |b| {
            b.iter(|| lex_parse(black_box(source)));
        });
    }
    group.throughput(Throughput::Bytes(expanded.len() as u64));
    group.bench_function("front_end/lsp_bench", |b| {
        b.iter(|| {
            let text = expand(&fs, &config.include_paths, black_box(&root));
            lex_parse(&text)
        });
    });
    group.finish();
}

criterion_group!(benches, bench_throughput);
criterion_main!(benches);
