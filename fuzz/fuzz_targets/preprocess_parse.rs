#![no_main]

use std::path::PathBuf;

use libfuzzer_sys::fuzz_target;
use oxabl_common::FileId;
use oxabl_lexer::tokenize;
use oxabl_parser::{Parser, StatementCache, StatementCacheLimits};
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::{FileSystem, InMemoryFileSystem};

// The raw parse and the expanded parse (preprocess, then lex and parse) never
// panic, and a parse that copies the statements of a region gives the tree of
// one that parses them.
fuzz_target!(|data: &[u8]| {
    oxabl_fuzz::on_analysis_stack(data, check);
});

fn check(data: &[u8]) {
    let source = String::from_utf8_lossy(data);

    let tokens = tokenize(&source);
    let _ = Parser::new(&tokens, &source).parse_program();
    shared(&source);

    let mut fs = InMemoryFileSystem::new();
    fs.insert(
        PathBuf::from("/inc/a.i"),
        "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n&SCOPED-DEFINE X 1\n",
    );
    fs.insert(PathBuf::from("/inc/b.i"), "{a.i}\n{1} {2} {*} {&X}\n");
    fs.insert(PathBuf::from("/inc/loop.i"), "{loop.i}\n");
    let include_paths = vec![PathBuf::from("/inc")];
    let pp = Preprocessor::new(&fs as &dyn FileSystem, &include_paths);
    if let Ok(expanded) = pp.process(FileId::new(1), &source) {
        let text = expanded.to_text();
        let tokens = tokenize(&text);
        let _ = Parser::new(&tokens, &text).parse_program();
    }
}

/// Parse `source` under other text with one cache: the first parse meets its
/// regions, the second records them and the later ones copy them.
fn shared(source: &str) {
    let cache = StatementCache::new(StatementCacheLimits {
        held_bytes_max: 1 << 20,
        region_bytes_min: 0,
    });
    let third = (source.len() / 3..source.len())
        .find(|&at| source.as_bytes()[at] == b'\n')
        .map_or(0, |at| at + 1);
    let arm = "CASE a:\n WHEN 1 THEN ";
    for before in ["", "x = 1.\n", "DO:\n", arm, "USING p.q.\n", ""] {
        let text = format!("{before}{source}");
        let regions = [0, third].map(|at| (before.len() + at) as u32..text.len() as u32);
        let tokens = tokenize(&text);
        let copied = Parser::new(&tokens, &text)
            .with_shared_regions(&cache, regions)
            .parse_program();
        let parsed = Parser::new(&tokens, &text).parse_program();
        assert_eq!(format!("{copied:?}"), format!("{parsed:?}"));
    }
}
