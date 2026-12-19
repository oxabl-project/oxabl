//! The MiB/s of each stage of the front end on a workspace, on one thread.
//!
//! ```sh
//! cargo run --release -p oxabl_bench --example front_end_throughput -- <dir> [passes] [stop]
//! ```
//!
//! Reads every ABL file below `<dir>` into memory, then for each root (`.p`,
//! `.w`, `.cls`) preprocesses it with the include paths `<dir>` and
//! `<dir>/src` (those of a `gen-workspace` workspace), lexes the expanded text
//! and parses the tokens. It prints the time and the MiB/s of the expanded
//! text for each stage and for the sum. The parse includes the drop of the
//! tree. No stage reads the disk.
//!
//! `stop` is `preprocess`, `lex` or `parse` (the default): the run ends each
//! root after that stage. `tree` parses and also prints a hash of the `Debug`
//! text of every tree, so two builds can be shown to parse the same trees; it
//! is slow, and its times are not the parser's. Under `perf stat -e instructions`, the difference of
//! two runs is the instructions of a stage, which the load of the machine does
//! not change.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use oxabl_common::FileId;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

const MIB: f64 = 1024.0 * 1024.0;

fn walk(dir: &Path, files: &mut Vec<PathBuf>) {
    let entries = std::fs::read_dir(dir).unwrap_or_else(|e| panic!("{}: {e}", dir.display()));
    for entry in entries {
        let path = entry.expect("a directory entry").path();
        if path.is_dir() {
            walk(&path, files);
        } else if matches!(
            path.extension().and_then(|e| e.to_str()),
            Some("p" | "w" | "cls" | "i")
        ) {
            files.push(path);
        }
    }
}

#[derive(Default)]
struct Totals {
    preprocess: Duration,
    lex: Duration,
    parse: Duration,
    expanded_bytes: u64,
    tokens: u64,
    roots: u64,
    errors: u64,
    /// A hash of every token's kind and span, so two builds can be shown to
    /// lex the same text to the same tokens.
    token_hash: u64,
    /// With `tree`: a hash of the `Debug` text of every tree.
    tree_hash: u64,
}

/// A hash of the text written to it, so a tree's `Debug` text is never held.
struct TreeHash(u64);

impl std::fmt::Write for TreeHash {
    fn write_str(&mut self, text: &str) -> std::fmt::Result {
        for &b in text.as_bytes() {
            self.0 = (self.0 ^ u64::from(b)).wrapping_mul(0x0100_0000_01b3);
        }
        Ok(())
    }
}

fn rate(bytes: u64, time: Duration) -> f64 {
    bytes as f64 / MIB / time.as_secs_f64()
}

fn main() {
    let mut args = std::env::args().skip(1);
    let dir = PathBuf::from(
        args.next()
            .expect("usage: front_end_throughput <dir> [passes]"),
    );
    let passes: u32 = args
        .next()
        .map_or(1, |p| p.parse().expect("passes is a number"));
    let stop = args.next().unwrap_or_else(|| "parse".to_string());
    assert!(
        matches!(stop.as_str(), "preprocess" | "lex" | "parse" | "tree"),
        "stop is preprocess, lex, parse or tree"
    );
    let mut files = Vec::new();
    walk(&dir, &mut files);
    files.sort();
    let mut fs = InMemoryFileSystem::new();
    let mut roots = Vec::new();
    for path in &files {
        let text =
            std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        if path.extension().and_then(|e| e.to_str()) != Some("i") {
            roots.push((path.clone(), text.clone()));
        }
        fs.insert(path.clone(), text);
    }
    let include_paths = vec![dir.clone(), dir.join("src")];
    for pass in 0..passes {
        let mut totals = Totals::default();
        for (_path, source) in &roots {
            let started = Instant::now();
            let text = match Preprocessor::new(&fs, &include_paths).process(FileId::new(1), source)
            {
                Ok(preprocessed) => preprocessed.to_text(),
                Err(_) => {
                    totals.errors += 1;
                    continue;
                }
            };
            let lexing = Instant::now();
            totals.expanded_bytes += text.len() as u64;
            totals.roots += 1;
            if stop == "preprocess" {
                totals.preprocess += lexing - started;
                continue;
            }
            let tokens = tokenize(&text);
            let parsing = Instant::now();
            totals.tokens += tokens.len() as u64;
            for token in &tokens {
                let fields = (token.kind as u64)
                    ^ (u64::from(token.start) << 16)
                    ^ (u64::from(token.end) << 40);
                totals.token_hash = (totals.token_hash ^ fields).wrapping_mul(0x0100_0000_01b3);
            }
            if stop == "lex" {
                totals.preprocess += lexing - started;
                totals.lex += parsing - lexing;
                continue;
            }
            let program = Parser::new(&tokens, &text).parse_program();
            totals.errors += u64::from(!program.errors.is_empty());
            if stop == "tree" {
                let mut hasher = TreeHash(totals.tree_hash);
                write!(hasher, "{program:?}").expect("hashing never fails");
                totals.tree_hash = hasher.0;
            }
            drop(program);
            let done = Instant::now();
            totals.preprocess += lexing - started;
            totals.lex += parsing - lexing;
            totals.parse += done - parsing;
        }
        let all = totals.preprocess + totals.lex + totals.parse;
        let bytes = totals.expanded_bytes;
        println!(
            "pass {pass}: {} roots, {} errors, {:.1} MiB expanded, {} tokens, token hash {:016x}",
            totals.roots,
            totals.errors,
            bytes as f64 / MIB,
            totals.tokens,
            totals.token_hash
        );
        if stop == "tree" {
            println!("  tree hash {:016x}", totals.tree_hash);
        }
        for (stage, time) in [
            ("preprocess", totals.preprocess),
            ("lex", totals.lex),
            ("parse", totals.parse),
            ("lex+parse", totals.lex + totals.parse),
            ("front end", all),
        ] {
            println!(
                "  {stage:<10} {:>8.3} s {:>8.1} MiB/s",
                time.as_secs_f64(),
                rate(bytes, time)
            );
        }
    }
}
