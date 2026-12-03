//! Every expression of a parse carries the span of its text. A node that keeps
//! the dummy span `0..0` makes each feature that finds a use by span (document
//! highlights, references, rename, semantic tokens) put the use at byte 0.
//!
//! The parser also asserts this at the end of a parse in a build with debug
//! assertions. This test states it for any profile, over the source files of
//! the repository and over the forms that read a name outside the expression
//! funnels, so a new site that builds a node with `Parser::expr` fails here
//! with the text that reached it.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_ast::Span;
use oxabl_parser::try_parse;

/// Forms whose operand is read by a parser function that returns an inner node.
const FORMS: &[&str] = &[
    "DEF VAR c AS CHAR.\nDEF VAR o AS Progress.Lang.Object.\no = DYNAMIC-NEW c ().",
    "DEF VAR c AS CHAR.\nDEF VAR o AS Progress.Lang.Object.\no = DYNAMIC-NEW c (1, c).",
    "DEF VAR c AS CHAR.\nDEF VAR o AS Progress.Lang.Object.\no = DYNAMIC-NEW (c) ().",
    "DEF VAR n AS INT.\nACCUMULATE n (TOTAL).",
    "DEF VAR n AS INT.\nACCUM n (AVERAGE COUNT).",
    "DEF VAR n AS INT.\nFOR EACH Customer:\n  ACCUMULATE n * 2 (TOTAL).\nEND.",
    "DEF VAR n AS INT.\nn = DYNAMIC-FUNCTION(\"f\", n).",
    "DEF VAR n AS INT.\nn = ACCUM TOTAL n.",
];

#[track_caller]
fn assert_spans(label: &str, source: &str) {
    let program = match try_parse(source) {
        Ok(program) => program,
        Err(err) => panic!("{label}: the parser must not panic: {err:?}"),
    };
    for expr in program.pools.exprs.iter() {
        assert_ne!(
            expr.span,
            Span::DUMMY,
            "{label}: an expression has no span: {:?}",
            expr.kind
        );
    }
}

#[test]
fn the_operands_the_funnels_do_not_stamp_have_a_span() {
    for form in FORMS {
        assert_spans(form, form);
    }
}

fn is_source(path: &Path) -> bool {
    matches!(
        path.extension().and_then(|e| e.to_str()),
        Some("p" | "cls" | "i" | "w" | "t" | "abl")
    )
}

/// Collect the ABL files below `dir`, leaving out build output and checkouts.
fn collect(dir: &Path, found: &mut Vec<PathBuf>) {
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        let name = entry.file_name();
        let name = name.to_string_lossy();
        if matches!(
            &*name,
            "target" | "node_modules" | ".git" | ".worktrees" | "artifacts"
        ) {
            continue;
        }
        if path.is_dir() {
            collect(&path, found);
        } else if is_source(&path) {
            found.push(path);
        }
    }
}

#[test]
fn every_expression_of_the_repository_sources_has_a_span() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut files = Vec::new();
    for dir in [
        "crates",
        "scripts",
        "resources",
        "fuzz/corpus",
        "fuzz/findings",
    ] {
        collect(&root.join(dir), &mut files);
    }
    assert!(
        files.len() > 100,
        "the corpus is gone: {} files",
        files.len()
    );
    for file in files {
        let bytes = fs::read(&file).expect("a source file reads");
        let source = String::from_utf8_lossy(&bytes);
        assert_spans(&file.display().to_string(), &source);
    }
}
