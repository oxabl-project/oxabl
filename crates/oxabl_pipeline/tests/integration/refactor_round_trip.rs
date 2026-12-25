//! Extract each expression of the repository's ABL fixtures that the action
//! offers, and inline the new variable again.

use std::ops::Range;
use std::path::{Path, PathBuf};

use oxabl_parser::Parser;
use oxabl_pipeline::refactor::{Outcome, Refactoring, refactor};
use oxabl_pipeline::{LintPipeline, PipelineConfig, RangeEdit};
use oxabl_workspace::InMemoryFileSystem;

const PER_FILE: usize = 40;

#[test]
fn an_extracted_variable_inlines_back_to_the_text_it_came_from() {
    let config = PipelineConfig::default();
    let fs = InMemoryFileSystem::new();
    let run = LintPipeline::new(&config, &fs);
    let run = run.with_file(Path::new("/ws/fixture.p"));
    let (mut extracted, mut inlined) = (0, 0);
    for path in fixtures() {
        let Ok(text) = std::fs::read_to_string(&path) else {
            continue;
        };
        // The second form lets a value that can raise an error move.
        let thrown = format!("BLOCK-LEVEL ON ERROR UNDO, THROW.\n{text}");
        for source in [text, thrown] {
            let spans = expressions(&source);
            // Each request analyses the file: a large file gives a sample.
            let step = spans.len().div_ceil(PER_FILE).max(1);
            for span in spans.into_iter().step_by(step) {
                let what = [Refactoring::ExtractVariable];
                let outcomes = refactor(&run, &source, span, &what).unwrap();
                let Outcome::Edits(edits) = &outcomes[0].1 else {
                    continue;
                };
                extracted += 1;
                let edited = apply(&source, edits);
                let context = format!("{}:\n{edited}", path.display());
                assert!(parse_errors(&edited) <= parse_errors(&source), "{context}");
                assert!(
                    findings(&run, &edited) <= findings(&run, &source),
                    "{context}"
                );

                // The cursor on the name in the new declaration.
                let cursor = edits[0].start + edits[0].new_text.find("newVariable").unwrap();
                let what = [Refactoring::InlineVariable];
                let outcomes = refactor(&run, &edited, cursor..cursor, &what).unwrap();
                match &outcomes[0].1 {
                    Outcome::Edits(edits) => {
                        inlined += 1;
                        assert_eq!(bare(&apply(&edited, edits)), bare(&source), "{context}");
                    }
                    // The statement did not start its line, or the name is now
                    // in an argument, which a parameter can write.
                    Outcome::Refused(reason)
                        if reason.contains("shares its line")
                            || reason.contains("in the argument of a call") => {}
                    other => panic!("{other:?} for {context}"),
                }
            }
        }
    }
    assert!(inlined >= 500, "{extracted} extracted, {inlined} inlined");
}

/// Each ABL file under the `tests/fixtures` of a crate.
fn fixtures() -> Vec<PathBuf> {
    let crates = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let mut rest: Vec<PathBuf> = std::fs::read_dir(crates)
        .unwrap()
        .map(|entry| entry.unwrap().path().join("tests/fixtures"))
        .collect();
    let mut found = Vec::new();
    while let Some(path) = rest.pop() {
        if let Ok(entries) = std::fs::read_dir(&path) {
            rest.extend(entries.map(|entry| entry.unwrap().path()));
        } else if path
            .extension()
            .is_some_and(|e| ["p", "w", "cls"].iter().any(|abl| e == *abl))
        {
            found.push(path);
        }
    }
    found.sort();
    found
}

fn expressions(source: &str) -> Vec<Range<usize>> {
    let tokens = oxabl_lexer::tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    let pools = &program.pools;
    let mut spans: Vec<Range<usize>> = pools
        .exprs
        .ids()
        .map(|id| pools.expr(id).span)
        .map(|span| span.start as usize..span.end as usize)
        .filter(|span| span.start < span.end)
        .collect();
    spans.sort_by_key(|span| (span.start, span.end));
    spans.dedup();
    spans
}

fn parse_errors(source: &str) -> usize {
    let tokens = oxabl_lexer::tokenize(source);
    Parser::new(&tokens, source).parse_program().errors.len()
}

fn findings(run: &LintPipeline<'_>, source: &str) -> usize {
    run.run(source).all().count()
}

fn apply(source: &str, edits: &[RangeEdit]) -> String {
    let mut text = source.to_string();
    for edit in edits.iter().rev() {
        text.replace_range(edit.start..edit.end, &edit.new_text);
    }
    text
}

fn bare(source: &str) -> String {
    source
        .chars()
        .filter(|c| !c.is_whitespace() && !matches!(c, '(' | ')'))
        .collect()
}
