//! Replays the inputs of `fuzz/findings/navigate` through the checks of the
//! `navigate` fuzz target, so that a regression fails a pull request and does
//! not wait for the nightly fuzz run. Each part of an input is `source`, then
//! `\0`, then a schema (not used here), then `\0`, then an include.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_pipeline::{LintPipeline, PipelineConfig};
use oxabl_workspace::InMemoryFileSystem;

#[track_caller]
fn assert_inside(label: &str, text: &str, start: u32, end: u32, what: &str) {
    let (start, end) = (start as usize, end as usize);
    assert!(
        start < end && end <= text.len(),
        "{label}: {what} outside its file ({start}..{end})"
    );
    assert!(
        text.is_char_boundary(start) && text.is_char_boundary(end),
        "{label}: {what} off a character boundary ({start}..{end})"
    );
}

/// Definitions and highlights at every offset of the source and the include.
fn replay(name: &str, data: &[u8]) {
    let text = String::from_utf8_lossy(data);
    let mut parts = text.splitn(3, '\0');
    let source = parts.next().unwrap_or_default();
    let _schema = parts.next();
    let include = parts.next().unwrap_or_default();

    let root = PathBuf::from("/w/fuzz.p");
    let include_path = PathBuf::from("/w/inc.i");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(root.clone(), source);
    fs.insert(include_path.clone(), include);
    let config = PipelineConfig {
        include_paths: vec![PathBuf::from("/w")],
        ..PipelineConfig::default()
    };
    let run = LintPipeline::new(&config, &fs);
    let handle = run.with_file(&root);
    let expansion = handle.expand(source);
    let none = |_| None;
    let Some(navigation) = handle.navigation(&expansion, &none) else {
        return;
    };
    for (file, body) in [(&root, source), (&include_path, include)] {
        for offset in 0..=body.len() as u32 {
            let label = format!("{name}: {}@{offset}", file.display());
            for highlight in navigation.highlights(file, offset) {
                let span = highlight.span;
                assert_inside(&label, body, span.start, span.end, "a highlight");
            }
            for target in navigation.definitions(file, offset) {
                let Some(span) = target.span else { continue };
                let text = if target.path == include_path {
                    include
                } else {
                    source
                };
                let label = format!("{label} -> {}", target.path.display());
                assert!(
                    span.start <= span.end && span.end as usize <= text.len(),
                    "{label}: a span outside its file ({}..{})",
                    span.start,
                    span.end
                );
            }
        }
    }
}

#[test]
fn every_stored_navigate_finding_passes_the_checks_of_the_fuzz_target() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../fuzz/findings/navigate");
    let mut count = 0;
    for entry in fs::read_dir(&dir).expect("the findings folder exists") {
        let path = entry.expect("a directory entry").path();
        let data = fs::read(&path).expect("a finding reads");
        replay(&path.display().to_string(), &data);
        count += 1;
    }
    assert!(count >= 2, "findings are missing: {count}");
}
