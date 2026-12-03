//! A highlight is the span of a name in the file it names. A statement that
//! the parser reads only in part must still give each name its own span.

use std::path::PathBuf;

use oxabl_pipeline::{Highlight, LintPipeline, PipelineConfig};
use oxabl_workspace::InMemoryFileSystem;

/// The highlights at every offset of `source`, with the offset.
fn highlights_everywhere(source: &str) -> Vec<(u32, Highlight)> {
    let root = PathBuf::from("/w/main.p");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(root.clone(), source);
    let config = PipelineConfig::default();
    let run = LintPipeline::new(&config, &fs);
    let handle = run.with_file(&root);
    let expansion = handle.expand(source);
    let none = |_| None;
    let navigation = handle
        .navigation(&expansion, &none)
        .expect("the unit preprocesses");
    (0..=source.len() as u32)
        .flat_map(|at| {
            navigation
                .highlights(&root, at)
                .into_iter()
                .map(move |found| (at, found))
        })
        .collect()
}

#[test]
fn the_name_in_an_accumulate_is_highlighted_where_it_is_written() {
    let source = "DEFINE VARIABLE lv-count AS INTEGER NO-UNDO.\nACCUMULATE lv-count (TOTAL).\n";
    let name = |found: &Highlight| &source[found.span.start as usize..found.span.end as usize];
    let declared = source.find("lv-count").unwrap() as u32;
    let used = source.rfind("lv-count").unwrap() as u32;
    let found = highlights_everywhere(source);
    for (at, highlight) in &found {
        assert_eq!(name(highlight), "lv-count", "offset {at}: {highlight:?}");
    }
    let spans_at = |at: u32| -> Vec<u32> {
        found
            .iter()
            .filter(|(offset, _)| *offset == at)
            .map(|(_, highlight)| highlight.span.start)
            .collect()
    };
    assert_eq!(
        spans_at(declared + 1),
        [declared, used],
        "from the declaration"
    );
    assert_eq!(spans_at(used + 1), [declared, used], "from the use");
}

#[test]
fn the_class_name_of_a_dynamic_new_is_highlighted_where_it_is_written() {
    let source = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nDEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no = DYNAMIC-NEW c ().\n";
    let declared = source.find(" c ").unwrap() as u32 + 1;
    let used = source.rfind(" c ").unwrap() as u32 + 1;
    let found = highlights_everywhere(source);
    let spans_at = |at: u32| -> Vec<u32> {
        found
            .iter()
            .filter(|(offset, _)| *offset == at)
            .map(|(_, highlight)| highlight.span.start)
            .collect()
    };
    for (at, highlight) in &found {
        assert!(
            highlight.span.start < highlight.span.end,
            "{at}: {highlight:?}"
        );
    }
    assert_eq!(spans_at(declared), [declared, used], "from the declaration");
    assert_eq!(spans_at(used), [declared, used], "from the use");
}
