#![no_main]

use std::path::PathBuf;

use libfuzzer_sys::fuzz_target;
use oxabl_common::FileId;
use oxabl_schema::test_support::model_text;
use oxabl_schema::{DfFormat, SchemaLoader, format_df, parse_df_tree};
use oxabl_workspace::InMemoryFileSystem;

// The formatter never panics on a `.df` text. When it formats, the loader reads
// the output as the same schema with the same diagnostics, and formatting the
// output changes nothing.
fuzz_target!(|data: &[u8]| {
    oxabl_fuzz::on_analysis_stack(data, check);
});

/// What the loader makes of a text: every value of its model (`model_text`,
/// which the printer and the guard of `format_df` do not share), and its
/// diagnostics without their places.
fn meaning(text: &str) -> String {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/fuzz.df");
    fs.insert(path.clone(), text.to_string());
    let (schema, diagnostics) = SchemaLoader::load_files(&[path], &fs);
    let diagnostics: Vec<String> = diagnostics
        .iter()
        .map(|d| format!("{} {}", d.code.0, d.message))
        .collect();
    format!("{}\n{diagnostics:?}", model_text(&schema))
}

fn check(data: &[u8]) {
    let text = String::from_utf8_lossy(data);
    let tree = parse_df_tree(&text, FileId::new(1));
    assert_eq!(tree.print(), *text, "the tree does not print the text back");
    match format_df(&text) {
        DfFormat::Formatted(out) => {
            assert_eq!(
                meaning(&out),
                meaning(&text),
                "the format changed the schema"
            );
            assert_eq!(
                format_df(&out),
                DfFormat::Unchanged,
                "formatting is not stable"
            );
        }
        DfFormat::Unchanged | DfFormat::Refused(_) => {}
    }
}
