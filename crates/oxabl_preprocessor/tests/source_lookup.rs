//! `PreprocessedFile::source`: the text of the root and of each include that a
//! run read, and none for an id that the run never gave. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

#[test]
fn a_file_id_gives_the_text_of_its_file_or_nothing() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/a.i"), "A\n".to_string());
    fs.insert(PathBuf::from("/inc/b.i"), "B\n".to_string());
    let paths = vec![PathBuf::from("/inc")];
    let root = FileId::new(7);
    let result = Preprocessor::new(&fs, &paths)
        .process_named(root, "main.p", "{a.i}{b.i}")
        .unwrap();

    assert_eq!(result.source(root).map(|text| &**text), Some("{a.i}{b.i}"));
    let mut texts: Vec<&str> = (0..20)
        .filter_map(|raw| result.source(FileId::new(raw)))
        .map(|text| &**text)
        .collect();
    texts.sort_unstable();
    assert_eq!(texts, ["A\n", "B\n", "{a.i}{b.i}"]);
    // Ids below the root's and far above the last one name no file.
    assert!(result.source(FileId::new(6)).is_none());
    assert!(result.source(FileId::new(1000)).is_none());
}
