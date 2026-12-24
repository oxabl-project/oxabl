#![no_main]

use std::path::{Path, PathBuf};

use libfuzzer_sys::fuzz_target;
use oxabl_apimodel::{ApiModel, Input, ParseState, Place, build};
use oxabl_schema::Schema;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig};

const ROOT: &str = "/w";

// The input is `source \0 include`. The source is read as a class file, as a
// procedure and as an include, so each kind of unit sees the same text.
fuzz_target!(|data: &[u8]| {
    oxabl_fuzz::on_analysis_stack(data, check);
});

fn check(data: &[u8]) {
    let text = String::from_utf8_lossy(data);
    let (source, include) = text.split_once('\0').unwrap_or((&text, ""));
    let files = [
        ("a.cls", source),
        ("a.p", source),
        ("a.i", source),
        ("inc.i", include),
    ];
    let first = model(&files);
    for unit in &first.units {
        assert!(
            unit.parse != ParseState::Failed,
            "the model of {} stopped with a panic",
            unit.path
        );
    }
    check_places(&first, &files);
    let json = first.to_json().expect("the model has a JSON form");
    let second = model(&files).to_json().expect("the model has a JSON form");
    assert_eq!(json, second, "the model is not deterministic");
}

fn model(files: &[(&str, &str)]) -> ApiModel {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(Path::new(ROOT).join(path), *text);
    }
    let paths: Vec<PathBuf> = files.iter().map(|(p, _)| Path::new(ROOT).join(p)).collect();
    build(&Input {
        root: Path::new(ROOT),
        files: &paths,
        fs: &fs,
        include_paths: &[PathBuf::from(ROOT)],
        root_relative_paths: &[],
        predefined: &PreprocessorConfig::default(),
        schema: &Schema::empty(),
        case_insensitive_lookup: false,
        threads: 1,
        route_files: &[],
        route_conventions: &[],
    })
}

// Every place is a line and a column of the file that it names.
fn check_places(model: &ApiModel, files: &[(&str, &str)]) {
    let place = |at: &Place| {
        let text = files.iter().find(|(path, _)| *path == at.file);
        let (_, text) = text.unwrap_or_else(|| panic!("a place in an unknown file: {at:?}"));
        let line = text.split('\n').nth(at.line as usize - 1);
        let line = line.unwrap_or_else(|| panic!("a place past the end: {at:?}"));
        assert!(
            at.column >= 1 && at.column as usize <= line.chars().count() + 1,
            "a column past the end of its line: {at:?}"
        );
    };
    for item in &model.types {
        place(&item.place);
        for member in &item.members {
            place(&member.place);
        }
        item.values.iter().for_each(|v| place(&v.place));
    }
    for item in &model.programs {
        for routine in &item.routines {
            place(&routine.place);
        }
        item.shared.iter().for_each(|s| place(&s.place));
        item.data.iter().for_each(|d| place(&d.place));
    }
}
