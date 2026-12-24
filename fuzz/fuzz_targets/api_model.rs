#![no_main]

use std::path::{Path, PathBuf};
use std::sync::LazyLock;

use libfuzzer_sys::fuzz_target;
use oxabl_apimodel::{
    ApiModel, Input, ParseState, Place, RouteConvention, RouteFile, RouteFileKind, build,
};
use oxabl_schema::Schema;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig, WorkspaceConfig};

const ROOT: &str = "/w";

static CONVENTIONS: LazyLock<Vec<RouteConvention>> = LazyLock::new(|| {
    let toml = "[workspace]\nname = \"w\"\n\
                [[routes.convention]]\nclass = \"{name}\"\nuri = \"/c/{name}\"\n\
                [[routes.convention]]\nprogram = \"{path}.p\"\nuri = \"/p/{path}\"\n\
                methods = [\"GET\"]\n";
    let config = WorkspaceConfig::from_toml(toml).expect("the conventions parse");
    config.routes.convention
});

// The input is `source \0 include \0 handlers \0 properties`. The source is read
// as a class file, as a procedure and as an include, so each kind of unit sees the
// same text. The last two parts are the files that list routes.
fuzz_target!(|data: &[u8]| {
    oxabl_fuzz::on_analysis_stack(data, check);
});

fn check(data: &[u8]) {
    let text = String::from_utf8_lossy(data);
    let mut parts = text.splitn(4, '\0');
    let mut part = || parts.next().unwrap_or("");
    let (source, include) = (part(), part());
    let files = [
        ("a.cls", source),
        ("a.p", source),
        ("a.i", source),
        ("inc.i", include),
    ];
    let routes = [
        ("a.handlers", RouteFileKind::Handlers, part()),
        ("openedge.properties", RouteFileKind::Properties, part()),
    ];
    let first = model(&files, &routes);
    for unit in &first.units {
        assert!(
            unit.parse != ParseState::Failed,
            "the model of {} stopped with a panic",
            unit.path
        );
    }
    check_places(&first, &files, &routes);
    let json = first.to_json().expect("the model has a JSON form");
    let second = model(&files, &routes);
    let second = second.to_json().expect("the model has a JSON form");
    assert_eq!(json, second, "the model is not deterministic");
}

type Routes<'a> = [(&'a str, RouteFileKind, &'a str)];

fn model(files: &[(&str, &str)], routes: &Routes<'_>) -> ApiModel {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(Path::new(ROOT).join(path), *text);
    }
    let paths: Vec<PathBuf> = files.iter().map(|(p, _)| Path::new(ROOT).join(p)).collect();
    let route_files: Vec<RouteFile> = routes
        .iter()
        .map(|&(path, kind, text)| RouteFile {
            path: Path::new(ROOT).join(path),
            kind,
            text: Ok(text.to_string()),
        })
        .collect();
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
        route_files: &route_files,
        route_conventions: &CONVENTIONS,
    })
}

// Every place is a line and a column of the file that it names.
fn check_places(model: &ApiModel, files: &[(&str, &str)], routes: &Routes<'_>) {
    let place = |at: &Place| {
        let listed = routes.iter().map(|&(path, _, text)| (path, text));
        let mut texts = files.iter().copied().chain(listed);
        let text = texts.find(|(path, _)| *path == at.file);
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
    model.routes.iter().for_each(|r| place(&r.source.place));
    model.route_problems.iter().for_each(|p| place(&p.place));
    for item in &model.programs {
        for routine in &item.routines {
            place(&routine.place);
        }
        item.shared.iter().for_each(|s| place(&s.place));
        item.data.iter().for_each(|d| place(&d.place));
    }
}
