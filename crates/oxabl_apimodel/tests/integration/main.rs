//! The model of synthetic workspaces held in memory.

use std::path::{Path, PathBuf};

use oxabl_apimodel::{ApiModel, Input, Member, ProgramItem, Routine, TypeItem, build};
use oxabl_workspace::{FileSystem, InMemoryFileSystem, PreprocessorConfig};

mod completeness;
mod determinism;
mod include;
mod procedures;
mod schema;
mod surface;

const ROOT: &str = if cfg!(windows) { "C:\\w" } else { "/w" };

fn root_path(relative: &str) -> PathBuf {
    relative
        .split('/')
        .fold(PathBuf::from(ROOT), |path, part| path.join(part))
}

/// The model of `files`, each (path below the root, text), with `src` as
/// PROPATH, read in the order given on `threads` threads.
fn model_of(files: &[(&str, &str)], threads: usize) -> ApiModel {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(root_path(path), *text);
    }
    let paths: Vec<PathBuf> = files.iter().map(|(path, _)| root_path(path)).collect();
    model_from(&fs, &paths, threads)
}

fn model_from(fs: &dyn FileSystem, files: &[PathBuf], threads: usize) -> ApiModel {
    let include_paths = [root_path("src")];
    build(&Input {
        root: Path::new(ROOT),
        files,
        fs,
        include_paths: &include_paths,
        root_relative_paths: &[],
        predefined: &PreprocessorConfig::default(),
        case_insensitive_lookup: false,
        threads,
    })
}

fn model(files: &[(&str, &str)]) -> ApiModel {
    model_of(files, 2)
}

fn type_named<'a>(model: &'a ApiModel, name: &str) -> &'a TypeItem {
    model
        .types
        .iter()
        .find(|t| t.name == name)
        .unwrap_or_else(|| panic!("no type {name} in {:?}", model.types))
}

fn member<'a>(item: &'a TypeItem, name: &str) -> &'a Member {
    item.members
        .iter()
        .find(|m| m.name == name)
        .unwrap_or_else(|| panic!("no member {name} in {}", item.name))
}

/// (file, line, column) of a place.
fn at(place: &oxabl_apimodel::Place) -> (&str, u32, u32) {
    (place.file.as_str(), place.line, place.column)
}

fn program<'a>(model: &'a ApiModel, unit: &str) -> &'a ProgramItem {
    model
        .programs
        .iter()
        .find(|p| p.unit == unit)
        .unwrap_or_else(|| panic!("no program {unit} in {:?}", model.programs))
}

fn routine<'a>(item: &'a ProgramItem, name: &str) -> &'a Routine {
    item.routines
        .iter()
        .find(|r| r.name == name)
        .unwrap_or_else(|| panic!("no routine {name} in {}", item.unit))
}
