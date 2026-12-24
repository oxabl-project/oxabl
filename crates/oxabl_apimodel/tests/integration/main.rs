//! The model of synthetic workspaces held in memory.

use std::path::{Path, PathBuf};

use oxabl_apimodel::{ApiModel, Input, Member, ProgramItem, Routine, TypeItem, build};
use oxabl_schema::{Schema, SchemaLoader};
use oxabl_workspace::{FileSystem, InMemoryFileSystem, PreprocessorConfig};

mod comment_places;
mod comment_text;
mod completeness;
mod conditions;
mod declared_types;
mod determinism;
mod directives;
mod doc_comments;
mod include;
mod interfaces_and_enums;
mod link_targets;
mod procedures;
mod program_parts;
mod references;
mod robustness;
mod route_files;
mod routes;
mod scaling;
mod schema;
mod surface;
mod tables;
mod units;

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
    read_with(fs, files, &Schema::empty(), threads)
}

/// [`model`] of a workspace whose database schema is `df`.
fn model_with_schema(files: &[(&str, &str)], df: &str) -> ApiModel {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(root_path(path), *text);
    }
    fs.insert(root_path("db.df"), df);
    let (schema, problems) = SchemaLoader::load_files(&[root_path("db.df")], &fs);
    assert!(problems.is_empty(), "{problems:?}");
    let paths: Vec<PathBuf> = files.iter().map(|(path, _)| root_path(path)).collect();
    read_with(&fs, &paths, &schema, 2)
}

fn read_with(fs: &dyn FileSystem, files: &[PathBuf], schema: &Schema, threads: usize) -> ApiModel {
    read_in(fs, files, schema, &PreprocessorConfig::default(), threads)
}

/// [`model`] of a workspace whose configuration states `OPSYS`.
fn model_with_opsys(files: &[(&str, &str)]) -> ApiModel {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(root_path(path), *text);
    }
    let paths: Vec<PathBuf> = files.iter().map(|(path, _)| root_path(path)).collect();
    let mut predefined = PreprocessorConfig::default();
    predefined.stated.opsys = true;
    read_in(&fs, &paths, &Schema::empty(), &predefined, 2)
}

fn read_in(
    fs: &dyn FileSystem,
    files: &[PathBuf],
    schema: &Schema,
    predefined: &PreprocessorConfig,
    threads: usize,
) -> ApiModel {
    let include_paths = [root_path("src")];
    build(&Input {
        root: Path::new(ROOT),
        files,
        fs,
        include_paths: &include_paths,
        root_relative_paths: &[],
        predefined,
        schema,
        case_insensitive_lookup: false,
        threads,
        route_files: &[],
        route_conventions: &[],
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
