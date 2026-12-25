//! A model of the API of an ABL workspace: its units, include files, classes,
//! interfaces and enums, with a JSON form that has its own version
//! (`docs/design/api-model.md`).
//!
//! [`build`] reads the files of an [`Input`] and gives an [`ApiModel`]. The
//! same input gives the same model, whatever the order of the files and the
//! number of threads.

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

use oxabl_common::{catch_panic, test_tally};
use oxabl_index::BatchIndex;
use oxabl_schema::Schema;
use oxabl_workspace::{FileSystem, PreprocessorConfig};

mod comment;
mod condition;
mod declaration;
mod doc;
mod include;
mod links;
mod members;
mod model;
mod paths;
mod program;
mod reader;
mod routes;
mod tables;
mod types;
mod unit;
mod view;

pub use comment::Origin;
pub use links::{LinkScope, LinkTypes, LinkedType, link_target};
pub use model::{
    Access, Accessor, Annotation, ApiModel, Attribute, Dataset, Define, DefineScope, Deprecation,
    Doc, DocLink, DocParam, DocTag, DocThrows, EnumValue, Extent, External, FORMAT_VERSION, Field,
    Finding, FindingKind, Include, Index, IndexField, Member, MemberKind, Mode, NamedReference,
    Operation, Parameter, ParameterForm, ParentIdRelation, ParseState, PathParameter, Place,
    ProgramItem, Reason, Relation, RelationField, Route, RouteProblem, RouteProblemKind,
    RouteReason, RouteSource, Routine, RoutineKind, Serialization, Shared, SharedKind, SharedScope,
    SourceKind, SuperType, TempTable, TypeItem, TypeKind, TypeRef, Unit, UnitKind,
};
pub use oxabl_workspace::{HttpMethod, RouteConvention};
pub use reader::{DocFile, DocReader, EnumDeclaration, first_enum};
pub use routes::{RouteFile, RouteFileKind, RouteSearch, route_files};

use paths::Paths;
use unit::Read;

/// What to read, and how: the environment that a compile of the files has.
#[derive(Clone, Copy)]
pub struct Input<'a> {
    /// The paths of the model are relative to this directory.
    pub root: &'a Path,
    /// The files that the model holds. An include that is not in the list is
    /// read where a file names it, and is not an item.
    pub files: &'a [PathBuf],
    pub fs: &'a dyn FileSystem,
    /// PROPATH, in search order.
    pub include_paths: &'a [PathBuf],
    /// Paths searched first, against the directory of the file that compiles.
    pub root_relative_paths: &'a [PathBuf],
    /// The values of the predefined preprocessor names.
    pub predefined: &'a PreprocessorConfig,
    /// The database schema, where `LIKE` finds its tables. An empty one when
    /// the workspace names none.
    pub schema: &'a Schema,
    /// Search the workspace for class names without their case.
    pub case_insensitive_lookup: bool,
    /// Threads that read the files; 0 counts as 1.
    pub threads: usize,
    /// The files that list HTTP routes.
    pub route_files: &'a [RouteFile],
    /// The `[[routes.convention]]` tables.
    pub route_conventions: &'a [RouteConvention],
}

/// Read the files of `input` into a model.
///
/// A file that cannot be read, or that oxabl stops on, is a unit with its parse
/// state and no items.
///
/// # Panics
///
/// When a thread cannot be created.
pub fn build(input: &Input<'_>) -> ApiModel {
    let paths = Paths {
        root: input.root.to_path_buf(),
        include_paths: input.include_paths.to_vec(),
    };
    let index = BatchIndex::new(input.fs, input.include_paths)
        .with_preprocessor(input.predefined)
        .with_root_relative_paths(input.root_relative_paths)
        .with_case_insensitive_lookup(input.case_insensitive_lookup);
    let next = AtomicUsize::new(0);
    let work = || {
        let mut done = Vec::new();
        loop {
            let at = next.fetch_add(1, Ordering::Relaxed);
            let Some(path) = input.files.get(at) else {
                return done;
            };
            let read = test_tally::within(
                || path.display().to_string(),
                || catch_panic(|| unit::read(path, input, &paths, &index)),
            )
            .unwrap_or_else(|_| unit::empty(path, &paths, ParseState::Failed));
            done.push(read);
        }
    };
    let threads = input.threads.clamp(1, input.files.len().max(1));
    let reads: Vec<Read> = std::thread::scope(|scope| {
        let workers: Vec<_> = (0..threads)
            .map(
                |_| match oxabl_common::stack::builder().spawn_scoped(scope, work) {
                    Ok(worker) => worker,
                    Err(error) => panic!("failed to spawn a model thread: {error}"),
                },
            )
            .collect();
        workers
            .into_iter()
            .flat_map(|w| {
                w.join()
                    .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
            })
            .collect()
    });
    assert_eq!(reads.len(), input.files.len());
    let mut model = merge(reads);
    let workspace = routes::Workspace {
        paths: &paths,
        files: input.files,
        types: &model.types,
        programs: &model.programs,
    };
    (model.routes, model.route_problems) = routes::routes(
        input.route_files,
        input.route_conventions,
        &index,
        &workspace,
    );
    model
}

/// Count one entry that is read of a list, for the tests of the cost.
fn step() {
    test_tally::count(test_tally::MODEL_STEP);
}

/// The model of the files read, in the order of the format.
fn merge(reads: Vec<Read>) -> ApiModel {
    let mut units = Vec::with_capacity(reads.len());
    let mut includes = Vec::new();
    let mut types = Vec::new();
    let mut programs = Vec::new();
    let mut included_by: BTreeMap<String, BTreeSet<String>> = BTreeMap::new();
    for read in reads {
        units.push(read.unit);
        includes.extend(read.include);
        types.extend(read.types);
        programs.extend(read.program);
        for (by, file) in read.includes {
            included_by.entry(file).or_default().insert(by);
        }
    }
    units.sort_by(|a, b| a.path.cmp(&b.path));
    includes.sort_by(|a, b| a.path.cmp(&b.path));
    for include in &mut includes {
        if let Some(by) = included_by.get(&include.path) {
            include.included_by = by.iter().cloned().collect();
        }
    }
    types.sort_by_cached_key(|t| (t.name.to_lowercase(), t.unit.clone(), t.place.line));
    name_resolved(&mut types);
    programs.sort_by(|a, b| a.unit.cmp(&b.unit));
    links::link(&mut types, &mut programs, &mut includes);
    ApiModel {
        format_version: FORMAT_VERSION,
        units,
        includes,
        types,
        programs,
        routes: Vec::new(),
        route_problems: Vec::new(),
    }
}

/// Replace each folded name in `resolved` with the declared name of the type,
/// and drop one that names no type of the model.
fn name_resolved(types: &mut [TypeItem]) {
    let mut declared = BTreeMap::new();
    for item in types.iter() {
        declared
            .entry(item.name.to_ascii_lowercase())
            .or_insert_with(|| item.name.clone());
    }
    for item in types {
        for supertype in item.inherits.iter_mut().chain(&mut item.implements) {
            supertype.resolved = supertype
                .resolved
                .take()
                .and_then(|folded| declared.get(&folded.to_ascii_lowercase()).cloned());
        }
    }
}

impl ApiModel {
    /// Write the JSON form as it is made: give a writer that buffers.
    ///
    /// # Errors
    ///
    /// The error of the writer.
    pub fn write_json(&self, mut out: impl std::io::Write) -> std::io::Result<()> {
        serde_json::to_writer(&mut out, self)?;
        out.write_all(b"\n")
    }

    /// The JSON form: one line, with a line feed at its end.
    ///
    /// # Errors
    ///
    /// The error of the serializer.
    pub fn to_json(&self) -> Result<String, serde_json::Error> {
        let mut json = serde_json::to_string(self)?;
        json.push('\n');
        Ok(json)
    }

    /// The JSON Schema of the JSON form, as the committed file holds it.
    ///
    /// # Errors
    ///
    /// The error of the serializer.
    pub fn json_schema() -> Result<String, serde_json::Error> {
        let schema = schemars::schema_for!(ApiModel);
        let mut json = serde_json::to_string_pretty(&schema)?;
        json.push('\n');
        Ok(json)
    }
}
