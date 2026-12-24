//! The routes that `[[routes.convention]]` declares: one for each class or program of the
//! workspace that its pattern matches.

use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;

use oxabl_workspace::{ConventionKind, RouteConvention};

use super::{Declared, Dispatches, Lookup, is_broken, operations, route_of};
use crate::model::{
    Operation, Place, ProgramItem, Route, RouteReason, RouteSource, SourceKind, TypeItem, TypeKind,
};
use crate::paths::Paths;

/// What a convention can match.
pub(crate) struct Workspace<'a> {
    pub paths: &'a Paths,
    /// The files that the model is built from.
    pub files: &'a [PathBuf],
    pub types: &'a [TypeItem],
    pub programs: &'a [ProgramItem],
}

pub(super) fn routes(
    conventions: &[RouteConvention],
    workspace: &Workspace<'_>,
    lookup: &Lookup<'_, '_>,
    dispatches: &mut Dispatches,
    routes: &mut Vec<Route>,
) {
    if conventions.is_empty() {
        return;
    }
    let classes = classes(workspace.types);
    let programs = programs(workspace);
    for convention in conventions {
        match convention.kind() {
            ConventionKind::Class => {
                for item in &classes {
                    if let Some(captured) = convention.capture(&item.name) {
                        let uri = convention.uri(captured);
                        routes.push(class_route(convention, item, uri, lookup, dispatches));
                    }
                }
            }
            ConventionKind::Program => {
                for (name, unit) in &programs {
                    if let Some(captured) = convention.capture(name) {
                        let uri = convention.uri(captured);
                        routes.push(program_route(convention, unit, uri));
                    }
                }
            }
        }
    }
}

/// The classes that can be created, one for each name.
fn classes(types: &[TypeItem]) -> Vec<&TypeItem> {
    let mut seen = BTreeSet::new();
    types
        .iter()
        .filter(|item| item.kind == TypeKind::Class && !item.is_abstract)
        .filter(|item| seen.insert(item.name.to_lowercase()))
        .collect()
}

/// Each program by its name on the PROPATH, with the unit that `RUN` of that name finds: that
/// of the first PROPATH entry that has it.
fn programs(workspace: &Workspace<'_>) -> BTreeMap<String, String> {
    let units: BTreeSet<&str> = workspace.programs.iter().map(|p| p.unit.as_str()).collect();
    let mut named: BTreeMap<String, (usize, String)> = BTreeMap::new();
    for file in workspace.files {
        let unit = workspace.paths.relative(file);
        if !units.contains(unit.as_str()) {
            continue;
        }
        let (entry, name) = workspace.paths.on_propath(file);
        let found = named.entry(name).or_insert((entry, unit.clone()));
        if (entry, &unit) < (found.0, &found.1) {
            *found = (entry, unit);
        }
    }
    named
        .into_iter()
        .map(|(name, (_, unit))| (name, unit))
        .collect()
}

fn class_route(
    convention: &RouteConvention,
    item: &TypeItem,
    uri: String,
    lookup: &Lookup<'_, '_>,
    dispatches: &mut Dispatches,
) -> Route {
    let listed = convention.methods();
    let dispatch = dispatches
        .entry(item.name.clone())
        .or_insert_with(|| lookup.dispatch(&item.name));
    let mut declared = Declared {
        uri: Some(uri),
        class: item.name.clone(),
        ..Declared::default()
    };
    // A convention often names a class that is no WebHandler: the code that creates it calls it.
    let is_plain = !dispatch.is_web_handler && !is_broken(dispatch);
    if !is_plain {
        declared.reasons.extend(&dispatch.reasons);
    }
    let operations = if is_plain {
        unserved(listed)
    } else {
        operations((!listed.is_empty()).then_some(listed), dispatch)
    };
    if operations.is_empty() {
        declared.reasons.insert(RouteReason::MethodsUnknown);
    }
    let source = source(item.place.clone());
    route_of(declared, operations, source)
}

fn program_route(convention: &RouteConvention, unit: &str, uri: String) -> Route {
    let operations = unserved(convention.methods());
    let mut declared = Declared {
        uri: Some(uri),
        ..Declared::default()
    };
    if operations.is_empty() {
        declared.reasons.insert(RouteReason::MethodsUnknown);
    }
    let source = source(Place {
        file: unit.to_string(),
        line: 1,
        column: 1,
    });
    let mut route = route_of(declared, operations, source);
    route.class = None;
    route.program = Some(unit.to_string());
    route
}

/// The methods that no member serves.
fn unserved(listed: &[oxabl_workspace::HttpMethod]) -> Vec<Operation> {
    listed
        .iter()
        .map(|&method| Operation {
            method,
            class: None,
            member: None,
        })
        .collect()
}

fn source(place: Place) -> RouteSource {
    RouteSource {
        kind: SourceKind::Convention,
        place,
    }
}
