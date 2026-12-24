//! The HTTP routes of the model (`docs/design/api-model.md`, "Routes").

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Component, Path, PathBuf};

use oxabl_index::BatchIndex;
use oxabl_workspace::{HttpMethod, RouteConvention, read_bytes};

use crate::model::{
    Operation, Place, Route, RouteProblem, RouteProblemKind, RouteReason, RouteSource, SourceKind,
};

mod convention;
mod discover;
mod dispatch;
mod handlers;
mod properties;
mod uri;

pub(crate) use convention::Workspace;
pub use discover::{RouteSearch, route_files};
use dispatch::{Dispatch, Lookup};

/// The largest route file that is read.
const FILE_BYTES_MAX: u64 = 1 << 20;
/// The most entries that are read of one file, or of one section of it.
const ENTRIES_MAX: usize = 4096;
/// The longest class name, in bytes.
const CLASS_BYTES_MAX: usize = 512;

/// The chain of each class that was read, by the name it was read with.
type Dispatches = BTreeMap<String, Dispatch>;

/// The kind of a file that lists routes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum RouteFileKind {
    /// A `<service>.handlers` file.
    Handlers,
    /// An `openedge.properties` file.
    Properties,
}

/// One file that lists routes, with its text or why there is none.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RouteFile {
    pub path: PathBuf,
    pub kind: RouteFileKind,
    pub text: Result<String, RouteProblemKind>,
}

impl RouteFile {
    /// Read a regular file, not a link, of at most 1 MiB.
    #[must_use]
    pub fn read(path: PathBuf, kind: RouteFileKind) -> Self {
        let text = match read_bytes(&path, FILE_BYTES_MAX) {
            Ok(bytes) => String::from_utf8(bytes).map_err(|_| RouteProblemKind::NotUtf8),
            Err(_) => Err(RouteProblemKind::Unreadable),
        };
        Self { path, kind, text }
    }
}

/// A route as a file states it, before the class is read.
#[derive(Debug, Default)]
struct Declared {
    uri: Option<String>,
    is_default: bool,
    class: String,
    methods: Option<Vec<HttpMethod>>,
    web_app: Option<String>,
    service: Option<String>,
    order: Option<u32>,
    is_disabled: bool,
    /// The line and column of the entry.
    at: (u32, u32),
    reasons: BTreeSet<RouteReason>,
}

/// What one file gives.
#[derive(Debug, Default)]
struct Found {
    declared: Vec<Declared>,
    problems: Vec<(RouteProblemKind, (u32, u32))>,
}

impl Found {
    fn problem(&mut self, kind: RouteProblemKind, at: (u32, u32)) {
        self.problems.push((kind, at));
    }
}

fn is_class_text(text: &str) -> bool {
    !text.is_empty()
        && text.len() <= CLASS_BYTES_MAX
        && text
            .chars()
            .all(|c| c.is_alphanumeric() || "._-#%$".contains(c))
        && !text.starts_with('$')
}

/// A `${name}` reference to another property.
fn is_class_reference(text: &str) -> bool {
    text.strip_prefix("${")
        .and_then(|rest| rest.strip_suffix('}'))
        .is_some_and(is_class_text)
}

/// The web application and service of a file deployed at
/// `webapps/<app>/WEB-INF/adapters/web/<service>/<name>.handlers`.
fn deployment(path: &Path) -> Option<(String, String)> {
    let parts: Vec<&str> = path
        .components()
        .filter_map(|c| match c {
            Component::Normal(part) => part.to_str(),
            _ => None,
        })
        .collect();
    let [.., webapps, app, inf, adapters, web, service, _file] = parts.as_slice() else {
        return None;
    };
    let is_deployed =
        *webapps == "webapps" && *inf == "WEB-INF" && *adapters == "adapters" && *web == "web";
    is_deployed.then(|| (app.to_string(), service.to_string()))
}

fn read_file(file: &RouteFile) -> Found {
    let mut found = Found::default();
    let text = match &file.text {
        Ok(text) => text.strip_prefix('\u{feff}').unwrap_or(text),
        Err(kind) => {
            found.problem(*kind, (1, 1));
            return found;
        }
    };
    match file.kind {
        RouteFileKind::Properties => properties::read(text, &mut found),
        RouteFileKind::Handlers => {
            let deployed = deployment(&file.path);
            let stem = file.path.file_stem().and_then(|stem| stem.to_str());
            let service = deployed
                .as_ref()
                .map(|(_, service)| service.as_str())
                .or(stem)
                .filter(|service| *service != "ROOT");
            handlers::read(text, service, &mut found);
            if let Some((app, _)) = &deployed {
                for declared in &mut found.declared {
                    declared.web_app = Some(app.clone());
                }
            }
        }
    }
    found
}

/// The routes of `files` and of `conventions`, and what was not read of the files, both sorted.
pub(crate) fn routes(
    files: &[RouteFile],
    conventions: &[RouteConvention],
    index: &BatchIndex<'_>,
    workspace: &Workspace<'_>,
) -> (Vec<Route>, Vec<RouteProblem>) {
    let mut ordered: Vec<&RouteFile> = files.iter().collect();
    ordered.sort_by(|a, b| (&a.path, a.kind).cmp(&(&b.path, b.kind)));
    ordered.dedup_by(|a, b| a.path == b.path && a.kind == b.kind);
    let paths = workspace.paths;
    let lookup = Lookup::new(index, paths, workspace.types);
    let mut dispatches = Dispatches::new();
    let mut routes = Vec::new();
    let mut problems = Vec::new();
    for file in ordered {
        let shown = paths.relative(&file.path);
        let found = read_file(file);
        let place = |(line, column): (u32, u32)| Place {
            file: shown.clone(),
            line,
            column,
        };
        problems.extend(found.problems.into_iter().map(|(kind, at)| RouteProblem {
            kind,
            place: place(at),
        }));
        for declared in found.declared {
            let source = RouteSource {
                kind: match file.kind {
                    RouteFileKind::Handlers => SourceKind::Handlers,
                    RouteFileKind::Properties => SourceKind::OpenedgeProperties,
                },
                place: place(declared.at),
            };
            let dispatch = (!declared.reasons.contains(&RouteReason::ClassReference)).then(|| {
                dispatches
                    .entry(declared.class.clone())
                    .or_insert_with(|| lookup.dispatch(&declared.class))
            });
            routes.push(route(declared, dispatch.as_deref(), source));
        }
    }
    convention::routes(
        conventions,
        workspace,
        &lookup,
        &mut dispatches,
        &mut routes,
    );
    routes.sort_by(|a, b| order_key(a).cmp(&order_key(b)));
    routes.dedup();
    problems.sort_by(|a, b| {
        (&a.place.file, a.place.line, a.place.column, a.kind).cmp(&(
            &b.place.file,
            b.place.line,
            b.place.column,
            b.kind,
        ))
    });
    (routes, problems)
}

type OrderKey<'a> = (
    &'a Option<String>,
    &'a Option<String>,
    &'a Option<String>,
    &'a Option<String>,
    SourceKind,
    &'a str,
    u32,
    u32,
);

fn order_key(route: &Route) -> OrderKey<'_> {
    let place = &route.source.place;
    (
        &route.path,
        &route.uri,
        &route.class,
        &route.program,
        route.source.kind,
        &place.file,
        place.line,
        place.column,
    )
}

fn route(mut declared: Declared, dispatch: Option<&Dispatch>, source: RouteSource) -> Route {
    let mut operations = Vec::new();
    if let Some(dispatch) = dispatch {
        declared.reasons.extend(&dispatch.reasons);
        if let Some(found) = &dispatch.class {
            declared.class.clone_from(found);
        }
        operations = self::operations(declared.methods.as_deref(), dispatch);
    }
    route_of(declared, operations, source)
}

/// The route of what `declared` says, with the path of its URI.
fn route_of(declared: Declared, operations: Vec<Operation>, source: RouteSource) -> Route {
    let mut reasons = declared.reasons;
    let template = declared.uri.as_deref().and_then(uri::template);
    if declared.uri.is_some() && template.is_none() {
        reasons.insert(RouteReason::UriPattern);
    }
    let path = template.as_ref().map(|template| {
        let service = declared.service.as_ref().map(|s| format!("/{s}"));
        format!("/web{}{}", service.unwrap_or_default(), template.path)
    });
    Route {
        path,
        uri: declared.uri,
        is_default: declared.is_default,
        parameters: template.map(|t| t.parameters).unwrap_or_default(),
        class: Some(declared.class),
        program: None,
        operations,
        web_app: declared.web_app,
        service: declared.service,
        order: declared.order,
        is_disabled: declared.is_disabled,
        source,
        complete: reasons.is_empty(),
        incomplete: reasons.into_iter().collect(),
    }
}

/// Whether a part of the chain is not known, so the class can be a WebHandler.
fn is_broken(dispatch: &Dispatch) -> bool {
    dispatch.reasons.iter().any(|reason| {
        matches!(
            reason,
            RouteReason::ClassNotFound
                | RouteReason::ClassUnreadable
                | RouteReason::SuperclassNotFound
                | RouteReason::ClassIncomplete
        )
    })
}

/// The operations of the methods that the source lists, or else of those that the class
/// overrides.
fn operations(listed: Option<&[HttpMethod]>, dispatch: &Dispatch) -> Vec<Operation> {
    let overridden: Vec<HttpMethod> = dispatch.verbs.keys().copied().collect();
    listed
        .unwrap_or(&overridden)
        .iter()
        .map(|&method| {
            let found = dispatch.verbs.get(&method);
            Operation {
                method,
                class: found.map(|(class, _)| class.clone()),
                member: found.map(|(_, member)| member.clone()),
            }
        })
        .collect()
}
