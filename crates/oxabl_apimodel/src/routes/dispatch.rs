//! Which method of a class serves each HTTP method. `OpenEdge.Web.WebHandler:HandleRequest`
//! calls `Handle<Verb>` for the verb of the request, and each of those calls
//! `HandleNotAllowedMethod` until a class overrides it.

use std::collections::{BTreeMap, BTreeSet};

use oxabl_index::BatchIndex;
use oxabl_semantic::builtin::{BuiltinMemberKind, BuiltinTypeId, Catalog};
use oxabl_semantic::{
    ClassDescriptor, ClassResolution, ImportContext, IndexAnswer, SymbolKind, WorkspaceIndex,
};
use oxabl_workspace::HttpMethod;

use crate::model::{MemberKind, RouteReason, TypeItem};
use crate::paths::Paths;

/// The most classes of a superclass chain that are read.
const CHAIN_MAX: usize = 64;
const WEB_HANDLER: &str = "openedge.web.webhandler";
/// Its `HandleRequest` calls that of `WebHandler`, so it is no dispatch of its own.
const DEFAULT_WEB_HANDLER: &str = "openedge.web.defaultwebhandler";
const HANDLE_REQUEST: &str = "handlerequest";

/// What the chain of a class says.
#[derive(Debug, Default)]
pub(super) struct Dispatch {
    /// The declared name of the class, when it is found.
    pub class: Option<String>,
    /// The chain reaches `OpenEdge.Web.WebHandler`.
    pub is_web_handler: bool,
    /// The class and member that override each verb, the nearest of the chain.
    pub verbs: BTreeMap<HttpMethod, (String, String)>,
    pub reasons: BTreeSet<RouteReason>,
}

/// The model and the index that a chain is read from.
pub(super) struct Lookup<'a, 'i> {
    index: &'a BatchIndex<'i>,
    paths: &'a Paths,
    /// The types of the model by folded name.
    types: BTreeMap<String, Vec<&'a TypeItem>>,
}

impl<'a, 'i> Lookup<'a, 'i> {
    pub fn new(index: &'a BatchIndex<'i>, paths: &'a Paths, items: &'a [TypeItem]) -> Self {
        let mut types: BTreeMap<String, Vec<&TypeItem>> = BTreeMap::new();
        for item in items {
            types
                .entry(item.name.to_lowercase())
                .or_default()
                .push(item);
        }
        Self {
            index,
            paths,
            types,
        }
    }

    pub fn dispatch(&self, written: &str) -> Dispatch {
        let mut dispatch = Dispatch::default();
        let mut link = ImportContext::new().resolve_class(written, self.index);
        let mut seen = BTreeSet::new();
        for depth in 0..CHAIN_MAX {
            let missing = if depth == 0 {
                RouteReason::ClassNotFound
            } else {
                RouteReason::SuperclassNotFound
            };
            match link {
                ClassResolution::Class(class) => {
                    let name = class.name.as_str().to_lowercase();
                    if name == WEB_HANDLER {
                        dispatch.class.get_or_insert_with(|| written.to_string());
                        dispatch.is_web_handler = true;
                        return dispatch;
                    }
                    if !seen.insert(name) {
                        dispatch.reasons.insert(RouteReason::ClassIncomplete);
                        return dispatch;
                    }
                    let declared = self.workspace_class(&class, &mut dispatch);
                    dispatch.class.get_or_insert(declared);
                    let Some(parent) = &class.inherits else {
                        return not_a_handler(dispatch);
                    };
                    link = class.imports.resolve_class(parent.as_written(), self.index);
                }
                ClassResolution::Builtin(id) => return builtin_chain(id, dispatch),
                ClassResolution::NotFound => {
                    dispatch.reasons.insert(missing);
                    return dispatch;
                }
                ClassResolution::Assembly
                | ClassResolution::Unusable
                | ClassResolution::Unknowable => {
                    dispatch.reasons.insert(RouteReason::ClassUnreadable);
                    return dispatch;
                }
            }
        }
        dispatch.reasons.insert(RouteReason::ClassIncomplete);
        dispatch
    }

    /// Add the overrides of `class` and give its declared name.
    fn workspace_class(&self, class: &ClassDescriptor, dispatch: &mut Dispatch) -> String {
        let folded = class.name.as_str().to_lowercase();
        let unit = self
            .index
            .indexed_path(class.file)
            .map(|path| self.paths.relative(&path));
        let item = self.types.get(&folded).and_then(|items| {
            items
                .iter()
                .find(|item| Some(&item.unit) == unit.as_ref())
                .or_else(|| items.first())
        });
        let name = item.map_or_else(
            || class.name.as_written().to_string(),
            |item| item.name.clone(),
        );
        if !class.members_complete {
            dispatch.reasons.insert(RouteReason::ClassIncomplete);
        }
        let IndexAnswer::Found(members) = self.index.class_members(&class.name) else {
            dispatch.reasons.insert(RouteReason::ClassIncomplete);
            return name;
        };
        let overrides = |method: &str| {
            members
                .named(method)
                .any(|m| m.kind == SymbolKind::Function && !m.is_abstract && !m.is_static)
        };
        for verb in HttpMethod::ALL {
            if dispatch.verbs.contains_key(&verb) || !overrides(&verb.handler().to_lowercase()) {
                continue;
            }
            let declared = item.and_then(|item| {
                item.members.iter().find(|m| {
                    m.kind == MemberKind::Method && m.name.eq_ignore_ascii_case(verb.handler())
                })
            });
            let member = declared.map_or_else(|| verb.handler().to_string(), |m| m.name.clone());
            dispatch.verbs.insert(verb, (name.clone(), member));
        }
        if folded != DEFAULT_WEB_HANDLER && overrides(HANDLE_REQUEST) {
            dispatch.reasons.insert(RouteReason::OwnDispatch);
        }
        name
    }
}

/// The rest of a chain, from a class that OpenEdge ships.
fn builtin_chain(first: BuiltinTypeId, mut dispatch: Dispatch) -> Dispatch {
    let catalog = Catalog::shipped();
    let mut next = Some(first);
    for _ in 0..CHAIN_MAX {
        let Some(id) = next else {
            return not_a_handler(dispatch);
        };
        let class = catalog.ty(id);
        let name = class.name();
        dispatch.class.get_or_insert_with(|| name.to_string());
        if name.eq_ignore_ascii_case(WEB_HANDLER) {
            dispatch.is_web_handler = true;
            return dispatch;
        }
        for member in class.own_members() {
            let member = catalog.member(member);
            if member.kind() != BuiltinMemberKind::Method {
                continue;
            }
            for verb in HttpMethod::ALL {
                if member.name().eq_ignore_ascii_case(verb.handler()) {
                    dispatch
                        .verbs
                        .entry(verb)
                        .or_insert_with(|| (name.to_string(), member.name().to_string()));
                }
            }
            if member.name().eq_ignore_ascii_case(HANDLE_REQUEST)
                && !name.eq_ignore_ascii_case(DEFAULT_WEB_HANDLER)
            {
                dispatch.reasons.insert(RouteReason::OwnDispatch);
            }
        }
        next = class.parent();
    }
    dispatch.reasons.insert(RouteReason::ClassIncomplete);
    dispatch
}

/// The end of a chain that never met `WebHandler`.
fn not_a_handler(mut dispatch: Dispatch) -> Dispatch {
    if !dispatch.reasons.contains(&RouteReason::OwnDispatch) {
        dispatch.reasons.insert(RouteReason::NotAWebHandler);
    }
    dispatch
}
