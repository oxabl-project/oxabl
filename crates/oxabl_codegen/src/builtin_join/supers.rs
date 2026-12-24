//! The supertypes of a type: from reflection for a type that loads, and from the page for a
//! type that does not.

use oxabl_semantic::ClassKind;

use super::input::CrawlType;
use super::report::Count;
use super::typeref::fold;
use super::{Join, JoinError};
use crate::is_net_name;

/// The direct supertypes that the page of a type gives, and whether one of them is not in the
/// catalog (a .NET type, for example).
pub struct Supers {
    pub parent: Option<String>,
    pub interfaces: Vec<String>,
    pub outside: bool,
}

/// The name of a supertype without its type arguments.
fn bare(name: &str) -> &str {
    name.split_once('<').map_or(name, |(head, _)| head)
}

/// The catalog names of the supertypes that reflection gives, and whether one of them is a .NET
/// type. Any other name that the catalog does not hold is an error, because the import closes the
/// catalog. A type named twice is kept once.
pub fn from_reflection(
    join: &Join<'_>,
    owner: &str,
    names: &[String],
    outside: &mut bool,
) -> Result<Vec<String>, JoinError> {
    let mut out: Vec<String> = Vec::with_capacity(names.len());
    for name in names {
        let Some(found) = join.names.get(&fold(bare(name))) else {
            if is_net_name(name) {
                *outside = true;
                continue;
            }
            return Err(JoinError(format!(
                "{owner}: the supertype `{name}` is not in the catalog"
            )));
        };
        if !out.contains(found) {
            out.push(found.clone());
        }
    }
    Ok(out)
}

/// The supertypes that a page gives. A parent must be a class and an interface of a type must
/// be an interface; a page that says otherwise is skipped and counted. The parent of an
/// interface is a super-interface. A name outside the catalog is not written, and the type is
/// marked.
pub fn from_crawl(join: &mut Join<'_>, kind: ClassKind, entry: &CrawlType) -> Supers {
    let mut out = Supers {
        parent: None,
        interfaces: Vec::new(),
        outside: false,
    };
    let inherits_as_parent = kind != ClassKind::Interface;
    let inherited = entry
        .inherits
        .as_deref()
        .and_then(|name| resolve(join, name, inherits_as_parent, &mut out.outside));
    match inherited {
        Some(found) if inherits_as_parent => out.parent = Some(found),
        Some(found) => out.interfaces.push(found),
        None => {}
    }
    for name in &entry.implements {
        let found = resolve(join, name, false, &mut out.outside);
        match found {
            Some(found) if !out.interfaces.contains(&found) => out.interfaces.push(found),
            _ => {}
        }
    }
    out
}

fn resolve(join: &mut Join<'_>, name: &str, as_parent: bool, outside: &mut bool) -> Option<String> {
    let folded = fold(bare(name));
    let Some(found) = join.names.get(&folded).cloned() else {
        join.report.add(Count::CrawlSupertypeOutside, 1);
        *outside = true;
        return None;
    };
    let wanted = if as_parent {
        ClassKind::Class
    } else {
        ClassKind::Interface
    };
    if join.kinds.get(&folded) == Some(&wanted) {
        return Some(found);
    }
    join.report.add(Count::CrawlSupertypeNotValid, 1);
    None
}
