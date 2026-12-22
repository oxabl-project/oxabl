//! The method that a launch runs (`method` next to a `.cls` `program`). The class is read on
//! this machine, so a method that a launch cannot call is refused before the AVM starts.

use std::path::{Path, PathBuf};

use oxabl_ast::AccessModifier;
use oxabl_index::{ClassFacts, IncludeContext, index_file};
use oxabl_semantic::{
    ClassKind, ClassMembers, ClassResolution, IndexName, IndexedFileId, SymbolKind, WorkspaceIndex,
};
use oxabl_workspace::{
    EncodedFileSystem, FileSystem, PreprocessorConfig, SourceDecoding, SourceEncoding,
};

use crate::pathmap::PathMap;

/// The wrapper's target for a static method: `static-method:<type>:<method>`.
pub const STATIC_PREFIX: &str = "static-method:";
/// The wrapper's target for a method of a new object: `new-method:<type>:<method>`.
pub const INSTANCE_PREFIX: &str = "new-method:";

/// The most base classes that the search of a method walks.
const BASES_MAX: usize = 64;

/// A launch of a method, as the arguments name it.
pub struct Query<'a> {
    /// `program` as the client wrote it.
    pub program: &'a str,
    /// `program` as the AVM sees it.
    pub program_avm: &'a str,
    pub method: &'a str,
    /// The directory of the AVM process on this machine.
    pub cwd: Option<&'a str>,
    /// The PROPATH entries, as the AVM sees them.
    pub propath: &'a [String],
    pub paths: &'a PathMap,
}

/// The wrapper's target of the method.
///
/// # Errors
///
/// The reason why the launch cannot call the method.
pub fn target(query: &Query<'_>) -> Result<String, String> {
    let method = query.method;
    if !has_cls_extension(query.program_avm) {
        return Err(format!(
            "method needs a program that is a .cls file, not {:?}",
            query.program
        ));
    }
    let fs = EncodedFileSystem::new(SourceDecoding::new(
        SourceEncoding::Utf8,
        Some(SourceEncoding::Windows1252),
    ));
    let include_paths = local_propath(query);
    let file = local_file(query, &include_paths).ok_or_else(|| {
        format!(
            "cannot read {:?} on this machine to check the method {method}: name the file as \
             this machine has it, or set pathMappings",
            query.program
        )
    })?;
    let source = fs.read(&file).map_err(|error| {
        format!(
            "cannot read {} to check the method: {error}",
            file.display()
        )
    })?;
    let predefined = PreprocessorConfig::default();
    let includes = IncludeContext {
        fs: &fs,
        include_paths: &include_paths,
        root_relative_paths: &[],
        predefined: &predefined,
    };
    let facts = index_file(IndexedFileId::new(1), &source, &includes);
    let class = facts.classes.first().ok_or_else(|| {
        format!(
            "{} has no class that can be read, so its methods are not known",
            file.display()
        )
    })?;
    let name = class.descriptor.name.as_str();
    if class.descriptor.kind != ClassKind::Class {
        return Err(format!("{name} is not a class: it has no method to run"));
    }
    let type_name = type_name_in(query.program_avm, name).ok_or_else(|| {
        format!(
            "{} declares the class {name}, which does not match the path of the file",
            query.program
        )
    })?;
    let index = oxabl_index::BatchIndex::new(&fs, &include_paths).with_preprocessor(&predefined);
    let is_static = find(class, method, &type_name, &index)?;
    if is_static {
        return Ok(format!("{STATIC_PREFIX}{type_name}:{method}"));
    }
    if class.descriptor.is_abstract {
        return Err(format!(
            "{type_name} is abstract: no object of it can be made to run the method {method}"
        ));
    }
    Ok(format!("{INSTANCE_PREFIX}{type_name}:{method}"))
}

fn has_cls_extension(path: &str) -> bool {
    path.len() > 4
        && path
            .get(path.len() - 4..)
            .is_some_and(|tail| tail.eq_ignore_ascii_case(".cls"))
}

// The PROPATH entries that this machine has, and the directory of the AVM process.
fn local_propath(query: &Query<'_>) -> Vec<PathBuf> {
    let cwd = query.cwd.map(Path::new);
    query
        .propath
        .iter()
        .filter_map(|entry| query.paths.to_local(entry))
        .map(|entry| match cwd {
            Some(cwd) => cwd.join(entry),
            None => PathBuf::from(entry),
        })
        .chain(cwd.map(Path::to_path_buf))
        .collect()
}

// The file of `program` on this machine: as written, then as the path map names it. A relative
// path is looked for in the directory of the AVM process and then on the PROPATH.
fn local_file(query: &Query<'_>, include_paths: &[PathBuf]) -> Option<PathBuf> {
    let mapped = query.paths.to_local(query.program_avm);
    let cwd = query.cwd.map(Path::new);
    [Some(query.program), mapped.as_deref()]
        .into_iter()
        .flatten()
        .flat_map(|name| {
            cwd.map(|cwd| cwd.join(name))
                .into_iter()
                .chain(include_paths.iter().map(move |entry| entry.join(name)))
                .chain(Path::new(name).is_absolute().then(|| PathBuf::from(name)))
        })
        .find(|file| file.is_file())
}

// The type name of the class `folded` in the spelling of its path: the AVM finds the file by the
// type name, and on Unix the case of the file name counts.
fn type_name_in(path: &str, folded: &str) -> Option<String> {
    let stem = path.get(..path.len().checked_sub(4)?)?;
    let segments = folded.split('.').count();
    let mut parts: Vec<&str> = stem.rsplit(['/', '\\']).take(segments).collect();
    parts.reverse();
    let name = parts.join(".");
    (IndexName::new(&name).as_str() == folded).then_some(name)
}

/// Whether the method with no parameters is static, from the class or the nearest base class that
/// declares one.
fn find(
    class: &ClassFacts,
    method: &str,
    type_name: &str,
    index: &dyn WorkspaceIndex,
) -> Result<bool, String> {
    let wanted = IndexName::new(method);
    let mut descriptor = class.descriptor.clone();
    let mut members = class.members.clone();
    let mut complete = descriptor.members_complete;
    let mut takes_arguments = false;
    let mut unread_base = None;
    for depth in 0..BASES_MAX {
        match no_parameter_row(&members, &wanted, depth > 0) {
            Row::Found { access, is_static } => {
                return match access {
                    AccessModifier::Public => Ok(is_static),
                    _ => Err(format!(
                        "the method {method} of {type_name} is not PUBLIC: a launch calls only a \
                         PUBLIC method"
                    )),
                };
            }
            Row::TakesArguments => takes_arguments = true,
            Row::None => {}
        }
        let Some(base) = descriptor.inherits.clone() else {
            break;
        };
        match descriptor.imports.resolve_class(base.as_written(), index) {
            ClassResolution::Class(next) => match index.class_members(&next.name) {
                oxabl_semantic::IndexAnswer::Found(found) => {
                    complete &= next.members_complete;
                    descriptor = next;
                    members = found;
                }
                _ => {
                    unread_base = Some(base);
                    break;
                }
            },
            ClassResolution::Builtin(_) => break,
            _ => {
                unread_base = Some(base);
                break;
            }
        }
    }
    if takes_arguments {
        return Err(format!(
            "the method {method} of {type_name} takes arguments: a launch calls only a method \
             with no parameters"
        ));
    }
    Err(match unread_base {
        Some(base) => format!(
            "no method {method} is found in {type_name}, and its base class {} cannot be read on \
             this machine: check propath and pathMappings",
            base.as_written()
        ),
        None if !complete => format!(
            "no method {method} is found in {type_name}. An {{include}} or an &IF may hide \
             members of the class from this check"
        ),
        None => format!("{type_name} has no method {method}"),
    })
}

enum Row {
    Found {
        access: AccessModifier,
        is_static: bool,
    },
    TakesArguments,
    None,
}

// The row of the method with no parameters. A private method of a base class is not a member of
// the class that was launched. A list of parameters that an `&IF` hides counts as empty: the AVM
// is the one that knows it.
fn no_parameter_row(members: &ClassMembers, wanted: &IndexName, is_base: bool) -> Row {
    let mut rows = members
        .named(wanted.as_str())
        .filter(|row| row.kind == SymbolKind::Function)
        .filter(|row| !(is_base && row.access == AccessModifier::Private))
        .peekable();
    if rows.peek().is_none() {
        return Row::None;
    }
    rows.find(|row| row.params.as_ref().is_none_or(|params| params.is_empty()))
        .map_or(Row::TakesArguments, |row| Row::Found {
            access: row.access,
            is_static: row.is_static,
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_type_name_takes_the_spelling_of_the_path() {
        assert_eq!(
            type_name_in("/w/app/Util/MyCalc.cls", "util.mycalc").as_deref(),
            Some("Util.MyCalc")
        );
        assert_eq!(
            type_name_in("C:\\w\\Calc.CLS", "calc").as_deref(),
            Some("Calc")
        );
        assert_eq!(type_name_in("/w/Calc.cls", "util.calc"), None);
        assert_eq!(type_name_in("/w/Other.cls", "calc"), None);
    }
}
