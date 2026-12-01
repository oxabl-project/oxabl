//! The members of the documented built-in classes, read from the lines of the
//! generated table (`builtin_classes.rs`). A line is ABL-like text:
//!
//! - `METHOD [STATIC ]Name(param AS TYPE, ...) AS RETURN-TYPE`
//! - `PROPERTY [STATIC ]Name AS TYPE`
//! - `EVENT [STATIC ]Name(param AS TYPE, ...)`
//!
//! A line is read only when completion asks for the members of a type, so
//! the table costs nothing on the lex, parse and analysis path.

use crate::ImportContext;
use crate::builtin_classes::{BuiltinClass, builtin_class};
use crate::index::ImportCandidate;

/// What a built-in member is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BuiltinMemberKind {
    Method,
    Property,
    Event,
}

/// One documented member of a built-in type: one overload of a method.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BuiltinMember {
    pub kind: BuiltinMemberKind,
    pub name: &'static str,
    pub is_static: bool,
    /// The parameters between the parentheses, as documented
    /// (`ErrorMessage AS CHARACTER, MessageNumber AS INTEGER`); empty for a
    /// property.
    pub params: &'static str,
    /// The return type of a method (`VOID` for none) or the type of a
    /// property; empty for an event.
    pub ty: &'static str,
    /// The whole line, for the documentation.
    pub line: &'static str,
}

impl BuiltinMember {
    /// Read one line of the table; `None` for a line of another form.
    pub fn parse(line: &'static str) -> Option<BuiltinMember> {
        let (kind, rest) = if let Some(rest) = line.strip_prefix("METHOD ") {
            (BuiltinMemberKind::Method, rest)
        } else if let Some(rest) = line.strip_prefix("PROPERTY ") {
            (BuiltinMemberKind::Property, rest)
        } else {
            (BuiltinMemberKind::Event, line.strip_prefix("EVENT ")?)
        };
        let (is_static, rest) = match rest.strip_prefix("STATIC ") {
            Some(rest) => (true, rest),
            None => (false, rest),
        };
        let (name, params, ty) = match kind {
            BuiltinMemberKind::Property => {
                let (name, ty) = rest.split_once(" AS ")?;
                (name, "", ty)
            }
            BuiltinMemberKind::Method | BuiltinMemberKind::Event => {
                let (name, tail) = rest.split_once('(')?;
                let close = tail.rfind(')')?;
                let ty = tail[close + 1..].strip_prefix(" AS ").unwrap_or("");
                (name, &tail[..close], ty)
            }
        };
        Some(BuiltinMember {
            kind,
            name,
            is_static,
            params,
            ty,
            line,
        })
    }

    /// The types of the parameters, without their names: `CHARACTER,
    /// INTEGER`. A generic type keeps its commas inside `<...>`.
    pub fn param_types(&self) -> String {
        split_params(self.params)
            .map(|param| param.split_once(" AS ").map_or(param, |(_, ty)| ty))
            .collect::<Vec<_>>()
            .join(", ")
    }
}

/// The parameters of a list, split at the commas outside `<...>`.
fn split_params(params: &str) -> impl Iterator<Item = &str> {
    let mut depth = 0u32;
    let mut start = 0usize;
    let mut parts = Vec::new();
    for (at, byte) in params.bytes().enumerate() {
        match byte {
            b'<' => depth += 1,
            b'>' => depth = depth.saturating_sub(1),
            b',' if depth == 0 => {
                parts.push(params[start..at].trim());
                start = at + 1;
            }
            _ => {}
        }
    }
    let last = params[start..].trim();
    if !last.is_empty() {
        parts.push(last);
    }
    parts.into_iter()
}

/// The documented built-in type that the type name `raw` stands for under
/// `imports`, in the search order of the resolve pass (the implicit
/// `Progress.Lang` import last). `None` when no candidate is a built-in type.
pub fn builtin_class_named(imports: &ImportContext, raw: &str) -> Option<&'static BuiltinClass> {
    imports
        .candidates(raw)
        .find_map(|candidate| match candidate {
            ImportCandidate::Name(name) => builtin_class(name.as_written()),
            ImportCandidate::Assembly(_) => None,
        })
}

/// The most built-in types one walk of the supertypes reads. The deepest
/// documented hierarchy is far shorter; the bound stops a cycle in the data.
pub const MAX_BUILTIN_SUPERTYPES: usize = 32;

/// The members `class` reaches: its own, then those of its parent classes,
/// then those of its interfaces, nearest first, each type once. A class with
/// no documented parent inherits `Progress.Lang.Object`, as the language
/// says, and an enum with none `Progress.Lang.Enum`. The second value is false when a supertype is not in the table (a
/// .NET type) or the walk stopped at its bound.
pub fn builtin_surface(
    class: &'static BuiltinClass,
) -> (Vec<(&'static BuiltinClass, BuiltinMember)>, bool) {
    let mut members = Vec::new();
    let mut complete = true;
    let mut seen: Vec<&'static BuiltinClass> = Vec::new();
    let mut queue: Vec<&'static BuiltinClass> = vec![class];
    let mut next = 0usize;
    while next < queue.len() {
        let current = queue[next];
        next += 1;
        if seen.iter().any(|c| std::ptr::eq(*c, current)) {
            continue;
        }
        if seen.len() == MAX_BUILTIN_SUPERTYPES {
            complete = false;
            break;
        }
        seen.push(current);
        members.extend(
            current
                .member_lines()
                .filter_map(BuiltinMember::parse)
                .map(|member| (current, member)),
        );
        let parent = match current.inherits {
            Some(name) => Some(name),
            None if current.kind == crate::ClassKind::Class
                && !current.name.eq_ignore_ascii_case("Progress.Lang.Object") =>
            {
                Some("Progress.Lang.Object")
            }
            // The documentation names no parent for one enum.
            None if current.kind == crate::ClassKind::Enum => Some("Progress.Lang.Enum"),
            None => None,
        };
        for name in parent.into_iter().chain(current.implements.iter().copied()) {
            match builtin_class(name) {
                Some(found) => queue.push(found),
                None => complete = false,
            }
        }
    }
    (members, complete)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_line_of_each_kind_reads_back() {
        let method = BuiltinMember::parse(
            "METHOD STATIC Pick(m AS Progress.Collections.IMap<K,V>, i AS INTEGER) AS LOGICAL",
        )
        .unwrap();
        assert_eq!(method.kind, BuiltinMemberKind::Method);
        assert_eq!(method.name, "Pick");
        assert!(method.is_static);
        assert_eq!(method.ty, "LOGICAL");
        assert_eq!(
            method.param_types(),
            "Progress.Collections.IMap<K,V>, INTEGER"
        );
        let property = BuiltinMember::parse("PROPERTY ReturnValue AS CHARACTER").unwrap();
        assert_eq!(
            (
                property.kind,
                property.name,
                property.ty,
                property.is_static
            ),
            (
                BuiltinMemberKind::Property,
                "ReturnValue",
                "CHARACTER",
                false
            )
        );
        let event = BuiltinMember::parse("EVENT Done(sender AS Progress.Lang.Object)").unwrap();
        assert_eq!(
            (event.kind, event.name, event.ty),
            (BuiltinMemberKind::Event, "Done", "")
        );
        assert_eq!(BuiltinMember::parse("CONSTRUCTOR X()"), None);
    }

    fn is_identifier(name: &str) -> bool {
        let mut bytes = name.bytes();
        bytes
            .next()
            .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
            && bytes.all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
    }

    #[test]
    fn every_line_of_the_table_reads_and_has_the_name_of_a_member() {
        let lines = crate::builtin_classes::BUILTIN_MEMBERS;
        assert!(lines.lines().count() > 10_000);
        for line in lines.lines() {
            let member = BuiltinMember::parse(line).unwrap_or_else(|| panic!("{line}"));
            assert!(is_identifier(member.name), "{line}");
        }
    }

    #[test]
    fn the_members_that_the_pages_hide_behind_an_example_have_their_names() {
        let names = |class: &str| -> Vec<&'static str> {
            builtin_class(class)
                .unwrap()
                .member_lines()
                .filter_map(BuiltinMember::parse)
                .map(|m| m.name)
                .collect()
        };
        assert!(names("Progress.Lang.ProError").contains(&"CallStack"));
        for wanted in ["Invoke", "GetPropertyValue", "SetPropertyValue"] {
            assert!(names("Progress.Lang.Class").contains(&wanted), "{wanted}");
        }
        assert!(names("Progress.Util.EnumHelper").contains(&"Add"));
        assert!(names("OpenEdge.Core.Folder").contains(&"Files"));
    }

    /// `?`, or a dotted name with its generic arguments, `[]` and `EXTENT`.
    fn is_type(ty: &str) -> bool {
        let ty = ty.strip_suffix(" EXTENT").unwrap_or(ty);
        let ty = ty.strip_suffix("[]").unwrap_or(ty);
        let head = ty.split_once('<').map_or(ty, |(head, _)| head);
        ty == "?" || head.split('.').all(is_identifier)
    }

    #[test]
    fn no_type_of_the_table_is_the_text_of_a_page() {
        for line in crate::builtin_classes::BUILTIN_MEMBERS.lines() {
            let member = BuiltinMember::parse(line).unwrap();
            let params = member.param_types();
            let params = params.split(", ").filter(|t| !t.is_empty());
            for ty in std::iter::once(member.ty).chain(params) {
                assert!(ty.is_empty() || is_type(ty), "{ty:?} in {line}");
            }
        }
    }

    #[test]
    fn an_enum_without_a_parent_reaches_progress_lang_enum() {
        let (members, complete) = builtin_surface(builtin_class("Progress.IO.ByteOrder").unwrap());
        assert!(complete);
        let names: Vec<&str> = members.iter().map(|(_, m)| m.name).collect();
        assert!(names.contains(&"GetValue"), "{names:?}");
    }

    #[test]
    fn a_class_reaches_the_members_of_progress_lang_object() {
        let (members, complete) = builtin_surface(builtin_class("Progress.Lang.AppError").unwrap());
        assert!(complete);
        let names: Vec<&str> = members.iter().map(|(_, m)| m.name).collect();
        for wanted in [
            "AddMessage",
            "ReturnValue",
            "GetMessage",
            "ToString",
            "GetClass",
        ] {
            assert!(names.contains(&wanted), "{wanted} in {names:?}");
        }
    }
}
