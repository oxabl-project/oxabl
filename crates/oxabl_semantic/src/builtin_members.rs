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
            ImportCandidate::Assembly => None,
        })
}

/// The most built-in types one walk of the supertypes reads. The deepest
/// documented hierarchy is far shorter; the bound stops a cycle in the data.
pub const MAX_BUILTIN_SUPERTYPES: usize = 32;

/// The members `class` reaches: its own, then those of its parent classes,
/// then those of its interfaces, nearest first, each type once. A class with
/// no documented parent inherits `Progress.Lang.Object`, as the language
/// says. The second value is false when a supertype is not in the table (a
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
                .iter()
                .filter_map(|line| BuiltinMember::parse(line))
                .map(|member| (current, member)),
        );
        let parent = match current.inherits {
            Some(name) => Some(name),
            None if current.kind == crate::ClassKind::Class
                && !current.name.eq_ignore_ascii_case("Progress.Lang.Object") =>
            {
                Some("Progress.Lang.Object")
            }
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

    #[test]
    fn every_line_of_the_table_reads() {
        let lines = crate::builtin_classes::BUILTIN_MEMBERS;
        assert!(lines.len() > 10_000);
        for line in lines {
            assert!(BuiltinMember::parse(line).is_some(), "{line}");
        }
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
