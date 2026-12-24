//! The entries of a `<service>.handlers` file. The file is untrusted text: what is not
//! understood is a problem or a reason, never guessed.

use std::collections::BTreeSet;

use oxabl_workspace::HttpMethod;
use serde::Deserialize;
use serde_json::value::RawValue;
use serde_json::{Map, Value};

use super::{Declared, ENTRIES_MAX, Found, is_class_text};
use crate::model::{RouteProblemKind, RouteReason};

#[derive(Deserialize)]
struct File<'a> {
    version: Option<Value>,
    #[serde(rename = "serviceName")]
    service_name: Option<Value>,
    #[serde(borrow, default)]
    handlers: Option<Vec<&'a RawValue>>,
    #[serde(flatten)]
    rest: Map<String, Value>,
}

/// Read `text`. `service` is the service that the place of the file gives, for a file with no
/// `serviceName`.
pub(super) fn read(text: &str, service: Option<&str>, found: &mut Found) {
    let file: File<'_> = match serde_json::from_str(text) {
        Ok(file) => file,
        Err(error) => {
            let at = error_place(text, error.line(), error.column());
            found.problem(RouteProblemKind::NotJson, at);
            return;
        }
    };
    if file.version.as_ref().and_then(Value::as_str) != Some("2.0") {
        found.problem(RouteProblemKind::UnsupportedVersion, (1, 1));
        return;
    }
    if file.rest.keys().any(|key| key != "note") {
        found.problem(RouteProblemKind::UnknownKey, (1, 1));
    }
    let service = match &file.service_name {
        None => service,
        Some(Value::String(name)) if name.is_empty() => None,
        Some(Value::String(name)) if is_class_text(name) => Some(name.as_str()),
        Some(_) => {
            found.problem(RouteProblemKind::InvalidEntry, (1, 1));
            return;
        }
    };
    let Some(handlers) = file.handlers else {
        found.problem(RouteProblemKind::InvalidEntry, (1, 1));
        return;
    };
    if handlers.len() > ENTRIES_MAX {
        found.problem(RouteProblemKind::TooMany, (1, 1));
    }
    let mut places = Places::new(text);
    for raw in handlers.into_iter().take(ENTRIES_MAX) {
        // A borrowed `RawValue` is a part of `text`, so its address gives its offset.
        let offset = raw.get().as_ptr().addr() - text.as_ptr().addr();
        let at = places.at(offset);
        match entry(raw.get()) {
            Some(mut declared) => {
                declared.service = service.map(str::to_string);
                declared.at = at;
                found.declared.push(declared);
            }
            None => found.problem(RouteProblemKind::InvalidEntry, at),
        }
    }
}

/// The place of a `serde_json` error, whose column counts bytes, with a column in characters.
fn error_place(text: &str, line: usize, byte_column: usize) -> (u32, u32) {
    let row = text.split('\n').nth(line.saturating_sub(1)).unwrap_or("");
    let before = row
        .char_indices()
        .take_while(|(at, _)| at + 1 < byte_column)
        .count();
    let number = |n: usize| u32::try_from(n).unwrap_or(u32::MAX);
    (number(line.max(1)), number(before + 1))
}

fn entry(text: &str) -> Option<Declared> {
    let mut object: Map<String, Value> = serde_json::from_str(text).ok()?;
    let Some(Value::String(uri)) = object.remove("uri") else {
        return None;
    };
    let Some(Value::String(class)) = object.remove("class") else {
        return None;
    };
    if !is_class_text(&class) {
        return None;
    }
    let enabled = match object.remove("enabled") {
        None => true,
        Some(Value::Bool(enabled)) => enabled,
        Some(_) => return None,
    };
    let mut reasons = BTreeSet::new();
    let methods = match object.remove("methods") {
        None => None,
        Some(Value::Array(list)) => Some(methods(&list, &mut reasons)?),
        Some(_) => return None,
    };
    if !object.is_empty() {
        reasons.insert(RouteReason::UnknownKey);
    }
    Some(Declared {
        uri: Some(uri),
        class,
        methods,
        is_disabled: !enabled,
        reasons,
        ..Declared::default()
    })
}

fn methods(list: &[Value], reasons: &mut BTreeSet<RouteReason>) -> Option<Vec<HttpMethod>> {
    let mut methods = BTreeSet::new();
    for value in list {
        match HttpMethod::named(value.as_str()?) {
            Some(method) => drop(methods.insert(method)),
            None => drop(reasons.insert(RouteReason::MethodsUnknown)),
        }
    }
    Some(methods.into_iter().collect())
}

/// The line and column of offsets of a text that only grow, in one walk of the text.
struct Places<'a> {
    text: &'a str,
    offset: usize,
    line: u32,
    column: u32,
}

impl<'a> Places<'a> {
    fn new(text: &'a str) -> Self {
        Self {
            text,
            offset: 0,
            line: 1,
            column: 1,
        }
    }

    fn at(&mut self, offset: usize) -> (u32, u32) {
        assert!(offset >= self.offset);
        for c in self.text[self.offset..offset].chars() {
            if c == '\n' {
                self.line = self.line.saturating_add(1);
                self.column = 1;
            } else {
                self.column = self.column.saturating_add(1);
            }
        }
        self.offset = offset;
        (self.line, self.column)
    }
}
