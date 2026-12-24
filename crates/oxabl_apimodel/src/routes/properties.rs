//! The `handlerN=` and `defaultHandler=` lines of the `[<instance>.<app>.WEB]` sections of an
//! `openedge.properties` file. The file can hold passwords: a value or a line of any other key is
//! never copied, and a problem gives a place and no text.

use std::collections::BTreeMap;

use oxabl_workspace::openedge_properties::{self, Entry, Section};

use super::{Declared, ENTRIES_MAX, Found, is_class_reference, is_class_text};
use crate::model::{RouteProblemKind, RouteReason};

pub(super) fn read(text: &str, found: &mut Found) {
    let Ok(properties) = openedge_properties::parse(text) else {
        found.problem(RouteProblemKind::Unreadable, (1, 1));
        return;
    };
    let mut names: BTreeMap<&str, u32> = BTreeMap::new();
    for section in &properties.sections {
        *names.entry(section.name.as_str()).or_default() += 1;
    }
    for (index, section) in properties.sections.iter().enumerate() {
        let Some(app) = web_app(&section.name) else {
            continue;
        };
        if !section.name.ends_with(".WEB") || names.get(section.name.as_str()) != Some(&1) {
            found.problem(RouteProblemKind::LineNotUnderstood, (section.line, 1));
            continue;
        }
        for note in &properties.notes {
            if note.section == Some(index) && is_handler_key(&note.text) {
                found.problem(RouteProblemKind::LineNotUnderstood, (note.line, 1));
            }
        }
        read_section(section, app, found);
    }
}

/// The web application of a `<instance>.<app>.WEB` section name, in any case.
fn web_app(name: &str) -> Option<&str> {
    let mut parts = name.split('.');
    let (_, app, transport) = (parts.next()?, parts.next()?, parts.next()?);
    (parts.next().is_none() && transport.eq_ignore_ascii_case("WEB")).then_some(app)
}

fn is_handler_key(text: &str) -> bool {
    let starts = |prefix: &str| {
        text.get(..prefix.len())
            .is_some_and(|head| head.eq_ignore_ascii_case(prefix))
    };
    starts("handler") || starts("defaultHandler")
}

fn read_section(section: &Section, app: &str, found: &mut Found) {
    let mut handlers: BTreeMap<u32, Vec<&Entry>> = BTreeMap::new();
    let mut defaults: Vec<&Entry> = Vec::new();
    for entry in section.entries.iter().filter(|e| is_handler_key(&e.key)) {
        let number = entry
            .key
            .strip_prefix("handler")
            .filter(|n| !n.starts_with('0') && n.bytes().all(|b| b.is_ascii_digit()))
            .and_then(|n| n.parse::<u32>().ok());
        match number {
            _ if entry.key == "defaultHandler" => defaults.push(entry),
            Some(number) => handlers.entry(number).or_default().push(entry),
            None => found.problem(RouteProblemKind::LineNotUnderstood, (entry.line, 1)),
        }
    }
    if defaults.len() > 1 {
        for entry in defaults.drain(..) {
            found.problem(RouteProblemKind::LineNotUnderstood, (entry.line, 1));
        }
    }
    if handlers.len() > ENTRIES_MAX {
        found.problem(RouteProblemKind::TooMany, (section.line, 1));
    }
    // PASOE reads `handler1`, `handler2`, and so on: a line after a gap or a repeat may never
    // be tried.
    let mut expected = 1;
    let mut broken = false;
    for (number, entries) in handlers.into_iter().take(ENTRIES_MAX) {
        broken |= number != expected || entries.len() > 1;
        expected = number.saturating_add(1);
        for entry in entries {
            handler(entry, number, broken, app, found);
        }
    }
    for entry in defaults {
        default_handler(entry, app, found);
    }
}

fn handler(entry: &Entry, number: u32, broken: bool, app: &str, found: &mut Found) {
    let parts = entry.value.split_once(':');
    let Some((class, uri)) = parts.map(|(class, uri)| (class.trim(), uri.trim())) else {
        found.problem(RouteProblemKind::LineNotUnderstood, (entry.line, 1));
        return;
    };
    let Some(mut declared) = declared(class, app, entry.line) else {
        found.problem(RouteProblemKind::InvalidEntry, (entry.line, 1));
        return;
    };
    declared.uri = Some(uri.to_string());
    declared.order = Some(number);
    if broken {
        declared.reasons.insert(RouteReason::HandlerOrder);
    }
    found.declared.push(declared);
}

fn default_handler(entry: &Entry, app: &str, found: &mut Found) {
    match declared(&entry.value, app, entry.line) {
        Some(mut declared) => {
            declared.is_default = true;
            found.declared.push(declared);
        }
        None => found.problem(RouteProblemKind::InvalidEntry, (entry.line, 1)),
    }
}

/// A route to `class`, when the text is a class name or a `${name}` reference. Any other text is
/// not copied.
fn declared(class: &str, app: &str, line: u32) -> Option<Declared> {
    let mut declared = Declared {
        class: class.to_string(),
        web_app: Some(app.to_string()),
        at: (line, 1),
        ..Declared::default()
    };
    if is_class_reference(class) {
        declared.reasons.insert(RouteReason::ClassReference);
    } else if !is_class_text(class) {
        return None;
    }
    Some(declared)
}
