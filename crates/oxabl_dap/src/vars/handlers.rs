//! The requests `scopes`, `variables` and `evaluate`.

use std::io::Write;

use oxabl_debug::{Client, SessionError, State, TcpLink};
use serde_json::{Value, json};

use super::item::{Expand, Item};
use super::read::{self, Children, Scopes};
use super::{Handles, Node, PAGE_MAX, expr};
use crate::adapter::Adapter;
use crate::args::{self, EvaluateArguments, ScopesArguments, VariablesArguments};
use crate::session::Session;

const NOT_STOPPED: &str = "the program is running";

// The DAP frame ids are the positions in the stack that the last `stackTrace` gave, from 1 for
// the newest, with the wrapper left out: the oldest row, so the counts from the newest agree
// with the AVM's.
fn frame_index(frame_id: i64) -> Result<usize, String> {
    frame_id
        .checked_sub(1)
        .and_then(|index| usize::try_from(index).ok())
        .ok_or_else(|| format!("{frame_id} is not a frame id"))
}

// Runs a question about a frame: selects the frame, asks, and selects the newest frame again, so
// that the AVM is as the stop left it. The newest frame needs no move.
fn at_frame<T>(
    client: &mut Client<TcpLink>,
    frame: usize,
    ask: impl FnOnce(&mut Client<TcpLink>) -> Result<T, SessionError>,
) -> Result<T, SessionError> {
    if frame == 0 {
        return ask(client);
    }
    client.select_frame(frame)?;
    let answer = ask(client);
    let restored = client.select_frame(0);
    let value = answer?;
    restored?;
    Ok(value)
}

// A scope with its items, or nothing for an empty list.
fn scope(
    handles: &mut Handles,
    frame: usize,
    name: &str,
    hint: Option<&str>,
    items: Vec<Item>,
) -> Option<Value> {
    if items.is_empty() {
        return None;
    }
    let named = items.len();
    let reference = handles.items(frame, items);
    let mut scope = json!({
        "name": name,
        "variablesReference": reference,
        "namedVariables": named,
        "expensive": false,
    });
    if let Some(hint) = hint {
        scope["presentationHint"] = json!(hint);
    }
    Some(scope)
}

fn scopes_json(handles: &mut Handles, frame: usize, data: Scopes) -> Vec<Value> {
    let Scopes {
        parameters,
        locals,
        this_object,
        buffers,
        temp_tables,
        datasets,
    } = data;
    let mut out: Vec<Value> = [
        scope(handles, frame, "Parameters", Some("arguments"), parameters),
        scope(handles, frame, "Locals", Some("locals"), locals),
        scope(handles, frame, "THIS-OBJECT", None, this_object),
        scope(handles, frame, "Buffers", None, buffers),
        scope(handles, frame, "Temp-tables", None, temp_tables),
        scope(handles, frame, "Datasets", None, datasets),
    ]
    .into_iter()
    .flatten()
    .collect();
    if out.is_empty() {
        // A frame with nothing still has a scope for the editor to show.
        out.push(json!({
            "name": "Locals",
            "presentationHint": "locals",
            "variablesReference": 0,
            "expensive": false,
        }));
    }
    out
}

// The window that a `variables` request asks for: where it starts, how many, and whether the
// client asked for a count (then the response has no marker for the variables left out).
struct Window {
    start: usize,
    limit: usize,
    bounded_by_client: bool,
}

impl Window {
    fn of(arguments: &VariablesArguments) -> Window {
        let asked = arguments
            .count
            .filter(|&count| count > 0)
            .and_then(|count| usize::try_from(count).ok());
        Window {
            start: arguments
                .start
                .and_then(|start| usize::try_from(start).ok())
                .unwrap_or(0),
            limit: asked.map_or(PAGE_MAX, |count| count.min(PAGE_MAX)),
            bounded_by_client: asked.is_some(),
        }
    }
}

// A child list is indexed for an array and named for everything else.
fn wanted(filter: Option<&str>, indexed: bool) -> bool {
    match filter {
        Some("indexed") => indexed,
        Some("named") => !indexed,
        _ => true,
    }
}

// The session, when the program is stopped: a question needs a stopped AVM.
fn require_stopped(session: &Session) -> Result<(), String> {
    match session.client.state() {
        State::Stopped => Ok(()),
        _ => Err(NOT_STOPPED.to_string()),
    }
}

impl<W: Write> Adapter<W> {
    pub fn scopes(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: ScopesArguments = args::read(arguments)?;
        let frame = frame_index(arguments.frame_id)?;
        let session = self.session()?;
        require_stopped(session)?;
        match at_frame(&mut session.client, frame, read::fetch_scopes) {
            Ok(data) => Ok(json!({"scopes": scopes_json(&mut session.vars, frame, data)})),
            Err(error) => Err(self.fail(error)),
        }
    }

    pub fn variables(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: VariablesArguments = args::read(arguments)?;
        let window = Window::of(&arguments);
        let session = self.session()?;
        require_stopped(session)?;
        let node = session
            .vars
            .get(arguments.variables_reference)
            .cloned()
            .ok_or(
                "this variables reference is not valid: the program has run on since it was given",
            )?;
        let (frame, children) = match node {
            Node::Items { frame, items } => {
                // A scope has named children only.
                if !wanted(arguments.filter.as_deref(), false) {
                    return Ok(json!({"variables": []}));
                }
                (frame, page_of(items, &window))
            }
            Node::Lazy { frame, expand } => {
                let indexed = matches!(expand, Expand::Array { .. });
                if !wanted(arguments.filter.as_deref(), indexed) {
                    return Ok(json!({"variables": []}));
                }
                let asked = (window.start, window.limit);
                let watches = &mut session.watches;
                let answer = at_frame(&mut session.client, frame, |client| {
                    read::children(client, watches, &expand, asked)
                });
                match answer {
                    Ok(children) => (frame, children),
                    Err(error) => return Err(self.fail(error)),
                }
            }
        };
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        Ok(variables_json(&mut session.vars, frame, &children, &window))
    }

    pub fn evaluate(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: EvaluateArguments = args::read(arguments)?;
        let expression = expr::validate(&arguments.expression)?;
        let frame = arguments
            .frame_id
            .map(frame_index)
            .transpose()?
            .unwrap_or(0);
        let session = self.session()?;
        require_stopped(session)?;
        let watches = &mut session.watches;
        let answer = at_frame(&mut session.client, frame, |client| {
            read::evaluate(client, watches, expression)
        });
        let item = match answer {
            Ok(Ok(item)) => item,
            Ok(Err(text)) => return Err(text),
            Err(error) => return Err(self.fail(error)),
        };
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        Ok(evaluate_json(&mut session.vars, frame, &item))
    }
}

fn page_of(items: Vec<Item>, window: &Window) -> Children {
    let total = items.len();
    Children {
        items: items
            .into_iter()
            .skip(window.start)
            .take(window.limit)
            .collect(),
        total,
    }
}

fn evaluate_json(handles: &mut Handles, frame: usize, item: &Item) -> Value {
    let shown = item.to_json(handles, frame);
    let mut out = json!({
        "result": item.value,
        "type": item.type_text,
        "variablesReference": shown["variablesReference"],
    });
    if let Some(count) = shown.get("indexedVariables") {
        out["indexedVariables"] = count.clone();
    }
    out
}

fn variables_json(
    handles: &mut Handles,
    frame: usize,
    children: &Children,
    window: &Window,
) -> Value {
    let mut variables: Vec<Value> = children
        .items
        .iter()
        .map(|item| item.to_json(handles, frame))
        .collect();
    let rest = children
        .total
        .saturating_sub(window.start)
        .saturating_sub(children.items.len());
    if rest > 0 && !window.bounded_by_client {
        variables.push(json!({
            "name": "…",
            "value": format!("{rest} more: ask with start and count"),
            "variablesReference": 0,
        }));
    }
    json!({"variables": variables})
}
