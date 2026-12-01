//! The requests `scopes`, `variables` and `evaluate`.

use std::io::Write;

use oxabl_debug::{SessionError, State};
use serde_json::{Value, json};

use super::item::{Expand, Item};
use super::read::{self, Children, Plan, Scopes};
use super::{FRAMES_FULL, Handles, Node, PAGE_MAX, expr};
use crate::adapter::Adapter;
use crate::args::{self, EvaluateArguments, ScopesArguments, VariablesArguments};
use crate::session::Session;
use crate::stops;

const NOT_STOPPED: &str = "the program is running";

const NOT_READ: &str = "the variables of this frame were not read in this stop: open the Variables \
    view first (the AVM runs the getter of each property of an object when it lists the frame of \
    a method, so a hover or an evaluate does not)";

// Reads the lists of a frame, once for each stop: the scopes and `evaluate` both need them, and
// the AVM runs the getter of each property of the object of a frame when it lists the frame.
// The members that the lists show as variables are the first that `evaluate` may read. The inner
// error is the reason when the table of kept frames holds only methods: the frame is then not
// read at all, because a read that could not be kept would be made again.
fn ensure_frame(session: &mut Session, frame: usize) -> Result<Result<(), String>, SessionError> {
    if session.vars.frame(frame).is_some() {
        return Ok(Ok(()));
    }
    if !session.vars.has_room_for_frame() {
        return Ok(Err(FRAMES_FULL.to_string()));
    }
    let data = read::at_frame(&mut session.client, frame, read::fetch_frame)?;
    for item in data.this_object_data_members() {
        session.vars.note_data_member(frame, item);
    }
    Ok(session.vars.keep_frame(frame, data).map_err(str::to_string))
}

// What `evaluate` does when it needs the lists of a frame that this stop has not read. A hover
// never reads them, and nothing reads the lists of a method's frame: the AVM runs the getter of
// each property of the object to list it ("The variables of a frame of a method"). The scopes
// request, which the person's Variables view makes, is the one that reads them.
fn frame_for_evaluate(
    session: &mut Session,
    frame: usize,
    hover: bool,
) -> Result<Result<(), String>, SessionError> {
    if session.vars.frame(frame).is_some() {
        return Ok(Ok(()));
    }
    if hover || session.vars.is_method_frame(frame) != Some(false) {
        return Ok(Err(NOT_READ.to_string()));
    }
    ensure_frame(session, frame)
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
// response says that it left variables out. A client that asks for a count within the bound
// knows what it asked for and gets no marker. A client that asks for no count, or for more than
// the bound, would believe that it has all of them, so it gets the marker.
struct Window {
    start: usize,
    limit: usize,
    marks_the_rest: bool,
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
            marks_the_rest: asked.is_none_or(|count| count > PAGE_MAX),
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
pub(super) fn require_stopped(session: &Session) -> Result<(), String> {
    match session.client.state() {
        State::Stopped => Ok(()),
        _ => Err(NOT_STOPPED.to_string()),
    }
}

impl<W: Write> Adapter<W> {
    // Reads the stack when no `stackTrace` did in this stop: the frame ids and the frames that are
    // members of a class come from it.
    fn ensure_stack(&mut self) -> Result<(), String> {
        let session = self.session()?;
        require_stopped(session)?;
        if session.vars.visible_frames().is_some() {
            return Ok(());
        }
        let rows = match session.client.stack() {
            Ok(rows) => rows,
            Err(error) => return Err(self.fail(error)),
        };
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        let wrapper = session.wrapper.clone();
        session.vars.keep_visible_frames(
            stops::visible_indexes(&rows, wrapper.as_deref()),
            stops::method_indexes(&rows, wrapper.as_deref()),
        );
        Ok(())
    }

    // The AVM index (newest is 0) of the frame that `stackTrace` showed with this id. The ids are
    // positions in the list of the visible frames, so a frame that the editor never sees (the
    // wrapper) cannot be named, wherever it is in the stack.
    fn frame_of(&mut self, frame_id: i64) -> Result<usize, String> {
        self.ensure_stack()?;
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        frame_id
            .checked_sub(1)
            .and_then(|position| usize::try_from(position).ok())
            .and_then(|position| session.vars.visible_frames()?.get(position).copied())
            .ok_or_else(|| format!("{frame_id} is not a frame of this stop"))
    }

    pub fn scopes(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: ScopesArguments = args::read(arguments)?;
        let frame = self.frame_of(arguments.frame_id)?;
        let session = self.session()?;
        match ensure_frame(session, frame) {
            Ok(Ok(())) => {}
            Ok(Err(reason)) => return Err(reason),
            Err(error) => return Err(self.fail(error)),
        }
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        let data = session
            .vars
            .frame(frame)
            .map(read::FrameData::scopes)
            .ok_or("the frame was not read")?;
        Ok(json!({"scopes": scopes_json(&mut session.vars, frame, data)}))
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
                watches.bind(session.vars.frame(frame));
                let answer = read::at_frame(&mut session.client, frame, |client| {
                    read::children(client, watches, &expand, asked)
                });
                match answer {
                    Ok(mut children) => {
                        for item in std::mem::take(&mut children.data_members) {
                            session.vars.note_data_member(frame, item);
                        }
                        for item in &children.items {
                            session.vars.note_shown(
                                arguments.variables_reference,
                                frame,
                                item.clone(),
                            );
                        }
                        (frame, children)
                    }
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
        let hover = arguments.context.as_deref() == Some("hover");
        let frame = match arguments.frame_id {
            Some(frame_id) => self.frame_of(frame_id)?,
            None => {
                self.ensure_stack()?;
                0
            }
        };
        let session = self.session()?;
        require_stopped(session)?;
        match frame_for_evaluate(session, frame, hover) {
            Ok(Ok(())) => {}
            Ok(Err(text)) => return Err(text),
            Err(error) => return Err(self.fail(error)),
        }
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        let Some(data) = session.vars.frame(frame) else {
            return Err("the frame was not read".to_string());
        };
        let item = match read::plan(data, &session.vars, frame, expression) {
            Plan::Answer(item) => *item,
            Plan::Refuse(text) => return Err(text),
            Plan::Watch => {
                let watches = &mut session.watches;
                watches.bind(session.vars.frame(frame));
                let answer = read::at_frame(&mut session.client, frame, |client| {
                    read::evaluate(client, watches, expression)
                });
                match answer {
                    Ok(Ok(item)) => item,
                    Ok(Err(text)) => return Err(text),
                    Err(error) => return Err(self.fail(error)),
                }
            }
            Plan::ArrayItem {
                array,
                element,
                index,
            } => {
                let answer = read::at_frame(&mut session.client, frame, |client| {
                    read::array_item(client, &array, &element, index)
                });
                match answer {
                    Ok(Ok(item)) => item,
                    Ok(Err(text)) => return Err(text),
                    Err(error) => return Err(self.fail(error)),
                }
            }
        };
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        Ok(evaluate_json(&mut session.vars, frame, item, hover))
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
        data_members: Vec::new(),
    }
}

// A hover shows the children of a value as a tree and asks for them at once, with no click. For
// an object that is `GET-CLASS-INFO`, and for an array property it is `GET-ARRAY`: each runs the
// getter of a property. So a hover opens only what cannot be a property: the items of an array
// variable, a buffer and a dataset. Anything else, and every item of kind property, gets no
// reference (the class or the extent is in its value).
fn hover_opens(item: &Item) -> bool {
    match &item.expand {
        Expand::None | Expand::Buffer(_) | Expand::Dataset(_) => true,
        // A handle's attributes are asked with `display`, which a hover does not need.
        Expand::Handle(_) | Expand::Refused(_) => false,
        Expand::Array { .. } => item.kind == "data",
        Expand::Object { .. } => false,
    }
}

fn evaluate_json(handles: &mut Handles, frame: usize, mut item: Item, hover: bool) -> Value {
    if hover && !hover_opens(&item) {
        item.expand = Expand::None;
    }
    let shown = item.to_json(handles, frame);
    let mut out = json!({
        "result": shown["value"],
        "type": shown["type"],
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
    if rest > 0 && window.marks_the_rest {
        variables.push(json!({
            "name": "…",
            "value": format!("{rest} more: ask with start and count"),
            "variablesReference": 0,
        }));
    }
    json!({"variables": variables})
}
