//! The questions to the AVM that the variables of a frame need, and the items that its answers
//! make. The client asks about the selected frame, so a caller selects the frame first
//! (`handlers::at_frame`).
//!
//! A hover or a watch must never run program code. `plan` decides what `evaluate` may send, from
//! the lists of the frame and from what the Variables view showed (`docs/design/debugger.md`,
//! "`evaluate`").

use std::collections::BTreeSet;

use oxabl_debug::{
    Client, Link, MemberKind, NamedKind, Parameter, SessionError, State, Value, Variable,
    Watchpoint,
};

use super::Handles;
use super::expr::{self, Reference, base_name};
use super::item::{Element, Expand, Item};

/// How many different expressions that `evaluate` hands to `watch` in a session. The AVM has no
/// command that removes a watch, and it reads every watch again at every `show watch`, so the
/// number is bounded.
pub const WATCHES_MAX: usize = 64;

/// How many watches the attributes of datasets may take, besides those of `evaluate`: opening a
/// dataset takes two (`NUM-BUFFERS` and `NUM-RELATIONS`).
pub const DATASET_WATCHES_MAX: usize = 16;

/// The expressions that this session has handed to `watch`.
#[derive(Debug, Default)]
pub struct Watches {
    seen: BTreeSet<String>,
    datasets: BTreeSet<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Budget {
    Evaluate,
    Dataset,
}

impl Watches {
    fn has(&self, expression: &str) -> bool {
        self.seen.contains(expression) || self.datasets.contains(expression)
    }

    // The set and the limit that a watch of this budget counts against.
    fn account(&mut self, budget: Budget) -> (&mut BTreeSet<String>, usize) {
        match budget {
            Budget::Evaluate => (&mut self.seen, WATCHES_MAX),
            Budget::Dataset => (&mut self.datasets, DATASET_WATCHES_MAX),
        }
    }
}

/// What the AVM lists for one frame. A stop reads it once for each frame that the editor asks
/// about: the lists give the scopes, and they say what `evaluate` may read.
#[derive(Debug, Clone, Default)]
pub struct FrameData {
    pub parameters: Vec<Parameter>,
    pub variables: Vec<Variable>,
    pub buffers: Vec<NamedKind>,
    pub temp_tables: Vec<NamedKind>,
    pub datasets: Vec<NamedKind>,
}

/// The lists that make the scopes of one frame.
#[derive(Debug, Default)]
pub struct Scopes {
    pub parameters: Vec<Item>,
    pub locals: Vec<Item>,
    pub this_object: Vec<Item>,
    pub buffers: Vec<Item>,
    pub temp_tables: Vec<Item>,
    pub datasets: Vec<Item>,
}

/// A page of children and how many the node has.
#[derive(Debug, Default)]
pub struct Children {
    pub items: Vec<Item>,
    pub total: usize,
    /// The paths of the children that are data members and not properties: reading one of them
    /// runs no code.
    pub data_members: Vec<String>,
}

const OBJECT_ROOT: &str = "Progress.Lang.Object";

// In the frame of a method, `list variables` gives the locals, then the members of
// `THIS-OBJECT` from the root class down. The root class is the first of them: its two
// properties (observed on 12.8.9, always the first rows of the members, in a method, a
// constructor and a static method) mark where they begin.
fn members_start(rows: &[Variable]) -> Option<usize> {
    rows.iter().position(|row| {
        row.name == "Next-Sibling"
            && row.type_name == OBJECT_ROOT
            && row.class.as_deref() == Some(OBJECT_ROOT)
    })
}

// The two properties of the root class are links between objects and are not shown.
fn is_root_link(row: &Variable) -> bool {
    matches!(row.name.as_str(), "Next-Sibling" | "Prev-Sibling")
}

fn split_variables(rows: &[Variable]) -> (Vec<Item>, Vec<Item>) {
    let Some(start) = members_start(rows) else {
        return (
            rows.iter()
                .map(|row| Item::from_variable(row, ""))
                .collect(),
            Vec::new(),
        );
    };
    let locals = rows[..start]
        .iter()
        .map(|row| Item::from_variable(row, ""))
        .collect();
    let members = rows[start..]
        .iter()
        .filter(|row| !is_root_link(row))
        .map(|row| Item::from_variable(row, "THIS-OBJECT:"))
        .collect();
    (locals, members)
}

// The entries of a list of buffers, temp-tables or datasets. A buffer's own kind is its text
// (`IMPLICIT TEMP-TABLE`, with the blank the AVM leaves after it taken off).
fn named_items(rows: &[NamedKind], what: Option<&str>, expand: fn(String) -> Expand) -> Vec<Item> {
    rows.iter()
        .map(|row| {
            let shown = what.unwrap_or_else(|| row.kind.trim());
            Item::named(&row.name, shown, expand(row.name.clone()))
        })
        .collect()
}

impl FrameData {
    /// The scopes of the frame.
    #[must_use]
    pub fn scopes(&self) -> Scopes {
        let (locals, this_object) = split_variables(&self.variables);
        Scopes {
            parameters: self.parameters.iter().map(Item::from_parameter).collect(),
            locals,
            this_object,
            buffers: named_items(&self.buffers, None, Expand::Buffer),
            temp_tables: named_items(&self.temp_tables, Some("TEMP-TABLE"), Expand::Buffer),
            datasets: named_items(&self.datasets, Some("DATASET"), Expand::Dataset),
        }
    }

    /// The paths of the members of `THIS-OBJECT` that are variables and not properties.
    #[must_use]
    pub fn this_object_data_members(&self) -> Vec<String> {
        let Some(start) = members_start(&self.variables) else {
            return Vec::new();
        };
        self.variables[start..]
            .iter()
            .filter(|row| row.kind == MemberKind::Variable)
            .map(|row| format!("THIS-OBJECT:{}", row.name))
            .collect()
    }

    fn parameter(&self, name: &str) -> Option<&Parameter> {
        self.parameters
            .iter()
            .find(|parameter| parameter.name.eq_ignore_ascii_case(name))
    }

    fn variable(&self, name: &str) -> Option<&Variable> {
        self.variables
            .iter()
            .find(|variable| variable.name.eq_ignore_ascii_case(name))
    }

    fn is_buffer(&self, name: &str) -> bool {
        let named = |rows: &[NamedKind]| rows.iter().any(|row| row.name.eq_ignore_ascii_case(name));
        named(&self.buffers)
            || named(&self.temp_tables)
            || self.parameter(name).is_some_and(|parameter| {
                Item::from_parameter(parameter).expand == Expand::Buffer(parameter.name.clone())
            })
    }

    fn is_dataset(&self, name: &str) -> bool {
        self.datasets
            .iter()
            .any(|row| row.name.eq_ignore_ascii_case(name))
            || self.parameter(name).is_some_and(|parameter| {
                Item::from_parameter(parameter).expand == Expand::Dataset(parameter.name.clone())
            })
    }
}

/// Runs a question about a frame: selects the frame, asks, and selects the newest frame again,
/// so that the AVM is as the stop left it. The newest frame needs no move.
///
/// A move can fail after some of its steps: the AVM then sits on a frame that is neither the one
/// asked for nor the newest. The call goes back to the newest frame whatever happened, and when
/// it cannot, it ends the session (`Client::abandon`): every later answer would be about another
/// frame than the one that the editor named.
///
/// # Errors
///
/// The error of the move, of the question, or of the move back (in that order).
pub fn at_frame<L: Link, T>(
    client: &mut Client<L>,
    frame: usize,
    ask: impl FnOnce(&mut Client<L>) -> Result<T, SessionError>,
) -> Result<T, SessionError> {
    if frame == 0 {
        return ask(client);
    }
    let answer = match client.select_frame(frame) {
        Ok(()) => ask(client),
        Err(error) => Err(error),
    };
    match client.select_frame(0) {
        Ok(()) => answer,
        Err(error) => {
            client.abandon();
            Err(answer.err().unwrap_or(error))
        }
    }
}

/// The lists of the selected frame.
///
/// # Errors
///
/// A `SessionError` of the first question that failed.
pub fn fetch_frame<L: Link>(client: &mut Client<L>) -> Result<FrameData, SessionError> {
    Ok(FrameData {
        parameters: client.parameters()?,
        variables: client.variables()?,
        buffers: client.buffers()?,
        temp_tables: client.temp_tables()?,
        datasets: client.datasets()?,
    })
}

// The text of an error frame about a value (a name that is not an object, an array that is not
// in scope). Only while the session is stopped and in step: an error that ended the session is
// the session's error, and the caller ends the program.
fn avm_text<L: Link>(client: &Client<L>, error: SessionError) -> Result<String, SessionError> {
    match error {
        SessionError::Avm { text, .. } if client.state() == State::Stopped => Ok(text),
        other => Err(other),
    }
}

// What the AVM says when it cannot answer a question about a value shows in the view, as
// `vscode-abl` shows it.
fn error_children(text: String) -> Children {
    let mut item = Item::named("error", &text, Expand::None);
    item.kind = "data";
    Children {
        items: vec![item],
        total: 1,
        data_members: Vec::new(),
    }
}

/// The children of a node that expands, from `start`, at most `limit` of them.
///
/// # Errors
///
/// A `SessionError` that ends the call (the session is closed, or the AVM did not answer). An
/// error text of the AVM about the value is an item named `error`.
pub fn children<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    expand: &Expand,
    window: (usize, usize),
) -> Result<Children, SessionError> {
    let (start, limit) = window;
    let found = match expand {
        Expand::None => Ok(Children::default()),
        Expand::Buffer(name) => fields(client, name, start, limit),
        Expand::Array { expr, element, .. } => array(client, expr, element, start, limit),
        Expand::Object { expr, depth } => object(client, expr, *depth, start, limit),
        Expand::Dataset(name) => dataset(client, watches, name, start, limit),
    };
    match found {
        Err(error) => avm_text(client, error).map(error_children),
        ok => ok,
    }
}

fn fields<L: Link>(
    client: &mut Client<L>,
    buffer: &str,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let rows = client.fields(buffer)?;
    let items = rows
        .iter()
        .skip(start)
        .take(limit)
        .map(|field| Item::from_field(field, buffer))
        .collect();
    Ok(Children {
        items,
        total: rows.len(),
        data_members: Vec::new(),
    })
}

fn array<L: Link>(
    client: &mut Client<L>,
    expression: &str,
    element: &Element,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let rows = client.array(expression)?;
    let items = rows
        .iter()
        .skip(start)
        .take(limit)
        .map(|row| Item::from_array_item(row, expression, element))
        .collect();
    Ok(Children {
        items,
        total: rows.len(),
        data_members: Vec::new(),
    })
}

fn object<L: Link>(
    client: &mut Client<L>,
    expression: &str,
    depth: u32,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let info = client.class_info(expression, (depth > 0).then_some(depth))?;
    let data_members = info
        .members
        .iter()
        .filter(|member| member.kind == MemberKind::Variable)
        .map(|member| format!("{expression}:{}", member.name))
        .collect();
    let mut items: Vec<Item> = info
        .members
        .iter()
        .map(|member| Item::from_member(member, expression))
        .collect();
    if let Some(base) = &info.base {
        items.push(Item::base_class(base, expression, depth));
    }
    let total = items.len();
    Ok(Children {
        items: items.into_iter().skip(start).take(limit).collect(),
        total,
        data_members,
    })
}

// The attributes of a dataset that the AVM reads through a watch (its buffers cannot be listed:
// observed on 12.8.9, `GET-BUFFER-HANDLE(n)` gives no value).
const DATASET_ATTRIBUTES: [&str; 2] = ["NUM-BUFFERS", "NUM-RELATIONS"];

fn dataset<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    name: &str,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let mut items = Vec::new();
    for attribute in DATASET_ATTRIBUTES.iter().skip(start).take(limit) {
        let expression = format!("{name}:{attribute}");
        let item = match watch(client, watches, &expression, Budget::Dataset)? {
            Ok(row) if !is_unavailable(&row.value) => {
                let mut item = Item::typed(attribute, expression, &row.type_name, None, &row.value);
                item.read_only = true;
                item
            }
            Ok(_) => Item::named(attribute, "not available", Expand::None),
            Err(text) => Item::named(attribute, &text, Expand::None),
        };
        items.push(item);
    }
    Ok(Children {
        items,
        total: DATASET_ATTRIBUTES.len(),
        data_members: Vec::new(),
    })
}

/// `** Unavailable **` (with the blanks as the AVM puts them, or without).
fn is_unavailable(value: &Value) -> bool {
    match value {
        Value::Bare(text) => text.trim_matches(['*', ' ']) == "Unavailable",
        _ => false,
    }
}

// The row of the watch list for an expression. The expression is handed to `watch` once for the
// session. A watch that the AVM or the bound refuses is a text, not an error of the session.
fn watch<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    expression: &str,
    budget: Budget,
) -> Result<Result<Watchpoint, String>, SessionError> {
    let rows = if watches.has(expression) {
        client.watchpoints()?
    } else {
        let (seen, limit) = watches.account(budget);
        if seen.len() >= limit {
            return Ok(Err(format!(
                "this session already watches {limit} different expressions, and the AVM cannot remove a watch"
            )));
        }
        let rows = match client.watch(expression) {
            Err(error) => return avm_text(client, error).map(Err),
            Ok(rows) => rows,
        };
        let (seen, _) = watches.account(budget);
        seen.insert(expression.to_string());
        rows
    };
    // A newer row is the one that holds the value now.
    let row = rows
        .into_iter()
        .rev()
        .find(|row| row.expression == expression);
    Ok(row.ok_or_else(|| format!("the AVM did not list {expression}")))
}

/// What `evaluate` does with an expression, decided from the lists of the frame.
#[derive(Debug)]
pub enum Plan {
    /// The lists answer: no question is needed.
    Answer(Box<Item>),
    /// The AVM reads it as a watch, and the form is one that the observations show runs no code.
    Watch,
    /// The reason that the adapter does not send it.
    Refuse(String),
}

// The attributes of a handle that the adapter reads. A method with no parentheses, or an unknown
// name, gives `UNKNOWN` and runs nothing (observed on 12.8.9), and these attributes give their
// value. The list is short on purpose: any other member is refused.
const HANDLE_ATTRIBUTES: [&str; 16] = [
    "AVAILABLE",
    "CURRENT-RESULT-ROW",
    "DBNAME",
    "FILE-NAME",
    "INTERNAL-ENTRIES",
    "NAME",
    "NUM-FIELDS",
    "NUM-RESULTS",
    "PERSISTENT",
    "PRIVATE-DATA",
    "QUERY-OFF-END",
    "RECID",
    "RECORD-LENGTH",
    "ROWID",
    "TABLE",
    "TYPE",
];

// The attributes of a dataset name that the AVM reads (observed on 12.8.9).
const DATASET_READ_ATTRIBUTES: [&str; 5] = [
    "ERROR",
    "NAME",
    "NUM-BUFFERS",
    "NUM-RELATIONS",
    "NUM-TOP-BUFFERS",
];

fn is_one_of(list: &[&str], name: &str) -> bool {
    list.iter().any(|entry| entry.eq_ignore_ascii_case(name))
}

fn not_in_frame(name: &str) -> Plan {
    Plan::Refuse(format!(
        "{name} is not a variable, parameter, buffer, temp-table or dataset of this frame"
    ))
}

/// Decides what to do with a valid expression (`expr::validate` passed it) in a frame.
///
/// The AVM reads a watch in the program and again at every `show watch`. Observed on 12.8.9: it
/// runs the getter of a property (`oHolder:Hits` ran its `GET` block at each read), and the
/// static constructor and the static getters of a class that a path such as `Pkg.Stat:Prop`
/// names. It runs no method that has no parentheses, and no keyword or function. So a watch is
/// sent only for a name of the frame, an item of an array, a field of a buffer of the frame, an
/// attribute of a handle or a dataset of the frame, and a path of members that the Variables view
/// showed as variables of their classes (a variable cannot run code, and the AVM does not say
/// which member is a property unless it lists the class, which reads every property of it).
#[must_use]
pub fn plan(data: &FrameData, handles: &Handles, frame: usize, expression: &str) -> Plan {
    match expr::classify(expression) {
        Reference::Name { name, indexed } => plan_name(data, name, indexed),
        Reference::Field { buffer } => {
            if data.is_buffer(buffer) {
                Plan::Watch
            } else {
                Plan::Refuse(format!(
                    "{buffer} is not a buffer or temp-table of this frame"
                ))
            }
        }
        Reference::Members { parts } => plan_members(data, handles, frame, &parts),
        Reference::Qualified => Plan::Refuse(
            "a qualified name or a class path is not read: it can load a class and run its \
             static code"
                .to_string(),
        ),
    }
}

fn plan_name(data: &FrameData, name: &str, indexed: bool) -> Plan {
    if indexed {
        // An item of an array that is a variable or a parameter. An array property would run its
        // getter.
        let array = match (data.variable(name), data.parameter(name)) {
            (Some(variable), _) => variable.kind == MemberKind::Variable && variable.extent != 0,
            (None, Some(parameter)) => parameter.extent != 0,
            (None, None) => return not_in_frame(name),
        };
        return if array {
            Plan::Watch
        } else {
            Plan::Refuse(format!(
                "{name} is not an array variable, so its items are not read"
            ))
        };
    }
    // A name that the lists show is answered from them, as the scopes show it: the value is the
    // one that the AVM listed when the frame was read.
    if let Some(parameter) = data.parameter(name) {
        return Plan::Answer(Box::new(Item::from_parameter(parameter)));
    }
    if let Some(variable) = data.variable(name) {
        return Plan::Answer(Box::new(Item::from_variable(variable, "")));
    }
    let table = |rows: &[NamedKind], what: Option<&str>, expand: fn(String) -> Expand| {
        rows.iter()
            .find(|row| row.name.eq_ignore_ascii_case(name))
            .map(|row| {
                let shown = what.unwrap_or_else(|| row.kind.trim());
                Plan::Answer(Box::new(Item::named(
                    &row.name,
                    shown,
                    expand(row.name.clone()),
                )))
            })
    };
    table(&data.buffers, None, Expand::Buffer)
        .or_else(|| table(&data.temp_tables, Some("TEMP-TABLE"), Expand::Buffer))
        .or_else(|| table(&data.datasets, Some("DATASET"), Expand::Dataset))
        .unwrap_or_else(|| not_in_frame(name))
}

fn plan_members(data: &FrameData, handles: &Handles, frame: usize, parts: &[&str]) -> Plan {
    let root_part = parts.first().copied().unwrap_or("");
    let root = base_name(root_part);
    let refuse_unknown = |path: &str| {
        Plan::Refuse(format!(
            "{path} is not known to be a variable of its class: expand its object in the \
             Variables view first (a property can run its code when it is read)"
        ))
    };
    let this_object = root.eq_ignore_ascii_case("THIS-OBJECT");
    // A handle or a dataset takes one attribute.
    let one_member = parts.len() == 2 && !root_part.contains('[') && !parts[1].contains('[');
    if !this_object {
        if let Some(variable) = data.variable(root) {
            if variable.type_name.eq_ignore_ascii_case("HANDLE") {
                return plan_attribute(one_member, parts, "a handle", &HANDLE_ATTRIBUTES);
            }
        } else if let Some(parameter) = data.parameter(root) {
            if parameter.type_name.eq_ignore_ascii_case("HANDLE") {
                return plan_attribute(one_member, parts, "a handle", &HANDLE_ATTRIBUTES);
            }
        }
        if data.is_dataset(root) {
            return plan_attribute(one_member, parts, "a dataset", &DATASET_READ_ATTRIBUTES);
        }
        let is_object = match (data.variable(root), data.parameter(root)) {
            // A property that holds the object runs its getter on the way.
            (Some(variable), _) => {
                variable.kind == MemberKind::Variable
                    && (variable.class.is_some() || variable.type_name == OBJECT_ROOT)
            }
            (None, Some(parameter)) => parameter.type_name == OBJECT_ROOT,
            (None, None) => return not_in_frame(root),
        };
        if !is_object {
            return Plan::Refuse(format!(
                "{root} is not an object, a handle or a dataset, so it has no members to read"
            ));
        }
    }
    // Every member of the path must be a data member that the view showed.
    let mut path = root_part.to_string();
    for part in &parts[1..] {
        let member = format!("{path}:{}", base_name(part));
        if !handles.is_data_member(frame, &member) {
            return refuse_unknown(&member);
        }
        path = format!("{path}:{part}");
    }
    Plan::Watch
}

fn plan_attribute(one_member: bool, parts: &[&str], what: &str, allowed: &[&str]) -> Plan {
    match parts {
        [_, member] if one_member && is_one_of(allowed, member) => Plan::Watch,
        [_, member, ..] => Plan::Refuse(format!(
            "{member} is not an attribute that the adapter reads from {what}: a member of {what} \
             can be a method"
        )),
        _ => Plan::Refuse(format!("only one attribute of {what} is read")),
    }
}

/// The value of an expression that `plan` said to watch, in the selected frame.
///
/// # Errors
///
/// A `SessionError` that ends the call; the inner `Err` is the reason that there is no value.
pub fn evaluate<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    expression: &str,
) -> Result<Result<Item, String>, SessionError> {
    let row = match watch(client, watches, expression, Budget::Evaluate)? {
        Ok(row) => row,
        Err(text) => return Ok(Err(text)),
    };
    if is_unavailable(&row.value) {
        return Ok(Err(format!("{expression} has no value in this frame")));
    }
    Ok(Ok(Item::typed(
        expression,
        expression.to_string(),
        &row.type_name,
        None,
        &row.value,
    )))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    use oxabl_debug::{Access, BreakpointRequest, Event, MemberKind, Resume};

    use super::super::scripted;

    fn row(name: &str, ty: &str, class: Option<&str>, kind: MemberKind) -> Variable {
        Variable {
            name: name.into(),
            type_name: ty.into(),
            class: class.map(str::to_string),
            kind,
            extent: 0,
            access: Access::ReadWrite,
            value: Value::Bare("0".into()),
        }
    }

    fn root_links() -> [Variable; 2] {
        ["Next-Sibling", "Prev-Sibling"]
            .map(|name| row(name, OBJECT_ROOT, Some(OBJECT_ROOT), MemberKind::Property))
    }

    #[test]
    fn the_members_of_this_object_start_at_the_root_class() {
        let [next, prev] = root_links();
        let rows = vec![
            row("cOut", "CHARACTER", None, MemberKind::Variable),
            next,
            prev,
            row("Memo", "CHARACTER", None, MemberKind::Property),
        ];
        let (locals, members) = split_variables(&rows);
        assert_eq!(locals.len(), 1);
        assert_eq!(locals[0].name, "cOut");
        assert_eq!(members.len(), 1);
        assert_eq!(members[0].expr, "THIS-OBJECT:Memo");
    }

    // The rows of `list variables` in a static method of a class that has no base class, as
    // 12.8.9 gave them: the local, the two links of the root class, a static property and a
    // static variable.
    #[test]
    fn a_static_method_and_a_constructor_split_at_the_marker_too() {
        let [next, prev] = root_links();
        let rows = vec![
            row("iLoc", "INTEGER", None, MemberKind::Variable),
            next,
            prev,
            row("Prop", "INTEGER", None, MemberKind::Property),
            row("iStat", "INTEGER", None, MemberKind::Variable),
        ];
        let (locals, members) = split_variables(&rows);
        assert_eq!(locals.len(), 1);
        assert_eq!(
            members
                .iter()
                .map(|item| item.name.as_str())
                .collect::<Vec<_>>(),
            ["Prop", "iStat"]
        );
        let data = FrameData {
            variables: rows,
            ..FrameData::default()
        };
        assert_eq!(data.this_object_data_members(), ["THIS-OBJECT:iStat"]);
    }

    #[test]
    fn a_frame_that_is_not_a_method_has_locals_only() {
        let rows = vec![row("iCount", "INTEGER", None, MemberKind::Variable)];
        let (locals, members) = split_variables(&rows);
        assert_eq!(locals.len(), 1);
        assert!(members.is_empty());
    }

    #[test]
    fn a_local_with_the_name_of_a_root_property_of_another_type_is_not_the_marker() {
        let rows = vec![row("Next-Sibling", "CHARACTER", None, MemberKind::Variable)];
        assert_eq!(members_start(&rows), None);
    }

    #[test]
    fn the_unavailable_marker_has_two_spellings() {
        assert!(is_unavailable(&Value::Bare("** Unavailable **".into())));
        assert!(is_unavailable(&Value::Bare("**Unavailable**".into())));
        assert!(!is_unavailable(&Value::Text("** Unavailable **".into())));
        assert!(!is_unavailable(&Value::Unknown));
    }

    fn frame_with(variables: Vec<Variable>) -> FrameData {
        FrameData {
            variables,
            datasets: vec![NamedKind {
                name: "dsOrder".into(),
                kind: "DATASET".into(),
            }],
            temp_tables: vec![NamedKind {
                name: "ttOrder".into(),
                kind: "TEMP-TABLE".into(),
            }],
            ..FrameData::default()
        }
    }

    fn is_watch(plan: &Plan) -> bool {
        matches!(plan, Plan::Watch)
    }

    fn refusal(plan: Plan) -> String {
        match plan {
            Plan::Refuse(text) => text,
            other => panic!("not refused: {other:?}"),
        }
    }

    #[test]
    fn a_watch_is_sent_only_for_a_root_that_the_frame_lists() {
        let mut array = row("aInt", "INTEGER", None, MemberKind::Variable);
        array.extent = 3;
        let data = frame_with(vec![
            array,
            row("iCount", "INTEGER", None, MemberKind::Variable),
            row("hQuery", "HANDLE", None, MemberKind::Variable),
            row("oHolder", OBJECT_ROOT, Some("Holder"), MemberKind::Variable),
        ]);
        let handles = Handles::default();
        let check = |text: &str| plan(&data, &handles, 0, text);
        // A name the lists show is answered with no watch, and a name they do not show is not
        // sent either: a keyword, a procedure or a class name has no value.
        assert!(matches!(check("iCount"), Plan::Answer(_)));
        assert!(matches!(check("ttOrder"), Plan::Answer(_)));
        assert!(refusal(check("DEFINE")).contains("not a variable"));
        assert!(refusal(check("sub1")).contains("not a variable"));
        // An item of an array and a field of a buffer of the frame.
        assert!(is_watch(&check("aInt[2]")));
        assert!(refusal(check("iCount[2]")).contains("not an array"));
        assert!(refusal(check("noSuch[2]")).contains("not a variable"));
        assert!(is_watch(&check("ttOrder.ordNum")));
        assert!(refusal(check("DICTDB.field")).contains("not a buffer"));
        // A class path would load the class and run its static constructor.
        assert!(refusal(check("Pkg.Stat:Prop")).contains("static"));
        assert!(refusal(check("noSuch:Prop")).contains("not a variable"));
    }

    #[test]
    fn a_handle_gives_its_attributes_and_nothing_else() {
        let data = frame_with(vec![row("hQuery", "HANDLE", None, MemberKind::Variable)]);
        let handles = Handles::default();
        for attribute in ["NAME", "num-results", "AVAILABLE"] {
            assert!(
                is_watch(&plan(&data, &handles, 0, &format!("hQuery:{attribute}"))),
                "{attribute}"
            );
        }
        for member in ["GET-NEXT", "DELETE-ME", "BUFFER-RELEASE", "QUERY-CLOSE"] {
            let text = refusal(plan(&data, &handles, 0, &format!("hQuery:{member}")));
            assert!(text.contains("not an attribute"), "{member}: {text}");
        }
        assert!(!is_watch(&plan(&data, &handles, 0, "hQuery:NAME:Extra")));
    }

    #[test]
    fn a_dataset_gives_its_attributes_and_nothing_else() {
        let data = frame_with(Vec::new());
        let handles = Handles::default();
        assert!(is_watch(&plan(&data, &handles, 0, "dsOrder:NUM-BUFFERS")));
        let text = refusal(plan(&data, &handles, 0, "dsOrder:GET-BUFFER-HANDLE"));
        assert!(text.contains("not an attribute"), "{text}");
    }

    #[test]
    fn a_member_of_an_object_is_read_only_after_the_view_showed_it_as_a_variable() {
        let data = frame_with(vec![
            row("oHolder", OBJECT_ROOT, Some("Holder"), MemberKind::Variable),
            row("oProp", OBJECT_ROOT, Some("Holder"), MemberKind::Property),
        ]);
        let mut handles = Handles::default();
        let unknown = refusal(plan(&data, &handles, 0, "oHolder:Hits"));
        assert!(unknown.contains("expand its object"), "{unknown}");
        // A property of the object: the view lists it with kind `P`, so it is never noted.
        handles.note_data_member(0, "oHolder:Tag");
        assert!(is_watch(&plan(&data, &handles, 0, "oHolder:Tag")));
        assert!(is_watch(&plan(&data, &handles, 0, "OHOLDER:tag")));
        assert!(!is_watch(&plan(&data, &handles, 0, "oHolder:Hits")));
        // Each member of a path must be known, and the frame is part of the key.
        assert!(!is_watch(&plan(&data, &handles, 0, "oHolder:Inner:Memo")));
        handles.note_data_member(0, "oHolder:Inner");
        handles.note_data_member(0, "oHolder:Inner:Memo");
        assert!(is_watch(&plan(&data, &handles, 0, "oHolder:Inner:Memo")));
        assert!(!is_watch(&plan(&data, &handles, 1, "oHolder:Inner:Memo")));
        // The object that a property holds runs the getter on the way to its members.
        handles.note_data_member(0, "oProp:Tag");
        assert!(!is_watch(&plan(&data, &handles, 0, "oProp:Tag")));
    }

    #[test]
    fn the_members_of_this_object_are_known_from_the_list_of_the_frame() {
        let [next, prev] = root_links();
        let data = frame_with(vec![
            next,
            prev,
            row("Tag", "CHARACTER", None, MemberKind::Variable),
            row("Memo", "CHARACTER", None, MemberKind::Property),
        ]);
        let mut handles = Handles::default();
        for path in data.this_object_data_members() {
            handles.note_data_member(0, &path);
        }
        assert!(is_watch(&plan(&data, &handles, 0, "THIS-OBJECT:Tag")));
        assert!(!is_watch(&plan(&data, &handles, 0, "THIS-OBJECT:Memo")));
        // A property is shown from the list, as the scope shows it.
        assert!(matches!(plan(&data, &handles, 0, "Memo"), Plan::Answer(_)));
    }

    // The lists of a stopped session whose reply to a `break` is still due: the next error frame
    // closes the session, because the client cannot tell whose it is.
    fn stopped_with_a_break_reply_due() -> (Client<scripted::Script>, scripted::Script) {
        let (mut client, script) = scripted::stopped();
        assert!(client.resume(Resume::Continue).is_ok());
        let request = BreakpointRequest {
            path: "/work/a.p".into(),
            line: 30,
        };
        assert!(client.set_breakpoints(&[request]).is_ok());
        script.feed(&[
            "MSG_STATUS;\nStopped at 30 in a.p. (3061)\n",
            "MSG_ENTER;",
            &scripted::listing("a.p", 30),
        ]);
        let stop = client.wait_stop(Duration::from_secs(1));
        assert!(matches!(stop, Ok(Event::Stopped(_))), "{stop:?}");
        assert_eq!(client.state(), State::Stopped);
        (client, script)
    }

    #[test]
    fn an_error_frame_that_ends_the_session_is_not_a_child_of_the_view() {
        let (mut client, script) = stopped_with_a_break_reply_due();
        script.feed(&["MSG_ERROR;\nboom (1)\n"]);
        let found = children(
            &mut client,
            &mut Watches::default(),
            &Expand::Buffer("ttOrder".into()),
            (0, 10),
        );
        assert!(
            matches!(found, Err(SessionError::Avm { .. })),
            "the error belongs to the session, not to the value: {found:?}"
        );
        assert_eq!(client.state(), State::Closed);
    }

    #[test]
    fn an_error_frame_that_ends_the_session_is_not_the_text_of_a_watch() {
        let (mut client, script) = stopped_with_a_break_reply_due();
        script.feed(&["MSG_ERROR;\nboom (1)\n"]);
        let found = evaluate(&mut client, &mut Watches::default(), "iCount");
        assert!(
            matches!(found, Err(SessionError::Avm { .. })),
            "the error belongs to the session, not to the value: {found:?}"
        );
        assert_eq!(client.state(), State::Closed);
    }

    #[test]
    fn an_error_about_one_value_is_an_item_while_the_session_is_in_step() {
        let (mut client, script) = scripted::stopped();
        script.feed(&["MSG_FIELDS_ERR;nothing is an invalid buffer reference\n"]);
        let found = children(
            &mut client,
            &mut Watches::default(),
            &Expand::Buffer("nothing".into()),
            (0, 10),
        );
        let Ok(found) = found else {
            panic!("an error about a value is a child: {found:?}");
        };
        assert_eq!(found.items[0].name, "error");
        assert_eq!(client.state(), State::Stopped);
    }

    #[test]
    fn a_frame_is_asked_about_and_the_newest_is_selected_again() {
        let (mut client, script) = scripted::stopped();
        let listing = scripted::listing("a.p", 42);
        script.feed(&[&scripted::stack(0), &listing, &scripted::stack(1)]);
        script.feed(&[
            &scripted::stack(1),
            "MSG_LISTING;/work/a.p;a.p (LOCAL);/work/a.p;1;0;24",
        ]);
        script.feed(&[&scripted::stack(0)]);
        let answer = at_frame(&mut client, 1, |_| Ok(7));
        assert_eq!(answer.ok(), Some(7));
        assert_eq!(client.state(), State::Stopped);
        let sent = script.sent();
        assert_eq!(
            sent,
            [
                "show stack-ide",
                "up",
                "show stack-ide",
                "show stack-ide",
                "down",
                "show stack-ide"
            ]
        );
    }

    #[test]
    fn a_move_that_fails_half_way_is_undone_and_the_session_goes_on() {
        let (mut client, script) = scripted::stopped();
        let refused = "MSG_STATUS;\nAlready at the top call level. (3070)\n";
        // The first `up` works and the second is refused: the AVM stays on the caller.
        script.feed(&[&scripted::stack(0), &scripted::listing("a.p", 42), refused]);
        script.feed(&[&scripted::stack(1)]);
        // Back to the newest frame.
        script.feed(&[
            &scripted::stack(1),
            &scripted::listing("a.p", 24),
            &scripted::stack(0),
        ]);
        let asked = std::cell::Cell::new(false);
        let answer = at_frame(&mut client, 2, |_| {
            asked.set(true);
            Ok(())
        });
        assert!(answer.is_err());
        assert!(
            !asked.get(),
            "no question is asked about a frame that was not reached"
        );
        assert_eq!(client.state(), State::Stopped);
        assert_eq!(
            script.sent().last().map(String::as_str),
            Some("show stack-ide")
        );
        assert!(script.sent().contains(&"down".to_string()));
    }

    #[test]
    fn a_session_that_cannot_go_back_to_the_newest_frame_ends() {
        let (mut client, script) = scripted::stopped();
        let top = "MSG_STATUS;\nAlready at the top call level. (3070)\n";
        let bottom = "MSG_STATUS;\nAlready at the bottom call level. (3067)\n";
        script.feed(&[&scripted::stack(0), &scripted::listing("a.p", 42), top]);
        script.feed(&[&scripted::stack(1)]);
        // The way back is refused too: the AVM stays on the caller.
        script.feed(&[&scripted::stack(1), bottom, &scripted::stack(1)]);
        let answer = at_frame(&mut client, 2, |_| Ok(()));
        assert!(answer.is_err());
        assert_eq!(
            client.state(),
            State::Closed,
            "later answers would be about another frame than the one asked for"
        );
    }
}
