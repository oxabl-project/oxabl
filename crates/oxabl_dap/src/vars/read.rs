//! The questions to the AVM that the variables of a frame need, and the items that its answers
//! make. The client asks about the selected frame, so a caller selects the frame first
//! (`Client::select_frame`).

use std::collections::BTreeSet;

use oxabl_debug::{Client, NamedKind, SessionError, TcpLink, Value, Variable, Watchpoint};

use super::expr;
use super::item::{Element, Expand, Item};

/// How many different expressions a session may watch. The AVM has no command that removes a
/// watch, and a watch is read again at every `show watch`, so the number is bounded.
pub const WATCHES_MAX: usize = 64;

/// The expressions that this session has handed to `watch`.
#[derive(Debug, Default)]
pub struct Watches {
    seen: BTreeSet<String>,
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
}

const OBJECT_ROOT: &str = "Progress.Lang.Object";

// In the frame of a method, `list variables` gives the locals, then the members of
// `THIS-OBJECT` from the root class down. The root class is the first of them: its two
// properties (observed on 12.8.9, always the first rows of the members) mark where they begin.
fn members_start(rows: &[Variable]) -> Option<usize> {
    rows.iter().position(|row| {
        row.name == "Next-Sibling"
            && row.type_name == OBJECT_ROOT
            && row.class.as_deref() == Some(OBJECT_ROOT)
    })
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
    // The two properties of the root class are links between objects and are not shown.
    let members = rows[start..]
        .iter()
        .filter(|row| !matches!(row.name.as_str(), "Next-Sibling" | "Prev-Sibling"))
        .map(|row| Item::from_variable(row, "THIS-OBJECT:"))
        .collect();
    (locals, members)
}

// The entries of a list of buffers, temp-tables or datasets. A buffer's own kind is its text
// (`IMPLICIT TEMP-TABLE`, with the blank the AVM leaves after it taken off).
fn named_items(
    rows: Vec<NamedKind>,
    what: Option<&str>,
    expand: fn(String) -> Expand,
) -> Vec<Item> {
    rows.into_iter()
        .map(|row| {
            let shown = what.unwrap_or_else(|| row.kind.trim());
            Item::named(&row.name, shown, expand(row.name.clone()))
        })
        .collect()
}

/// The lists of the selected frame.
///
/// # Errors
///
/// A `SessionError` of the first question that failed.
pub fn fetch_scopes(client: &mut Client<TcpLink>) -> Result<Scopes, SessionError> {
    let parameters = client
        .parameters()?
        .iter()
        .map(Item::from_parameter)
        .collect();
    let (locals, this_object) = split_variables(&client.variables()?);
    let buffers = named_items(client.buffers()?, None, Expand::Buffer);
    let temp_tables = named_items(client.temp_tables()?, Some("TEMP-TABLE"), Expand::Buffer);
    let datasets = named_items(client.datasets()?, Some("DATASET"), Expand::Dataset);
    Ok(Scopes {
        parameters,
        locals,
        this_object,
        buffers,
        temp_tables,
        datasets,
    })
}

// What the AVM says when it cannot answer a question about a value (a name that is not an
// object, an array that is not in scope) shows in the view, as `vscode-abl` shows it.
fn error_children(text: String) -> Children {
    let mut item = Item::named("error", &text, Expand::None);
    item.kind = "data";
    Children {
        items: vec![item],
        total: 1,
    }
}

/// The children of a node that expands, from `start`, at most `limit` of them.
///
/// # Errors
///
/// A `SessionError` that ends the call (the session is closed, or the AVM did not answer). An
/// error text of the AVM about the value is an item named `error`.
pub fn children(
    client: &mut Client<TcpLink>,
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
        Err(SessionError::Avm { text, .. }) => Ok(error_children(text)),
        other => other,
    }
}

fn fields(
    client: &mut Client<TcpLink>,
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
    })
}

fn array(
    client: &mut Client<TcpLink>,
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
    })
}

fn object(
    client: &mut Client<TcpLink>,
    expression: &str,
    depth: u32,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let info = client.class_info(expression, (depth > 0).then_some(depth))?;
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
    })
}

// The attributes of a dataset that the AVM reads through a watch (its buffers cannot be listed:
// observed on 12.8.9, `GET-BUFFER-HANDLE(n)` gives no value).
const DATASET_ATTRIBUTES: [&str; 2] = ["NUM-BUFFERS", "NUM-RELATIONS"];

fn dataset(
    client: &mut Client<TcpLink>,
    watches: &mut Watches,
    name: &str,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let mut items = Vec::new();
    for attribute in DATASET_ATTRIBUTES.iter().skip(start).take(limit) {
        let expression = format!("{name}:{attribute}");
        let item = match watch(client, watches, &expression)? {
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
fn watch(
    client: &mut Client<TcpLink>,
    watches: &mut Watches,
    expression: &str,
) -> Result<Result<Watchpoint, String>, SessionError> {
    let rows = if watches.seen.contains(expression) {
        client.watchpoints()?
    } else if watches.seen.len() >= WATCHES_MAX {
        return Ok(Err(format!(
            "this session already watches {WATCHES_MAX} different expressions, and the AVM cannot remove a watch"
        )));
    } else {
        let rows = match client.watch(expression) {
            Err(SessionError::Avm { text, .. }) => return Ok(Err(text)),
            other => other?,
        };
        watches.seen.insert(expression.to_string());
        rows
    };
    // A newer row is the one that holds the value now.
    let row = rows
        .into_iter()
        .rev()
        .find(|row| row.expression == expression);
    Ok(row.ok_or_else(|| format!("the AVM did not list {expression}")))
}

// A name that `list parameters` or `list variables` knows, so a hover over a variable needs no
// watch.
fn find_name(client: &mut Client<TcpLink>, name: &str) -> Result<Option<Item>, SessionError> {
    let parameters = client.parameters()?;
    if let Some(parameter) = parameters
        .iter()
        .find(|parameter| parameter.name.eq_ignore_ascii_case(name))
    {
        return Ok(Some(Item::from_parameter(parameter)));
    }
    let variables = client.variables()?;
    Ok(variables
        .iter()
        .find(|variable| variable.name.eq_ignore_ascii_case(name))
        .map(|variable| Item::from_variable(variable, "")))
}

/// The value of a reference in the selected frame. The expression has passed
/// `expr::validate`: the inner `Err` is the reason that there is no value.
///
/// # Errors
///
/// A `SessionError` that ends the call.
pub fn evaluate(
    client: &mut Client<TcpLink>,
    watches: &mut Watches,
    expression: &str,
) -> Result<Result<Item, String>, SessionError> {
    assert!(expr::validate(expression).is_ok());
    if expr::is_plain_name(expression) {
        if let Some(item) = find_name(client, expression)? {
            return Ok(Ok(item));
        }
    }
    let row = match watch(client, watches, expression)? {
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
    use oxabl_debug::{Access, MemberKind};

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

    #[test]
    fn the_members_of_this_object_start_at_the_root_class() {
        let rows = vec![
            row("cOut", "CHARACTER", None, MemberKind::Variable),
            row(
                "Next-Sibling",
                OBJECT_ROOT,
                Some(OBJECT_ROOT),
                MemberKind::Property,
            ),
            row(
                "Prev-Sibling",
                OBJECT_ROOT,
                Some(OBJECT_ROOT),
                MemberKind::Property,
            ),
            row("Memo", "CHARACTER", None, MemberKind::Property),
        ];
        let (locals, members) = split_variables(&rows);
        assert_eq!(locals.len(), 1);
        assert_eq!(locals[0].name, "cOut");
        assert_eq!(members.len(), 1);
        assert_eq!(members[0].expr, "THIS-OBJECT:Memo");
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
}
