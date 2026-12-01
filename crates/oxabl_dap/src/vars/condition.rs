//! The values that a condition or a log message reads, from the AVM, with questions that run no
//! program code.
//!
//! **A condition never runs program code.** The AVM runs the getter of a property when it lists
//! the variables of a frame of a method, and for `watch`, `show watch` and `GET-CLASS-INFO`
//! (`docs/design/debugger.md`, "What a read runs"). So this scope asks only:
//!
//! - `list parameters` and `list variables`, and only in the frame of a procedure or a main
//!   block, where the list holds no object (a frame of a method gets no read at all);
//! - `list buffers` and `list temp-tables`, to know that a name is a buffer;
//! - `GET-FIELDS <buffer>` for `buffer.field`, which reads the current record;
//! - `GET-ARRAY <name>` for `name[n]` and `buffer.field[n]`, of a variable, a parameter or a
//!   field, never of a property.
//!
//! It never sends `watch`: the AVM keeps a watch for the session and reads it again in every
//! frame. A value that is not `INTEGER`, `INT64`, `DECIMAL`, `CHARACTER` or `LOGICAL` is not
//! read.

use std::collections::HashMap;

use oxabl_debug::{
    ArrayItem, Client, Field, Link, MemberKind, SessionError, StackFrame, State, Value,
};

use crate::rules::{Num, Reference, Scope, Val};
use crate::stops::is_procedure;

use super::read::FrameData;

/// The most buffers and arrays that one stop reads for one decision.
const READS_MAX: usize = 32;

pub struct FrameScope<'a, L: Link> {
    client: &'a mut Client<L>,
    // Why no value is read in this frame.
    blocked: Option<String>,
    data: FrameData,
    values_loaded: bool,
    tables_loaded: bool,
    fields: HashMap<String, Vec<Field>>,
    arrays: HashMap<String, Vec<ArrayItem>>,
    /// An error that ended the session: the caller must end the program.
    pub failure: Option<SessionError>,
}

impl<'a, L: Link> FrameScope<'a, L> {
    /// A scope that reads nothing: the decision has no value to read, or says why it cannot.
    pub fn closed(client: &'a mut Client<L>, why: &str) -> FrameScope<'a, L> {
        FrameScope::new(client, Some(why.to_string()))
    }

    /// The scope of the newest frame, which is the frame of a stop. A frame of a method is
    /// closed: listing it runs the getter of each property of its object.
    pub fn open(client: &'a mut Client<L>) -> FrameScope<'a, L> {
        let rows = client.stack();
        let rows = match rows {
            Ok(rows) => rows,
            Err(error) => {
                let mut scope = FrameScope::new(client, Some("the stack was not read".to_string()));
                scope.failure = Some(error);
                return scope;
            }
        };
        let why = blocked_reason(&rows);
        FrameScope::new(client, why)
    }

    fn new(client: &'a mut Client<L>, blocked: Option<String>) -> FrameScope<'a, L> {
        FrameScope {
            client,
            blocked,
            data: FrameData::default(),
            values_loaded: false,
            tables_loaded: false,
            fields: HashMap::new(),
            arrays: HashMap::new(),
            failure: None,
        }
    }

    // An answer of the AVM about one value is text for the person. Anything else ended the
    // session.
    fn lift<T>(&mut self, result: Result<T, SessionError>) -> Result<T, String> {
        match result {
            Ok(value) => Ok(value),
            Err(SessionError::Avm { text, .. }) if self.client.state() == State::Stopped => {
                Err(text)
            }
            Err(error) => {
                let text = error.to_string();
                self.failure = Some(error);
                Err(text)
            }
        }
    }

    fn load_values(&mut self) -> Result<(), String> {
        if self.values_loaded {
            return Ok(());
        }
        let parameters = self.client.parameters();
        self.data.parameters = self.lift(parameters)?;
        let variables = self.client.variables();
        self.data.variables = self.lift(variables)?;
        self.values_loaded = true;
        Ok(())
    }

    fn load_tables(&mut self) -> Result<(), String> {
        self.load_values()?;
        if self.tables_loaded {
            return Ok(());
        }
        let buffers = self.client.buffers();
        self.data.buffers = self.lift(buffers)?;
        let tables = self.client.temp_tables();
        self.data.temp_tables = self.lift(tables)?;
        self.tables_loaded = true;
        Ok(())
    }

    fn items(&mut self, expression: &str) -> Result<&[ArrayItem], String> {
        let key = expression.to_ascii_lowercase();
        if !self.arrays.contains_key(&key) {
            if self.arrays.len() >= READS_MAX {
                return Err("too many arrays are read for one stop".to_string());
            }
            let answer = self.client.array(expression);
            let items = self.lift(answer)?;
            self.arrays.insert(key.clone(), items);
        }
        Ok(self.arrays.get(&key).map_or(&[], Vec::as_slice))
    }

    fn read_name(&mut self, reference: &Reference) -> Result<Val, String> {
        self.load_values()?;
        let name = reference.name.as_str();
        // A parameter first, as `evaluate` does.
        let found = match self.data.parameter(name) {
            Some(parameter) => Some((
                parameter.name.clone(),
                parameter.type_name.clone(),
                parameter.extent,
                parameter.value.clone(),
            )),
            None => match self.data.variable(name) {
                Some(row) if row.kind == MemberKind::Property => {
                    return Err(format!("{name} is a property: its getter would run"));
                }
                Some(row) => Some((
                    row.name.clone(),
                    row.type_name.clone(),
                    row.extent,
                    row.value.clone(),
                )),
                None => None,
            },
        };
        let Some((row_name, type_name, extent, value)) = found else {
            return Err(format!(
                "{name} is not a variable or a parameter of the frame"
            ));
        };
        match (extent, reference.index) {
            (0, None) => to_val(&row_name, &type_name, &value),
            (0, Some(_)) => Err(format!("{row_name} is not an array")),
            (_, None) => Err(format!("{row_name} is an array: write {row_name}[n]")),
            (_, Some(index)) => self.item(&row_name, &type_name, extent, index),
        }
    }

    fn item(
        &mut self,
        array: &str,
        type_name: &str,
        extent: i32,
        index: u32,
    ) -> Result<Val, String> {
        if extent > 0 && i64::from(index) > i64::from(extent) {
            return Err(format!("{array} has {extent} items, not {index}"));
        }
        // Before the question: no run showed that `GET-ARRAY` of an array of objects runs no
        // code, and its items would not be read anyway.
        value_kind(array, type_name)?;
        let items = self.items(array)?;
        let row = items.iter().find(|row| row.index == index);
        match row {
            Some(row) => to_val(&format!("{array}[{index}]"), type_name, &row.value),
            None => Err(format!("{array} has no item {index} in this frame")),
        }
    }

    fn read_field(&mut self, reference: &Reference, field: &str) -> Result<Val, String> {
        self.load_tables()?;
        let buffer = reference.name.as_str();
        if !self.data.is_buffer(buffer) {
            return Err(format!(
                "{buffer} is not a buffer or temp-table of the frame"
            ));
        }
        let key = buffer.to_ascii_lowercase();
        if !self.fields.contains_key(&key) {
            if self.fields.len() >= READS_MAX {
                return Err("too many buffers are read for one stop".to_string());
            }
            let answer = self.client.fields(buffer);
            let rows = self.lift(answer)?;
            self.fields.insert(key.clone(), rows);
        }
        let row = self
            .fields
            .get(&key)
            .and_then(|rows| rows.iter().find(|row| row.name.eq_ignore_ascii_case(field)))
            .cloned();
        let Some(row) = row else {
            return Err(format!("{buffer} has no field {field}"));
        };
        let shown = format!("{buffer}.{}", row.name);
        if is_unavailable(&row.value) {
            return Err(format!("{buffer} has no current record"));
        }
        match (array_extent(&row.value), reference.index) {
            (None, None) => to_val(&shown, &row.type_name, &row.value),
            (None, Some(_)) => Err(format!("{shown} is not an array")),
            (Some(_), None) => Err(format!("{shown} is an array: write {shown}[n]")),
            (Some(extent), Some(index)) => self.item(&shown, &row.type_name, extent, index),
        }
    }
}

impl<L: Link> Scope for FrameScope<'_, L> {
    fn read(&mut self, reference: &Reference) -> Result<Val, String> {
        if let Some(why) = &self.blocked {
            return Err(format!("{reference} was not read: {why}"));
        }
        match &reference.field {
            None => self.read_name(reference),
            Some(field) => {
                let field = field.clone();
                self.read_field(reference, &field)
            }
        }
    }
}

// Why a stop gives no read: its newest frame is not known to be a procedure or a main block.
fn blocked_reason(rows: &[StackFrame]) -> Option<String> {
    let Some(row) = rows.iter().find(|row| row.current) else {
        return Some("the stack has no current frame".to_string());
    };
    if is_procedure(row) {
        None
    } else {
        Some(
            "the stop is in a method or in code that is not known to be a procedure: the AVM \
             runs the getter of each property when it lists such a frame"
                .to_string(),
        )
    }
}

fn is_unavailable(value: &Value) -> bool {
    matches!(value, Value::Bare(text) if text.trim_matches(['*', ' ']) == "Unavailable")
}

// `[3]` is the value of an array field.
fn array_extent(value: &Value) -> Option<i32> {
    let Value::Bare(text) = value else {
        return None;
    };
    text.strip_prefix('[')?
        .strip_suffix(']')?
        .trim()
        .parse()
        .ok()
}

// 0 for a number, 1 for text, 2 for a logical value. Any other type is not read.
fn value_kind(name: &str, type_name: &str) -> Result<u8, String> {
    match type_name.to_ascii_uppercase().as_str() {
        "INTEGER" | "INT64" | "DECIMAL" => Ok(0),
        "CHARACTER" => Ok(1),
        "LOGICAL" => Ok(2),
        _ => Err(format!(
            "{name} is of type {type_name}: only INTEGER, INT64, DECIMAL, CHARACTER and LOGICAL \
             are read"
        )),
    }
}

/// The value of a row as a `Val`, by its type. A type that is not read is an error, and so is a
/// value that does not read as its type.
fn to_val(name: &str, type_name: &str, value: &Value) -> Result<Val, String> {
    let kind = value_kind(name, type_name)?;
    if matches!(value, Value::Unknown) {
        return Ok(Val::Unknown);
    }
    let odd = || format!("the value of {name} is not read as {type_name}");
    match (kind, value) {
        (0, Value::Bare(text)) => Num::parse(text.trim()).map(Val::Num).ok_or_else(odd),
        (1, Value::Text(text)) if !text.contains('~') => Ok(Val::Text(text.clone())),
        (1, Value::Text(_)) => Err(format!("{name} has a ~ in its value: it is not read")),
        (2, Value::Bare(text)) => match text.trim().to_ascii_lowercase().as_str() {
            "yes" | "true" => Ok(Val::Logical(true)),
            "no" | "false" => Ok(Val::Logical(false)),
            _ => Err(odd()),
        },
        _ => Err(odd()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_value_is_read_by_its_type_and_by_nothing_else() {
        let bare = |text: &str| Value::Bare(text.to_string());
        let num = |text: &str| Val::Num(Num::parse(text).unwrap());
        assert_eq!(to_val("i", "INTEGER", &bare("42")), Ok(num("42")));
        assert_eq!(to_val("i", "int64", &bare("-7")), Ok(num("-7")));
        assert_eq!(to_val("d", "DECIMAL", &bare("2.5")), Ok(num("2.5")));
        assert_eq!(to_val("l", "LOGICAL", &bare("yes")), Ok(Val::Logical(true)));
        assert_eq!(to_val("l", "LOGICAL", &bare("no")), Ok(Val::Logical(false)));
        assert_eq!(
            to_val("c", "CHARACTER", &Value::Text("a;b".into())),
            Ok(Val::Text("a;b".into()))
        );
        assert_eq!(to_val("i", "INTEGER", &Value::Unknown), Ok(Val::Unknown));
        for (type_name, value) in [
            ("DATE", bare("01/02/26")),
            ("HANDLE", bare("1234")),
            (
                "LONGCHAR",
                Value::LongText {
                    size: 3,
                    preview: "abc".into(),
                },
            ),
            ("Progress.Lang.Object", bare("1002  (Class A)")),
            ("INTEGER", bare("** Unavailable **")),
            ("INTEGER", bare("1,000")),
            ("INTEGER", Value::Text("5".into())),
            ("CHARACTER", Value::Text("has ~n inside".into())),
            ("LOGICAL", bare("maybe")),
            ("UNKNOWN", bare("...")),
        ] {
            assert!(
                to_val("x", type_name, &value).is_err(),
                "{type_name} {value:?}"
            );
        }
    }

    #[test]
    fn an_array_field_is_known_by_its_value() {
        assert_eq!(array_extent(&Value::Bare("[8]".into())), Some(8));
        assert_eq!(array_extent(&Value::Bare("8".into())), None);
        assert_eq!(array_extent(&Value::Text("[8]".into())), None);
    }

    fn row(program: &str, unit: &str, source: &str, current: bool) -> StackFrame {
        StackFrame {
            current,
            expanded_line: 5,
            scope: "*LOCAL*".into(),
            internal: false,
            unit: unit.into(),
            program: program.into(),
            procedure: "*NO_LABEL*".into(),
            source_file: source.into(),
            source_line: 5,
        }
    }

    #[test]
    fn only_a_frame_that_is_known_to_be_a_procedure_is_read() {
        let procedure = [row("/w/a.p", "/w/a.p", "/w/a.p", true)];
        assert_eq!(blocked_reason(&procedure), None);
        for rows in [
            // A class, an include in a class, and a frame that is not known.
            [row("/w/A.cls", "/w/A.cls", "/w/A.cls", true)],
            [row("/w/a.p", "/w/A.cls", "/w/x.i", true)],
            [row("A", "A", "x.i", true)],
        ] {
            assert!(blocked_reason(&rows).is_some(), "{rows:?}");
        }
        // No current frame: nothing is known.
        assert!(blocked_reason(&[row("/w/a.p", "/w/a.p", "/w/a.p", false)]).is_some());
        assert!(blocked_reason(&[]).is_some());
    }

    use super::super::scripted;

    fn read_in(scope: &mut FrameScope<'_, scripted::Script>, text: &str) -> Result<Val, String> {
        scope.read(&Reference {
            name: text.to_string(),
            field: None,
            index: None,
        })
    }

    #[test]
    fn a_procedure_frame_is_listed_once_and_a_value_is_read_from_the_lists() {
        let (mut client, script) = scripted::stopped();
        script.feed(&[&scripted::stack(0)]);
        let mut scope = FrameScope::open(&mut client);
        assert!(scope.blocked.is_none());
        script.feed(&[
            "MSG_PARAMETERS;\nINPUT;ipNum;INTEGER;0;R;7;\n",
            "MSG_VARIABLES;\niTotal;INTEGER;?;V;0;RW;12;\ncTag;CHARACTER;?;V;0;RW;\u{12}5\"abc\";\n",
        ]);
        assert_eq!(
            read_in(&mut scope, "ipNum"),
            Ok(Val::Num(Num::parse("7").unwrap()))
        );
        assert_eq!(
            read_in(&mut scope, "iTotal"),
            Ok(Val::Num(Num::parse("12").unwrap()))
        );
        assert_eq!(read_in(&mut scope, "cTag"), Ok(Val::Text("abc".into())));
        assert!(read_in(&mut scope, "nothing").is_err());
        assert!(scope.failure.is_none());
        drop(scope);
        // The stack, then each list once: a second read asks nothing.
        assert_eq!(
            script.sent(),
            ["show stack-ide", "list parameters", "list variables"]
        );
    }

    #[test]
    fn a_frame_that_is_not_a_procedure_is_never_listed() {
        let (mut client, script) = scripted::stopped();
        // The same stack with a class as the newest frame.
        let class_stack = "STACK-IDE;\nY;24;*LOCAL*;Y;/work/A.cls;A;Peek;/work/A.cls;24;\n\n";
        script.feed(&[class_stack]);
        let mut scope = FrameScope::open(&mut client);
        assert!(scope.blocked.is_some());
        for name in ["iSeen", "Hits", "Runs"] {
            let error = read_in(&mut scope, name).unwrap_err();
            assert!(error.contains("method"), "{error}");
        }
        let field = scope.read(&Reference {
            name: "tt".into(),
            field: Some("f".into()),
            index: None,
        });
        assert!(field.is_err());
        drop(scope);
        // Only the stack was asked: no list, so no getter ran.
        assert_eq!(script.sent(), ["show stack-ide"]);
    }

    #[test]
    fn an_array_of_a_type_that_is_not_read_is_never_asked_for_its_items() {
        let (mut client, script) = scripted::stopped();
        script.feed(&[&scripted::stack(0)]);
        let mut scope = FrameScope::open(&mut client);
        script.feed(&[
            "MSG_PARAMETERS;\n",
            "MSG_VARIABLES;\noObjs;Progress.Lang.Object;?;V;3;RW;[3];\ndDates;DATE;?;V;2;RW;[2];\n",
        ]);
        for name in ["oObjs", "dDates"] {
            let error = scope
                .read(&Reference {
                    name: name.into(),
                    field: None,
                    index: Some(1),
                })
                .unwrap_err();
            assert!(error.contains("only INTEGER"), "{error}");
        }
        assert!(scope.failure.is_none());
        drop(scope);
        // The lists of the frame, and no `GET-ARRAY`.
        assert_eq!(
            script.sent(),
            ["show stack-ide", "list parameters", "list variables"]
        );
    }

    #[test]
    fn a_property_is_never_read_even_in_a_list_of_a_procedure() {
        let (mut client, script) = scripted::stopped();
        script.feed(&[&scripted::stack(0)]);
        let mut scope = FrameScope::open(&mut client);
        script.feed(&[
            "MSG_PARAMETERS;\n",
            "MSG_VARIABLES;\nHits;INTEGER;?;P;0;R;4;\n",
        ]);
        let error = read_in(&mut scope, "Hits").unwrap_err();
        assert!(error.contains("property"), "{error}");
    }
}
