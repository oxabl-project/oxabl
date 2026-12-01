//! The request `setVariable`: the person sets a variable, a parameter, a field of a temp-table
//! or an item of an array to a constant (`docs/design/debugger.md`, "Set a variable").
//!
//! The AVM's `assign` also takes a property and runs its setter, and the adapter never runs
//! program code for the person, so only an item whose setting says that it is none of those is
//! sent (`Item::setting`). The value is a constant that `setvar::constant` wrote.

use std::io::Write;

use oxabl_debug::{AssignKind, SessionError, State};
use serde_json::{Value, json};

use super::format::display;
use super::handlers::require_stopped;
use super::read::{self, FrameData};
use super::setvar::{self, Setting};
use crate::adapter::Adapter;
use crate::args::{self, SetVariableArguments};

impl<W: Write> Adapter<W> {
    pub fn set_variable(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: SetVariableArguments = args::read(arguments)?;
        let session = self.session()?;
        require_stopped(session)?;
        let (frame, item) = session
            .vars
            .shown(arguments.variables_reference, &arguments.name)
            .ok_or(
                "this variable is not known in this stop: open it in the Variables view first",
            )?;
        let Setting::Allowed { word, target, kind } = &item.setting else {
            let Setting::Refused(reason) = &item.setting else {
                return Err("the variable cannot be set".to_string());
            };
            return Err(format!("{} {reason}", item.name));
        };
        let constant = setvar::constant(*kind, &arguments.value)?;
        if *word == Some(AssignKind::Field) {
            field_guard(session.vars.frame(frame), target)?;
        }
        let answer = read::at_frame(&mut session.client, frame, |client| {
            client.assign(*word, target, &constant)?;
            client.displays(std::slice::from_ref(target))
        });
        let answers = match answer {
            Ok(answers) => answers,
            Err(SessionError::Avm { text, .. }) if session.client.state() == State::Stopped => {
                return Err(text);
            }
            Err(error) => return Err(self.fail(error)),
        };
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        let read_back = answers.value_of(target).map(|row| row.value.clone());
        let shown = read_back.as_ref().map_or_else(|| constant.clone(), display);
        session.vars.note_set(
            arguments.variables_reference,
            &arguments.name,
            frame,
            &shown,
        );
        if let Some(value) = &read_back {
            session.vars.note_set_in_frame(frame, target, value);
        }
        Ok(json!({"value": shown, "type": item.type_text, "variablesReference": 0}))
    }
}

// A field is set only in a buffer that the frame lists as a temp-table (or a buffer of one): the
// AVM runs the write triggers of a database record when a field is assigned.
fn field_guard(data: Option<&FrameData>, target: &str) -> Result<(), String> {
    let buffer = target.split('.').next().unwrap_or("");
    if data.is_some_and(|data| data.is_temp_table(buffer)) {
        return Ok(());
    }
    Err(format!(
        "{target} is not a field of a temp-table: the AVM runs the write triggers of a database \
         record when a field is assigned, so it is not set"
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_debug::NamedKind;

    #[test]
    fn a_field_of_a_database_buffer_or_of_an_unread_frame_is_not_set() {
        let data = FrameData {
            temp_tables: vec![NamedKind {
                name: "ttA".into(),
                kind: "TEMP-TABLE".into(),
            }],
            buffers: vec![NamedKind {
                name: "bFile".into(),
                kind: "EXPLICIT (for _File)".into(),
            }],
            ..FrameData::default()
        };
        assert!(field_guard(Some(&data), "ttA.f1").is_ok());
        assert!(field_guard(Some(&data), "bFile._File-Name").is_err());
        assert!(field_guard(Some(&data), "nosuch.f").is_err());
        assert!(field_guard(None, "ttA.f1").is_err());
    }
}
