//! The request `setVariable`: the person sets a variable, a parameter, a field of a temp-table
//! or an item of an array to a constant (`docs/design/debugger.md`, "Set a variable").
//!
//! The AVM's `assign` also takes a property and runs its setter, and the adapter never runs
//! program code for the person, so only an item whose setting says that it is none of those is
//! sent (`Item::setting`). The value is a constant that `setvar::constant` wrote.

use std::io::Write;

use oxabl_debug::{AssignKind, SessionError, State, Value as AvmValue};
use serde_json::{Value, json};

use super::format::display;
use super::handlers::require_stopped;
use super::read::{self, FrameData};
use super::setvar::{self, Setting};
use crate::adapter::Adapter;
use crate::args::{self, SetVariableArguments};
use crate::session::Session;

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
        session.watches.check(session.vars.frame(frame))?;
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
        let read_back = answers.value_of(target).map(|row| row.value.clone());
        let value = read_back
            .clone()
            .unwrap_or_else(|| AvmValue::Bare(constant.clone()));
        let shown = display(&value);
        let Ok(session) = self.session() else {
            return Err("the session has ended".to_string());
        };
        session.vars.patch_value(frame, *word, target, &value);
        self.refresh_other_frames(frame, *word, target)?;
        if read_back.is_none() {
            self.out.output(
                "console",
                &format!(
                    "{}: set to {constant}, but the AVM gave no value back, so the editor shows \
                     the value that was typed.\n",
                    item.name
                ),
            );
        }
        Ok(json!({
            "value": shown,
            "type": item.type_text,
            "variablesReference": 0,
            "readBack": read_back.is_some(),
        }))
    }

    // The AVM may keep the same storage under a name in another frame (a variable of a program
    // is listed in each of its procedures; a member of an object, in each of its methods). The
    // frames that this stop kept and that list the target are asked for its value: the AVM
    // answers for its own frame, so the answer is true whether the storage is shared or not.
    // A frame that gives no value (a watch closes it, `display` is silent, or another row of the
    // frame has the name, so `display` could answer for that row) is not read again: the lists of
    // a method run the getters of its object, and a stop reads them once, so a method frame keeps
    // its lists and its items show `NOT_READ_AGAIN`; any other frame loses its lists and the next
    // question reads them again.
    fn refresh_other_frames(
        &mut self,
        frame: usize,
        word: Option<AssignKind>,
        target: &str,
    ) -> Result<(), String> {
        let session = self.session()?;
        let others: Vec<usize> = session
            .vars
            .kept_frames()
            .into_iter()
            .filter(|other| {
                *other != frame
                    && session
                        .vars
                        .frame(*other)
                        .is_some_and(|data| data.lists(word, target))
            })
            .collect();
        let names = [target.to_string()];
        let base = target.find(['[', '.']).map_or(target, |end| &target[..end]);
        for other in others {
            let Ok(session) = self.session() else {
                return Err("the session has ended".to_string());
            };
            let unsafe_to_read = session.watches.check(session.vars.frame(other)).is_err()
                || session
                    .vars
                    .frame(other)
                    .is_some_and(|data| data.shares_name(base));
            if unsafe_to_read {
                give_up(session, other, word, target);
                continue;
            }
            let answer =
                read::at_frame(&mut session.client, other, |client| client.displays(&names));
            let answers = match answer {
                Ok(answers) => answers,
                Err(error) => return Err(self.fail(error)),
            };
            let Ok(session) = self.session() else {
                return Err("the session has ended".to_string());
            };
            match answers.value_of(target) {
                Some(row) => session.vars.patch_value(other, word, target, &row.value),
                None => give_up(session, other, word, target),
            }
        }
        Ok(())
    }
}

// A frame whose value for the target this stop cannot read: a method frame keeps its lists and
// shows every row and item of the target's name as not read again (the frame may list the name
// twice, and the AVM's answer is for one row), and any other frame is read again by the next
// question.
fn give_up(session: &mut Session, frame: usize, word: Option<AssignKind>, target: &str) {
    if session.vars.is_method_frame(frame) == Some(false) {
        session.vars.forget_frame(frame);
    } else {
        session.vars.mark_unread(frame, word, target);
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
