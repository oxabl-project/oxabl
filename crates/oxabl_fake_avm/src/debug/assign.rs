//! `assign` and `display`, the commands that set and read one value of the selected frame
//! (`docs/design/debugger.md`, "Set a variable"). Written from what the real AVM answered; it
//! shares no code with `oxabl_debug`.
//!
//! `assign` takes one constant. It is silent when it takes the value. It also takes a property
//! and runs its setter, and `display` runs the getter of a property: the fake counts both, so a
//! test shows what a client sent.

use super::data::Loc;
use super::inspect;
use super::machine::Machine;
use super::val::{Val, wire};
use super::wire as frames;

const SYNTAX: &str = "MSG_ERROR;\nSyntax for ASSIGN command is:\n   ASSIGN [FIELD | PARAMETER | \
                      VARIABLE] target-name = constant (4351)\n\0";

#[derive(Clone, Copy, PartialEq, Eq)]
enum Word {
    Variable,
    Parameter,
    Field,
}

// The words before the target, the target and the constant.
fn parse(rest: &str) -> Result<(Option<Word>, &str, &str), String> {
    let rest = rest.trim();
    let (word, rest) = match rest.split_once(char::is_whitespace) {
        Some((first, tail)) => match first.to_ascii_uppercase().as_str() {
            "VARIABLE" => (Some(Word::Variable), tail),
            "PARAMETER" => (Some(Word::Parameter), tail),
            "FIELD" => (Some(Word::Field), tail),
            _ => (None, rest),
        },
        None => (None, rest),
    };
    let Some((target, value)) = rest.split_once('=') else {
        return Err(SYNTAX.to_string());
    };
    let (target, value) = (target.trim(), value.trim());
    let quoted = value.len() >= 2
        && (value.starts_with('"') && value.ends_with('"')
            || value.starts_with('\'') && value.ends_with('\''));
    if target.is_empty()
        || target.contains(char::is_whitespace)
        || value.is_empty()
        || (!quoted && value.contains(char::is_whitespace))
    {
        return Err(SYNTAX.to_string());
    }
    Ok((word, target, value))
}

fn no_match(target: &str) -> String {
    format!(" ** No data item matches {target}. (2988)\n\0")
}

fn constant(ty: &str, text: &str) -> Result<Val, String> {
    if text == "?" {
        return Ok(Val::Unknown);
    }
    match ty.to_ascii_uppercase().as_str() {
        "INTEGER" | "INT64" => {
            let digits = text.strip_prefix(['+', '-']).unwrap_or(text);
            let bad = digits.chars().find(|c| !c.is_ascii_digit());
            match (bad, digits.is_empty(), text.parse::<i64>()) {
                (Some(bad), _, _) => Err(frames::error(
                    &format!("** Invalid character in numeric input {bad}."),
                    76,
                )),
                (None, false, Ok(number))
                    if ty.eq_ignore_ascii_case("INTEGER") && i32::try_from(number).is_err() =>
                {
                    Err(frames::error(
                        &format!("Value {number} too large to fit in INTEGER."),
                        15747,
                    ))
                }
                (None, false, Ok(number)) => Ok(Val::Int(number)),
                _ => Err(frames::error("** Invalid numeric input.", 76)),
            }
        }
        "DECIMAL" => text
            .parse::<f64>()
            .ok()
            .filter(|_| {
                text.chars()
                    .all(|c| c.is_ascii_digit() || "+-.".contains(c))
            })
            .map(|_| Val::Dec(text.to_string()))
            .ok_or_else(|| frames::error("** Invalid character in numeric input.", 76)),
        "LOGICAL" => match text.to_ascii_lowercase().as_str() {
            "yes" | "true" => Ok(Val::Bool(true)),
            "no" | "false" => Ok(Val::Bool(false)),
            _ => Err(frames::error(
                &format!("** Input value: {text} should be yes/no."),
                87,
            )),
        },
        "CHARACTER" => {
            let inner = text
                .strip_prefix('"')
                .and_then(|rest| rest.strip_suffix('"'))
                .map_or_else(
                    || text.to_string(),
                    |inner| inner.replace("~\"", "\"").replace("~~", "~"),
                );
            Ok(Val::Str(inner))
        }
        _ => Err(frames::error(
            "Incompatible datatypes found during runtime conversion.",
            5729,
        )),
    }
}

// The type of the place, and whether it is a parameter.
fn type_of(machine: &Machine, loc: Loc, ctx: usize, target: &str) -> Option<(String, bool)> {
    match loc {
        Loc::Field { .. } => Some((inspect::field_type(machine, ctx, target)?, false)),
        other => {
            let slot = machine.slot(other)?;
            Some((slot.ty.clone(), slot.mode.is_some()))
        }
    }
}

/// `assign [VARIABLE | PARAMETER | FIELD] target = constant` in the frame `ctx`. `None` is no
/// answer at all, which is what the AVM gives when it takes the value.
pub fn assign(machine: &mut Machine, ctx: Option<usize>, rest: &str) -> Option<String> {
    if rest.trim().is_empty() {
        return Some(frames::error(
            "Invalid syntax for the ASSIGN command.",
            4354,
        ));
    }
    let (word, target, text) = match parse(rest) {
        Ok(parts) => parts,
        Err(frame) => return Some(frame),
    };
    let found = ctx.and_then(|ctx| {
        let place = if word == Some(Word::Variable) {
            machine.locate_variable(target, ctx)
        } else {
            machine.locate(target, ctx)
        };
        Some((ctx, place?))
    });
    let Some((ctx, (loc, elem))) = found else {
        return Some(no_match(target));
    };
    let (ty, is_param) = type_of(machine, loc, ctx, target)?;
    let this_member = target.to_ascii_uppercase().starts_with("THIS-OBJECT:");
    let fits = match word {
        None => true,
        Some(Word::Variable) => !is_param && !matches!(loc, Loc::Field { .. }),
        Some(Word::Parameter) => is_param,
        Some(Word::Field) => matches!(loc, Loc::Field { .. }),
    };
    if word == Some(Word::Variable) && this_member {
        return Some(frames::error(
            "Inconsistant reference of widget:attribute.",
            6123,
        ));
    }
    if !fits {
        return Some(no_match(target));
    }
    if machine.slot(loc).is_some_and(|slot| slot.extent > 0) && !target.contains('[') {
        return Some(format!(
            " ** Data reference {target} is an array. Specify which element you want. (2991)\n\0"
        ));
    }
    if matches!(loc, Loc::Field { .. }) && machine.read(loc, 0).is_none() {
        return Some(frames::error(
            &format!("Cannot ASSIGN value to {target}. Buffer has no record."),
            4356,
        ));
    }
    let value = match constant(&ty, text) {
        Ok(value) => value,
        Err(frame) => return Some(frame),
    };
    machine.write(loc, elem, value);
    machine.run_setter(loc);
    None
}

/// `display name`: the value of a name, or of one attribute of a handle, in an error frame.
pub fn display(machine: &Machine, ctx: Option<usize>, rest: &str) -> String {
    let expression = rest.trim();
    if expression.is_empty() || expression.contains(char::is_whitespace) {
        return frames::error("Invalid syntax for the DISPLAY command.", 3057);
    }
    let Some(ctx) = ctx else {
        return no_match(expression);
    };
    let place = machine.where_text(ctx);
    if let Some((name, attribute)) = expression.split_once(':')
        && !attribute.contains(':')
        && let Some((loc, elem)) = machine.locate(name, ctx)
        && let Some(Val::Handle(id)) = machine.read(loc, elem)
    {
        return match machine.handle_attribute(id, attribute, ctx) {
            Some(value) => shown(&place, expression, &wire(&value, None)),
            None => "MSG_ERROR;\nThis expression is not a valid widget reference\n\0".to_string(),
        };
    }
    let (ty, _, value) = inspect::watched(machine, Some(ctx), expression);
    if ty == "UNKNOWN" {
        return no_match(expression);
    }
    shown(&place, expression, &value)
}

fn shown(place: &str, expression: &str, value: &str) -> String {
    format!("MSG_ERROR;\n     ({place}) {expression} = {value}\n\0")
}

impl Machine {
    // The setter of a property runs when a debugger assigns it: it counts the run.
    fn run_setter(&mut self, loc: Loc) {
        let Loc::Member {
            object,
            layer,
            slot,
        } = loc
        else {
            return;
        };
        let Some(target) = self
            .world
            .objects
            .get(object)
            .and_then(|object| object.layers.get(layer))
            .and_then(|entry| entry.slots.get(slot))
            .and_then(|slot| slot.setter)
        else {
            return;
        };
        let (counter_layer, counter) = target;
        if let Some(Val::Int(count)) = self
            .world
            .objects
            .get_mut(object)
            .and_then(|object| object.layers.get_mut(counter_layer))
            .and_then(|entry| entry.slots.get_mut(counter))
            .and_then(|slot| slot.values.first_mut())
        {
            *count += 1;
        }
    }

    /// `<where>` of a `display` answer: the file and line of the frame, with the unit before it
    /// for a procedure and the class for a method.
    pub fn where_text(&self, ctx: usize) -> String {
        let Some(frame) = self.stack.get(ctx) else {
            return String::new();
        };
        let source = self.source(frame.source);
        let (file, line) = source.origin(frame.line);
        let unit = &source.units[frame.unit];
        match (unit.kind, &source.class_name) {
            (super::source::UnitKind::Main, _) => format!("{file}:{line}"),
            (_, Some(class)) => format!("{} {class}:{line}", unit.name),
            _ => format!("{} {file}:{line}", unit.name),
        }
    }
}
