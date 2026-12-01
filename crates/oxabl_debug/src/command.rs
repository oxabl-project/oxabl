//! Commands the client sends on the AVM's command socket, as typed values.

use std::fmt;

use crate::frame::{EncodeError, Encoding};

/// One setting of `SETPROP`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PropSetting {
    /// `IDE 1` makes every frame use the IDE format that this crate reads.
    Ide(bool),
    /// `RELPATH 1` writes `MSG_LISTING` paths relative to PROPATH, `RELPATH 0` absolute.
    RelPath(bool),
    GenListing(bool),
}

/// One breakpoint the client asks for. The AVM chooses the ids.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BreakpointRequest {
    /// The path of the file the line is in: an include file has its own path and line.
    pub path: String,
    pub line: u32,
}

/// The word that `assign` takes before its target. The AVM looks for the target among that kind
/// of data only (`PARAMETER iLoc` is an error for a local).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AssignKind {
    Variable,
    Parameter,
    Field,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Command {
    SetProp(Vec<PropSetting>),
    /// The whole breakpoint set: a new `break` replaces the old one. An empty set clears it.
    Break(Vec<BreakpointRequest>),
    Continue,
    Next,
    Step,
    StepOut,
    Interrupt,
    /// Ends the program at once, with no further statement.
    Stop,
    /// Selects the caller of the selected frame. The AVM answers with the listing of the file
    /// of that frame, and with a status (3070) when there is no caller.
    Up,
    /// Selects the callee of the selected frame (status 3067 when none).
    Down,
    ShowStackIde,
    ShowWatch,
    ListVariables,
    ListParameters,
    ListTempTables,
    ListBuffers,
    ListDatasets,
    GetFields {
        buffer: String,
    },
    GetClassInfo {
        expression: String,
        depth: Option<u32>,
    },
    GetArray {
        name: String,
    },
    Watch {
        expression: String,
    },
    /// `assign [VARIABLE | PARAMETER | FIELD] <target> = <constant>`. The AVM answers nothing
    /// when it takes the value, and an error frame when it does not. A property is a target that
    /// it accepts, and it runs the setter: the caller never names one.
    Assign {
        kind: Option<AssignKind>,
        target: String,
        value: String,
    },
    /// `display <name>`: the value of a variable, a parameter, a field, an array item or an
    /// attribute of a handle, in an error frame (`MSG_ERROR`) of the form `(<where>) <name> =
    /// <value>`. A method is not a name for it. It reads a property by running its getter.
    Display {
        expression: String,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CommandError {
    /// An argument that would end or split the frame.
    InvalidArgument {
        command: &'static str,
        reason: &'static str,
    },
    Encode(EncodeError),
}

impl Command {
    /// The command text, without the NUL that ends the frame.
    ///
    /// # Errors
    ///
    /// `InvalidArgument` when an argument holds a NUL, a line break, or (for a path, a name or a
    /// watch expression) a `;`, or (for a name) a blank: each would make the AVM read another command.
    pub fn text(&self) -> Result<String, CommandError> {
        Ok(match self {
            Command::SetProp(settings) => set_prop_text(settings)?,
            Command::Break(requests) => break_text(requests)?,
            Command::Continue => "cont".to_owned(),
            Command::Next => "next".to_owned(),
            Command::Step => "step".to_owned(),
            Command::StepOut => "step-out".to_owned(),
            Command::Interrupt => "interrupt".to_owned(),
            Command::Stop => "stop".to_owned(),
            Command::Up => "up".to_owned(),
            Command::Down => "down".to_owned(),
            Command::ShowStackIde => "show stack-ide".to_owned(),
            Command::ShowWatch => "show watch".to_owned(),
            Command::ListVariables => "list variables".to_owned(),
            Command::ListParameters => "list parameters".to_owned(),
            Command::ListTempTables => "list temp-tables".to_owned(),
            Command::ListBuffers => "list buffers".to_owned(),
            Command::ListDatasets => "list datasets".to_owned(),
            Command::GetFields { buffer } => {
                format!("GET-FIELDS {}", token("GET-FIELDS", buffer)?)
            }
            Command::GetClassInfo { expression, depth } => {
                let base = format!("GET-CLASS-INFO {}", token("GET-CLASS-INFO", expression)?);
                match depth {
                    Some(depth) => format!("{base} DEPTH {depth}"),
                    None => base,
                }
            }
            Command::GetArray { name: array } => {
                format!("GET-ARRAY {}", token("GET-ARRAY", array)?)
            }
            Command::Watch { expression } => format!("watch {}", expression_text(expression)?),
            Command::Assign {
                kind,
                target,
                value,
            } => assign_text(*kind, target, value)?,
            Command::Display { expression } => {
                format!("display {}", token("display", expression)?)
            }
        })
    }

    /// The bytes to write on the socket: the text in the session code page and the NUL.
    ///
    /// # Errors
    ///
    /// As `text`, and `Encode` for a character the code page has no byte for.
    pub fn to_bytes(&self, encoding: Encoding) -> Result<Vec<u8>, CommandError> {
        let mut bytes = encoding
            .encode(&self.text()?)
            .map_err(CommandError::Encode)?;
        assert!(!bytes.contains(&0));
        bytes.push(0);
        Ok(bytes)
    }
}

fn set_prop_text(settings: &[PropSetting]) -> Result<String, CommandError> {
    if settings.is_empty() {
        return Err(CommandError::InvalidArgument {
            command: "SETPROP",
            reason: "no setting",
        });
    }
    let mut text = String::from("SETPROP");
    for setting in settings {
        let (key, on) = match setting {
            PropSetting::Ide(on) => ("IDE", on),
            PropSetting::RelPath(on) => ("RELPATH", on),
            PropSetting::GenListing(on) => ("GENLISTING", on),
        };
        text.push_str(&format!(" {key} {}", u8::from(*on)));
    }
    Ok(text)
}

// An entry is `B;<id>;E;<path>;<line>; ;`. The final ` ;` is required: without it the AVM takes
// the command and sets nothing. The AVM replaces the id, so the client sends the position.
fn break_text(requests: &[BreakpointRequest]) -> Result<String, CommandError> {
    if requests.is_empty() {
        return Ok("break;".to_owned());
    }
    let mut text = String::from("break ");
    for (index, request) in requests.iter().enumerate() {
        let path = path(&request.path)?;
        text.push_str(&format!("B;{};E;{path};{}; ;", index + 1, request.line));
    }
    Ok(text)
}

fn assign_text(
    kind: Option<AssignKind>,
    target: &str,
    value: &str,
) -> Result<String, CommandError> {
    let target = token("assign", target)?;
    // The value is one constant: a line break or a NUL would end the command, and the AVM would
    // read the rest as another one.
    if value.trim().is_empty() || value.contains(['\0', '\n', '\r']) {
        return Err(invalid(
            "assign",
            "a value is empty or holds NUL or a line break",
        ));
    }
    let word = match kind {
        Some(AssignKind::Variable) => "VARIABLE ",
        Some(AssignKind::Parameter) => "PARAMETER ",
        Some(AssignKind::Field) => "FIELD ",
        None => "",
    };
    Ok(format!("assign {word}{target} = {value}"))
}

fn path(value: &str) -> Result<&str, CommandError> {
    if value.is_empty() {
        return Err(invalid("break", "empty path"));
    }
    if value.contains([';', '\0', '\n', '\r']) {
        return Err(invalid("break", "a path holds `;`, NUL or a line break"));
    }
    Ok(value)
}

// The commands that take one name stop at the first blank: extra words are an error.
fn token<'a>(command: &'static str, value: &'a str) -> Result<&'a str, CommandError> {
    if value.is_empty() {
        return Err(invalid(command, "empty name"));
    }
    if value.contains(char::is_whitespace) || value.contains(['\0', ';']) {
        return Err(invalid(command, "a name holds a blank, `;` or NUL"));
    }
    Ok(value)
}

fn expression_text(value: &str) -> Result<&str, CommandError> {
    if value.trim().is_empty() {
        return Err(invalid("watch", "empty expression"));
    }
    // The AVM echoes the expression as a bare field of `MSG_WATCHPOINTS` and D0 found no way to
    // remove a watch, so a `;` would break every later list.
    if value.contains(['\0', '\n', '\r', ';']) {
        return Err(invalid(
            "watch",
            "an expression holds `;`, NUL or a line break",
        ));
    }
    Ok(value)
}

fn invalid(command: &'static str, reason: &'static str) -> CommandError {
    CommandError::InvalidArgument { command, reason }
}

impl fmt::Display for CommandError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            CommandError::InvalidArgument { command, reason } => {
                write!(out, "invalid argument of {command}: {reason}")
            }
            CommandError::Encode(error) => error.fmt(out),
        }
    }
}

impl std::error::Error for CommandError {}
