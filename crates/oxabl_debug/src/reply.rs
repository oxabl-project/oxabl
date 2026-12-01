//! Frames the AVM sends, as typed values. `parse_reply` never panics: a frame it cannot read is an
//! error that holds the frame text.

use std::fmt;

use crate::frame::{DecodeError, Encoding};
use crate::value::{Cursor, Value};

/// The line the AVM puts in `MSG_LISTING` for a breakpoint that it could not place.
pub const REFUSED_LINE: i32 = -11;

/// The extent of an array that has no fixed size. The size comes from `GET-ARRAY`.
pub const INDETERMINATE_EXTENT: i32 = -32767;

/// The status numbers whose text this crate reads (`Status::kind`).
const STOPPED_NUMBER: u32 = 3061;
const EMPTY_STACK_NUMBER: u32 = 3066;
const INTERRUPTED_NUMBER: u32 = 20599;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Reply {
    /// Sent once, at the first stop.
    Display,
    /// The program stopped. The listing and sometimes a status follow.
    Enter,
    /// The program ended. Both sockets close after it.
    Exit,
    Listing(Listing),
    Status(Status),
    Error {
        text: String,
        number: Option<u32>,
    },
    StackIde(Vec<StackFrame>),
    StackText(String),
    Variables(Vec<Variable>),
    Parameters(Vec<Parameter>),
    TempTables(Vec<NamedKind>),
    Buffers(Vec<NamedKind>),
    Datasets(Vec<NamedKind>),
    Fields {
        buffer: String,
        fields: Vec<Field>,
    },
    FieldsError(String),
    ClassInfo(ClassInfo),
    ClassInfoError(String),
    Array {
        name: String,
        items: Vec<ArrayItem>,
    },
    ArrayError(String),
    Watchpoints(Vec<Watchpoint>),
    /// The answer to `display`. The AVM sends it in a `MSG_ERROR` frame.
    Displayed(Displayed),
}

/// `MSG_LISTING`: the file of the stop and its breakpoints. It describes this file only.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Listing {
    pub file: String,
    pub title: String,
    pub path: String,
    /// Stable for a file; not a process id.
    pub id: u32,
    /// The breakpoints of `file`, with the AVM's ids. A line of `REFUSED_LINE` is a breakpoint
    /// that could not be placed.
    pub breakpoints: Vec<ListedBreakpoint>,
    /// In source coordinates; 0 before the first statement.
    pub stopped_line: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ListedBreakpoint {
    pub line: i32,
    pub id: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Status {
    pub text: String,
    /// The message number in the parentheses at the end of the text.
    pub number: Option<u32>,
    pub kind: StatusKind,
}

/// What a status says. The texts are read in English: a status in another language is `Other`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StatusKind {
    /// `Stopped at <line> in <location>.` The line is in the expanded listing, not the source.
    Stopped {
        line: u32,
        location: String,
    },
    Interrupted {
        line: u32,
        location: String,
    },
    /// The reply of `show stack-ide` when no procedure runs.
    EmptyStack,
    Other,
}

/// A row of `STACK-IDE`. Rows come oldest caller first, the current frame last.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StackFrame {
    pub current: bool,
    /// In expanded-listing coordinates. Use `source_line` for the editor.
    pub expanded_line: u32,
    /// `*LOCAL*` in every run; its meaning is not known.
    pub scope: String,
    /// `Y` for an internal procedure, method, constructor or trigger, `N` for a main block.
    pub internal: bool,
    /// The compile unit: the debug-list file for r-code.
    pub unit: String,
    pub program: String,
    /// `*NO_LABEL*` for a main block.
    pub procedure: String,
    /// The file the line is in: the include file inside an include.
    pub source_file: String,
    pub source_line: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MemberKind {
    Variable,
    Property,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Access {
    ReadWrite,
    ReadOnly,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Visibility {
    Public,
    Protected,
    Private,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Variable {
    pub name: String,
    /// `Progress.Lang.Object` for every object: see `class`.
    pub type_name: String,
    /// `None` (`?`) for a value that is not an object.
    pub class: Option<String>,
    pub kind: MemberKind,
    /// 0 scalar, `INDETERMINATE_EXTENT` or a size.
    pub extent: i32,
    pub access: Access,
    pub value: Value,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Parameter {
    pub mode: ParameterMode,
    pub name: String,
    pub type_name: String,
    pub extent: i32,
    pub access: Access,
    pub value: Value,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ParameterMode {
    Input,
    Output,
    InputOutput,
    /// A mode not seen: table and dataset parameters were not tested.
    Other(String),
}

/// A row with a name and a kind: temp-tables, buffers (the kind keeps its trailing blank, as in
/// `IMPLICIT TEMP-TABLE `) and datasets.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NamedKind {
    pub name: String,
    pub kind: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Field {
    pub name: String,
    pub type_name: String,
    pub access: Access,
    pub value: Value,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassInfo {
    pub depth: u32,
    pub expression: String,
    pub class: String,
    pub base: Option<String>,
    /// The members this class declares, not the inherited ones.
    pub members: Vec<ClassMember>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassMember {
    pub kind: MemberKind,
    pub name: String,
    pub type_name: String,
    pub visibility: Visibility,
    pub access: Access,
    pub value: Value,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ArrayItem {
    /// The first item is 1.
    pub index: u32,
    /// `W` in every run; its meaning is not known.
    pub marker: String,
    pub value: Value,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Watchpoint {
    pub number: u32,
    pub expression: String,
    pub type_name: String,
    /// `0` in every run.
    pub flag: String,
    pub access: Access,
    pub value: Value,
}

/// The answer to `display <name>`: `MSG_ERROR;\n     (<where>) <name> = <value>\n`. `<where>` is
/// the program and line of the selected frame (`p1 /w/a.p:21`, `/w/a.p:11`, `Work Cnt:19`). The
/// text of `<name>` is the one that was sent.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Displayed {
    pub location: String,
    pub expression: String,
    pub value: Value,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseError {
    /// The whole frame, without its NUL.
    pub frame: String,
    pub reason: ParseReason,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ParseReason {
    /// A frame code that this crate does not know.
    UnknownFrame,
    Malformed {
        code: String,
        detail: String,
    },
    /// The bytes are not text in the session code page.
    Undecodable(DecodeError),
}

/// Reads the bytes of one frame (without its NUL) in the session code page.
///
/// # Errors
///
/// `ParseError`, with the frame text (the bytes as Latin-1 when they are not UTF-8).
pub fn parse_frame(bytes: &[u8], encoding: Encoding) -> Result<Reply, ParseError> {
    match encoding.decode(bytes) {
        Ok(text) => parse_reply(&text),
        Err(error) => Err(ParseError {
            frame: bytes.iter().map(|&byte| char::from(byte)).collect(),
            reason: ParseReason::Undecodable(error),
        }),
    }
}

/// # Errors
///
/// `ParseError` for a frame code that is not known, and for a frame of a known code that does
/// not have its shape.
pub fn parse_reply(frame: &str) -> Result<Reply, ParseError> {
    let (code, payload) = frame.split_once(';').unwrap_or((frame, ""));
    let parsed = match code {
        "MSG_DISPLAY" => empty(payload, Reply::Display),
        "MSG_ENTER" => empty(payload, Reply::Enter),
        "MSG_EXIT" => empty(payload, Reply::Exit),
        "MSG_LISTING" => listing(payload).map(Reply::Listing),
        "MSG_STATUS" => Ok(Reply::Status(status(payload))),
        "MSG_ERROR" => Ok(error(payload)),
        "STACK-IDE" => rows(payload, stack_row).map(Reply::StackIde),
        "STACK" => Ok(Reply::StackText(payload.to_owned())),
        "MSG_VARIABLES" => rows(payload, variable_row).map(Reply::Variables),
        "MSG_PARAMETERS" => rows(payload, parameter_row).map(Reply::Parameters),
        "MSG_TEMPTABLES" => rows(payload, named_kind_row).map(Reply::TempTables),
        "MSG_BUFFERS" => rows(payload, named_kind_row).map(Reply::Buffers),
        "MSG_DATASETS" => rows(payload, named_kind_row).map(Reply::Datasets),
        "MSG_FIELDS" => fields(payload),
        "MSG_FIELDS_ERR" => Ok(Reply::FieldsError(message(payload))),
        "MSG_CLASSINFO" => class_info(payload).map(Reply::ClassInfo),
        "MSG_CLASSINFO_ERR" => Ok(Reply::ClassInfoError(message(payload))),
        "MSG_ARRAY" => array(payload),
        "MSG_ARRAY_ERR" => Ok(Reply::ArrayError(
            message(payload).trim_end_matches(';').to_owned(),
        )),
        "MSG_WATCHPOINTS" => rows(payload, watchpoint_row).map(Reply::Watchpoints),
        _ => return bare_error(frame),
    };
    parsed.map_err(|detail| ParseError {
        frame: frame.to_owned(),
        reason: ParseReason::Malformed {
            code: code.to_owned(),
            detail,
        },
    })
}

// An error can come with no code at all: `Command may not begin with a number: 1 (3116)`.
fn bare_error(frame: &str) -> Result<Reply, ParseError> {
    let text = frame.trim_end_matches('\n');
    match message_number(text) {
        Some(number) if !frame.contains(';') => Ok(Reply::Error {
            text: text.to_owned(),
            number: Some(number),
        }),
        _ => Err(ParseError {
            frame: frame.to_owned(),
            reason: ParseReason::UnknownFrame,
        }),
    }
}

fn empty(payload: &str, reply: Reply) -> Result<Reply, String> {
    if payload.is_empty() {
        return Ok(reply);
    }
    Err("the frame has a payload".to_owned())
}

fn listing(payload: &str) -> Result<Listing, String> {
    let parts: Vec<&str> = payload.split(';').collect();
    let [file, title, path, id, count, stopped, pairs @ ..] = parts.as_slice() else {
        return Err(format!("{} fields, at least 6 needed", parts.len()));
    };
    let count: usize = number(count, "the breakpoint count")?;
    if pairs.len() != count.saturating_mul(2) {
        return Err(format!(
            "{count} breakpoints but {} fields after the stopped line",
            pairs.len()
        ));
    }
    let mut breakpoints = Vec::with_capacity(count);
    for [line, id] in pairs.as_chunks::<2>().0 {
        breakpoints.push(ListedBreakpoint {
            line: number(line, "a breakpoint line")?,
            id: number(id, "a breakpoint id")?,
        });
    }
    Ok(Listing {
        file: (*file).to_owned(),
        title: (*title).to_owned(),
        path: (*path).to_owned(),
        id: number(id, "the listing id")?,
        breakpoints,
        stopped_line: number(stopped, "the stopped line")?,
    })
}

fn number<T: std::str::FromStr>(text: &str, what: &str) -> Result<T, String> {
    text.parse::<T>()
        .map_err(|_| format!("{what} is not a number: {text:?}"))
}

fn status(payload: &str) -> Status {
    let text = payload.trim_matches('\n').to_owned();
    let number = message_number(&text);
    let kind = match number {
        Some(STOPPED_NUMBER) => {
            located(&text, "Stopped at ").map_or(StatusKind::Other, |(line, location)| {
                StatusKind::Stopped { line, location }
            })
        }
        Some(INTERRUPTED_NUMBER) => located(&text, "Interrupted at ")
            .map_or(StatusKind::Other, |(line, location)| {
                StatusKind::Interrupted { line, location }
            }),
        Some(EMPTY_STACK_NUMBER) => StatusKind::EmptyStack,
        _ => StatusKind::Other,
    };
    Status { text, number, kind }
}

// `<prefix><line> in <location>. (<number>)`.
fn located(text: &str, prefix: &str) -> Option<(u32, String)> {
    let rest = text.strip_prefix(prefix)?;
    let (line, rest) = rest.split_once(" in ")?;
    let (location, _) = rest.rsplit_once(". (")?;
    Some((line.parse().ok()?, location.to_owned()))
}

// The number in the parentheses that end a message text.
fn message_number(text: &str) -> Option<u32> {
    let inner = text.trim_end().strip_suffix(')')?;
    let (_, digits) = inner.rsplit_once('(')?;
    digits.parse().ok()
}

fn message(payload: &str) -> String {
    payload.trim_matches('\n').to_owned()
}

// `(<where>) <name> = <value>`: the answer of `display`, which the AVM writes as an error frame.
// A name has no blank, and no error text of the AVM starts with `(`. The location ends at the
// first `) `, so a program path that holds that text is not read.
fn displayed(text: &str) -> Option<Displayed> {
    let rest = text.trim_start().strip_prefix('(')?;
    let (location, rest) = rest.split_once(") ")?;
    let (expression, value) = rest.split_once(" = ")?;
    if expression.is_empty() || expression.contains(char::is_whitespace) {
        return None;
    }
    // The value is read as a row field: it ends with a `;` that the AVM does not write here.
    let value = Cursor::new(&format!("{value};")).value().ok()?;
    Some(Displayed {
        location: location.to_owned(),
        expression: expression.to_owned(),
        value,
    })
}

fn error(payload: &str) -> Reply {
    let text = message(payload);
    if let Some(shown) = displayed(&text) {
        return Reply::Displayed(shown);
    }
    Reply::Error {
        number: message_number(&text),
        text,
    }
}

// A table: a line feed, then one row for each line, each row ending in `;`. An empty line is
// not a row (`STACK-IDE` ends with one).
fn rows<T>(payload: &str, row: fn(&mut Cursor<'_>) -> Result<T, String>) -> Result<Vec<T>, String> {
    rows_of(&mut Cursor::new(payload), row)
}

fn rows_of<T>(
    cursor: &mut Cursor<'_>,
    row: fn(&mut Cursor<'_>) -> Result<T, String>,
) -> Result<Vec<T>, String> {
    let mut out = Vec::new();
    // Each row reads at least one byte, so the frame length bounds the loop.
    for _ in 0..=cursor.rest().len() {
        cursor.skip_line_breaks();
        if cursor.at_end() {
            return Ok(out);
        }
        out.push(row(cursor)?);
        cursor.end_row()?;
    }
    Err("rows do not end".to_owned())
}

fn stack_row(cursor: &mut Cursor<'_>) -> Result<StackFrame, String> {
    Ok(StackFrame {
        current: cursor.flag("the current flag")?,
        expanded_line: cursor.number("the expanded line")?,
        scope: cursor.field()?.to_owned(),
        internal: cursor.flag("the internal flag")?,
        unit: cursor.field()?.to_owned(),
        program: cursor.field()?.to_owned(),
        procedure: cursor.field()?.to_owned(),
        source_file: cursor.field()?.to_owned(),
        source_line: cursor.number("the source line")?,
    })
}

fn access(cursor: &mut Cursor<'_>) -> Result<Access, String> {
    match cursor.field()? {
        "RW" => Ok(Access::ReadWrite),
        "R" => Ok(Access::ReadOnly),
        other => Err(format!("access is not RW or R: {other:?}")),
    }
}

fn member_kind(cursor: &mut Cursor<'_>) -> Result<MemberKind, String> {
    match cursor.field()? {
        "V" => Ok(MemberKind::Variable),
        "P" => Ok(MemberKind::Property),
        other => Err(format!("kind is not V or P: {other:?}")),
    }
}

fn variable_row(cursor: &mut Cursor<'_>) -> Result<Variable, String> {
    let name = cursor.field()?.to_owned();
    let type_name = cursor.field()?.to_owned();
    let class = match cursor.field()? {
        "?" => None,
        class => Some(class.to_owned()),
    };
    Ok(Variable {
        name,
        type_name,
        class,
        kind: member_kind(cursor)?,
        extent: cursor.number("the extent")?,
        access: access(cursor)?,
        value: cursor.value()?,
    })
}

fn parameter_row(cursor: &mut Cursor<'_>) -> Result<Parameter, String> {
    let mode = match cursor.field()? {
        "INPUT" => ParameterMode::Input,
        "OUTPUT" => ParameterMode::Output,
        "INPUT-OUTPUT" => ParameterMode::InputOutput,
        other => ParameterMode::Other(other.to_owned()),
    };
    Ok(Parameter {
        mode,
        name: cursor.field()?.to_owned(),
        type_name: cursor.field()?.to_owned(),
        extent: cursor.number("the extent")?,
        access: access(cursor)?,
        value: cursor.value()?,
    })
}

fn named_kind_row(cursor: &mut Cursor<'_>) -> Result<NamedKind, String> {
    Ok(NamedKind {
        name: cursor.field()?.to_owned(),
        kind: cursor.field()?.to_owned(),
    })
}

// `MSG_FIELDS;<buffer>;` and a row for each field.
fn fields(payload: &str) -> Result<Reply, String> {
    let mut cursor = Cursor::new(payload);
    let buffer = cursor.field()?.to_owned();
    let fields = rows_of(&mut cursor, field_row)?;
    Ok(Reply::Fields { buffer, fields })
}

fn field_row(cursor: &mut Cursor<'_>) -> Result<Field, String> {
    Ok(Field {
        name: cursor.field()?.to_owned(),
        type_name: cursor.field()?.to_owned(),
        access: access(cursor)?,
        value: cursor.value()?,
    })
}

// `MSG_ARRAY;<name>;` and a row `<index>;W;<value>;` for each item.
fn array(payload: &str) -> Result<Reply, String> {
    let mut cursor = Cursor::new(payload);
    let name = cursor.field()?.to_owned();
    let items = rows_of(&mut cursor, array_row)?;
    Ok(Reply::Array { name, items })
}

fn array_row(cursor: &mut Cursor<'_>) -> Result<ArrayItem, String> {
    Ok(ArrayItem {
        index: cursor.number("the index")?,
        marker: cursor.field()?.to_owned(),
        value: cursor.value()?,
    })
}

fn watchpoint_row(cursor: &mut Cursor<'_>) -> Result<Watchpoint, String> {
    Ok(Watchpoint {
        number: cursor.number("the watch number")?,
        expression: cursor.field()?.to_owned(),
        type_name: cursor.field()?.to_owned(),
        flag: cursor.field()?.to_owned(),
        access: access(cursor)?,
        value: cursor.value()?,
    })
}

// `MSG_CLASSINFO;<depth>;<expression>;<class>;<Y|N>;<base or NULL>;` and six fields for each
// member the class declares, then a line feed.
fn class_info(payload: &str) -> Result<ClassInfo, String> {
    let mut cursor = Cursor::new(payload);
    let depth = cursor.number("the depth")?;
    let expression = cursor.field()?.to_owned();
    let class = cursor.field()?.to_owned();
    let has_base = cursor.flag("the base flag")?;
    let base_name = cursor.field()?;
    let base = has_base.then(|| base_name.to_owned());
    let mut members = Vec::new();
    // Each member reads at least six bytes.
    for _ in 0..=cursor.rest().len() {
        if cursor.at_end() || cursor.peek() == Some('\n') {
            cursor.end_row()?;
            cursor.skip_line_breaks();
            if !cursor.at_end() {
                return Err("text after the members".to_owned());
            }
            return Ok(ClassInfo {
                depth,
                expression,
                class,
                base,
                members,
            });
        }
        members.push(class_member(&mut cursor)?);
    }
    Err("members do not end".to_owned())
}

fn class_member(cursor: &mut Cursor<'_>) -> Result<ClassMember, String> {
    Ok(ClassMember {
        kind: member_kind(cursor)?,
        name: cursor.field()?.to_owned(),
        type_name: cursor.field()?.to_owned(),
        visibility: match cursor.field()? {
            "1" => Visibility::Public,
            "2" => Visibility::Protected,
            "4" => Visibility::Private,
            other => return Err(format!("access code is not 1, 2 or 4: {other:?}")),
        },
        access: access(cursor)?,
        value: cursor.value()?,
    })
}

impl StackFrame {
    /// The file and line to show in an editor: an include file and its own line inside an
    /// include. `unit` stays the parent.
    #[must_use]
    pub fn source(&self) -> (&str, u32) {
        (&self.source_file, self.source_line)
    }
}

impl fmt::Display for ParseError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        let shown: String = self.frame.chars().take(160).collect();
        let cut = if shown.len() < self.frame.len() {
            "..."
        } else {
            ""
        };
        match &self.reason {
            ParseReason::UnknownFrame => write!(out, "unknown frame {shown:?}{cut}"),
            ParseReason::Malformed { code, detail } => {
                write!(out, "malformed {code}: {detail} in {shown:?}{cut}")
            }
            ParseReason::Undecodable(error) => write!(out, "{error} in {shown:?}{cut}"),
        }
    }
}

impl std::error::Error for ParseError {}
