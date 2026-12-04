//! What the built-in class tests share: the configurations, the synthetic
//! workspace classes, the programs whose findings `oxabl check` and `oxabl lsp`
//! must agree on (each row with the finding it gives, or the word "silent"),
//! and the harness that runs the binary and reads its findings.
//!
//! The steps of `docs/design/builtin-classes-steps.md` add their rows here as
//! they build the feature: this file holds the rows of the type symbols and the
//! class lattice (step 1), the rows of the members (step 2) and the rows of the calls that no
//! overload takes and of the member names that a type does not have (step 5).
//!
//! Variable names are chosen on purpose: `oF` and `oN` lex as the keywords `OF`
//! and `ON`, so no variable has such a name.

use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

use serde_json::Value;
use tempfile::TempDir;

/// One finding: the trimmed text of its line, its message and the text of its span.
pub type Finding = (String, String, String);

pub const CONFIG: &str = "[workspace]\nname = \"builtins\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

pub const CONFIG_STRICT: &str = "[workspace]\nname = \"builtins\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.lint]\nenable = [\"strict.calls\"]\n";

pub const CONFIG_NO_SOURCES: &str = "[workspace]\nname = \"builtins\"\n";

pub const CONFIG_NO_SOURCES_STRICT: &str = "[workspace]\nname = \"builtins\"\n\
    [workspace.lint]\nenable = [\"strict.calls\"]\n";

const THING: &str = r#"CLASS app.Thing:
    DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET. SET.
END CLASS.
"#;

const NAMED: &str = r#"CLASS app.Named:
    METHOD PUBLIC OVERRIDE CHARACTER ToString():
        RETURN "n".
    END METHOD.
END CLASS.
"#;

const ORDER_ERROR: &str = r#"CLASS app.OrderError INHERITS Progress.Lang.AppError:
    DEFINE PUBLIC PROPERTY OrderNum AS INTEGER NO-UNDO GET. SET.
    CONSTRUCTOR PUBLIC OrderError(INPUT pcMsg AS CHARACTER):
        SUPER(pcMsg, 0).
    END CONSTRUCTOR.
    METHOD PUBLIC CHARACTER Describe():
        RETURN "order " + STRING(OrderNum).
    END METHOD.
END CLASS.
"#;

const ORPHAN_ERROR: &str = r#"CLASS app.OrphanError INHERITS app.Missing:
    METHOD PUBLIC CHARACTER Describe():
        RETURN "orphan".
    END METHOD.
END CLASS.
"#;

const ERROR_USER: &str = r#"CLASS app.ErrorUser INHERITS Progress.Lang.AppError:
    METHOD PUBLIC VOID Check():
        DEFINE VARIABLE l AS LOGICAL NO-UNDO.
        DEFINE VARIABLE c AS CHARACTER NO-UNDO.
        l = THIS-OBJECT:GetMessage(1).
        c = THIS-OBJECT:GetMessage(1).
        l = SUPER:GetMessage(1).
        l = GetMessage(1).
        l = NumMessages.
        MESSAGE NumMessagez.
        MESSAGE l c.
    END METHOD.
END CLASS.
"#;

const ISHAPE: &str = r#"INTERFACE app.IShape:
    METHOD PUBLIC DECIMAL Area().
END INTERFACE.
"#;

const FILES: &[(&str, &str)] = &[
    ("app/Thing.cls", THING),
    ("app/Named.cls", NAMED),
    ("app/OrderError.cls", ORDER_ERROR),
    ("app/OrphanError.cls", ORPHAN_ERROR),
    ("app/ErrorUser.cls", ERROR_USER),
    ("app/IShape.cls", ISHAPE),
];

/// A temporary workspace with the files every case has.
pub struct Workspace {
    _dir: TempDir,
    pub root: PathBuf,
}

impl Workspace {
    /// The workspace with `config` as its `oxabl.toml` (none when `None`).
    pub fn new(config: Option<&str>) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().to_path_buf();
        let ws = Workspace { _dir: dir, root };
        for (name, text) in FILES {
            ws.write(name, text);
        }
        if let Some(config) = config {
            ws.write("oxabl.toml", config);
        }
        ws
    }

    pub fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }

    /// Write or replace `name` below the root.
    pub fn write(&self, name: &str, text: &str) {
        let path: &Path = &self.path(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
}

// ---------------------------------------------------------------------------
// Messages
// ---------------------------------------------------------------------------

pub fn mismatch(from: &str, to: &str) -> String {
    format!("type mismatch: cannot assign `{from}` to `{to}`")
}

pub fn finding(line: &str, message: String, span: &str) -> Finding {
    (line.to_string(), message, span.to_string())
}

// ---------------------------------------------------------------------------
// Rows
// ---------------------------------------------------------------------------

/// One line of a program and what `LINT0004` says about it.
pub struct Row {
    pub line: &'static str,
    /// `(message, span text)`; none for a silent row.
    pub finding: Option<(String, &'static str)>,
    /// The finding needs the workspace classes: it is silent with no search path.
    pub needs_sources: bool,
}

pub fn silent(line: &'static str) -> Row {
    Row {
        line,
        finding: None,
        needs_sources: false,
    }
}

pub fn mismatch_row(line: &'static str, from: &str, to: &str, span: &'static str) -> Row {
    Row {
        line,
        finding: Some((mismatch(from, to), span)),
        needs_sources: false,
    }
}

impl Row {
    pub fn sources(mut self) -> Row {
        self.needs_sources = true;
        self
    }
}

/// The findings of `rows` in order. A row that needs the workspace classes is
/// left out when `sources` is false.
pub fn lint0004_of(rows: &[Row], sources: bool) -> Vec<Finding> {
    rows.iter()
        .filter(|row| sources || !row.needs_sources)
        .filter_map(|row| {
            row.finding
                .as_ref()
                .map(|(message, span)| (row.line.to_string(), message.clone(), span.to_string()))
        })
        .collect()
}

pub fn program(decls: &str, rows: &[Row], tail: &str) -> String {
    let mut text = decls.to_string();
    for row in rows {
        text.push_str(row.line);
        text.push('\n');
    }
    text.push_str(tail);
    text
}

// ---------------------------------------------------------------------------
// Step 1. Values of a built-in class: the type symbols and the lattice
// ---------------------------------------------------------------------------

const TYPES_DECLS: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
    DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\n\
    DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
    DEFINE VARIABLE oThing AS app.Thing NO-UNDO.\n\
    DEFINE VARIABLE oNamed AS app.Named NO-UNDO.\n\
    DEFINE VARIABLE oList AS Progress.Collections.List<OpenEdge.Core.String> NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n";

const TYPES_TAIL: &str = "MESSAGE oErr oJson oStr oObj oThing oNamed oList i c.\n";

/// The assignments of a value of a built-in class: the class lattice, with no
/// member in sight.
pub fn types_rows() -> Vec<Row> {
    let bad = mismatch_row;
    vec![
        // A class is never an `INTEGER`; the name is the documented one.
        bad("i = oErr.", "Progress.Lang.AppError", "INTEGER", "i"),
        bad("c = oStr.", "OpenEdge.Core.String", "CHARACTER", "c"),
        bad(
            "i = NEW Progress.Lang.AppError().",
            "Progress.Lang.AppError",
            "INTEGER",
            "i",
        ),
        bad("oErr = i.", "INTEGER", "Progress.Lang.AppError", "oErr"),
        // `Progress.Lang.Object` is the top of every chain.
        silent("oObj = NEW Progress.Lang.AppError()."),
        silent("oObj = oErr."),
        silent("oObj = oStr."),
        silent("oObj = oJson."),
        silent("oObj = oThing."),
        silent("oObj = NEW app.Thing()."),
        // Two built-in classes: the rows of the catalog.
        bad(
            "oJson = NEW OpenEdge.Core.String().",
            "OpenEdge.Core.String",
            "Progress.Json.ObjectModel.JsonObject",
            "oJson",
        ),
        bad(
            "oJson = oStr.",
            "OpenEdge.Core.String",
            "Progress.Json.ObjectModel.JsonObject",
            "oJson",
        ),
        // A built-in class never widens to a class of the workspace, and a class of the
        // workspace that does not inherit it never widens to a built-in class.
        bad(
            "oThing = oErr.",
            "Progress.Lang.AppError",
            "app.thing",
            "oThing",
        )
        .sources(),
        bad(
            "oErr = oThing.",
            "app.thing",
            "Progress.Lang.AppError",
            "oErr",
        )
        .sources(),
        // A generic type has no type.
        silent("oList = oStr."),
        silent("oStr = oList."),
        silent("i = oList."),
    ]
}

pub fn types_program() -> String {
    program(TYPES_DECLS, &types_rows(), TYPES_TAIL)
}

const ERRORS_DECLS: &str = "DEFINE VARIABLE oOE AS app.OrderError NO-UNDO.\n\
    DEFINE VARIABLE oPE AS Progress.Lang.ProError NO-UNDO.\n\
    DEFINE VARIABLE oEI AS Progress.Lang.Error NO-UNDO.\n\
    DEFINE VARIABLE oSys AS Progress.Lang.SysError NO-UNDO.\n\
    DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
    DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n";

const ERRORS_TAIL: &str = "DO ON ERROR UNDO, LEAVE:\n    i = 1.\n    CATCH e AS Progress.Lang.Error:\n        \
    i = e.\n        oObj = e.\n        oSys = e.\n        oEI = e.\n    \
    END CATCH.\nEND.\nMESSAGE oOE oPE oEI oSys oErr oObj oJson i.\n";

/// A class of the workspace that inherits a built-in class climbs into the catalog.
pub fn errors_rows() -> Vec<Row> {
    let bad = mismatch_row;
    vec![
        silent("oEI = oOE."),
        silent("oPE = oOE."),
        silent("oErr = oOE."),
        silent("oObj = oOE."),
        bad(
            "oSys = oOE.",
            "app.ordererror",
            "Progress.Lang.SysError",
            "oSys",
        ),
        bad(
            "oJson = oOE.",
            "app.ordererror",
            "Progress.Json.ObjectModel.JsonObject",
            "oJson",
        ),
        bad(
            "oOE = NEW Progress.Lang.AppError().",
            "Progress.Lang.AppError",
            "app.ordererror",
            "oOE",
        ),
        bad(
            "oErr = oSys.",
            "Progress.Lang.SysError",
            "Progress.Lang.AppError",
            "oErr",
        ),
        silent("oEI = oSys."),
        silent("oPE = NEW Progress.Lang.AppError()."),
    ]
}

/// The `CATCH` rows of `errors.p`, after the others: the variable of a `CATCH` has the
/// type of its class.
pub fn errors_catch_rows() -> Vec<Row> {
    vec![
        mismatch_row("i = e.", "Progress.Lang.Error", "INTEGER", "i"),
        silent("oObj = e."),
        mismatch_row(
            "oSys = e.",
            "Progress.Lang.Error",
            "Progress.Lang.SysError",
            "oSys",
        ),
        silent("oEI = e."),
    ]
}

pub fn errors_program() -> String {
    program(ERRORS_DECLS, &errors_rows(), ERRORS_TAIL)
}

/// The complete `LINT0004` list of `errors.p`. `oOE` is a workspace class, so its
/// rows need the search path.
pub fn errors_lint0004() -> Vec<Finding> {
    let mut all = lint0004_of(&errors_rows(), true);
    all.extend(lint0004_of(&errors_catch_rows(), true));
    all
}

// ---------------------------------------------------------------------------
// Step 2. Members of a built-in class
// ---------------------------------------------------------------------------

const MEMBERS_DECLS: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
    DEFINE VARIABLE oHold AS Ccs.Common.Support.ICharacterArrayHolder NO-UNDO.\n\
    DEFINE VARIABLE oBucket AS OpenEdge.Core.ByteBucket NO-UNDO.\n\
    DEFINE VARIABLE oArr AS OpenEdge.Core.Collections.Array NO-UNDO.\n\
    DEFINE VARIABLE oCfg AS OpenEdge.Security.Provider.ProviderConfig NO-UNDO.\n\
    DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\n\
    DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
    DEFINE VARIABLE oShape AS app.IShape NO-UNDO.\n\
    DEFINE VARIABLE oThing AS app.Thing NO-UNDO.\n\
    DEFINE VARIABLE oNamed AS app.Named NO-UNDO.\n\
    DEFINE VARIABLE oOE AS app.OrderError NO-UNDO.\n\
    DEFINE VARIABLE mp AS MEMPTR NO-UNDO.\n\
    DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    DEFINE VARIABLE l AS LOGICAL NO-UNDO.\n";

const MEMBERS_TAIL: &str =
    "MESSAGE oErr oJson oHold oBucket oArr oCfg oStr oObj oShape oThing oNamed oOE mp lc i c l.\n";

/// The members of a value of a built-in class, of an interface and of a class of the workspace
/// that inherits a built-in class: the type that the catalog gives each member shows through
/// the `LINT0004` finding of an assignment.
pub fn members_rows() -> Vec<Row> {
    let bad = mismatch_row;
    vec![
        // A method and a property of the class itself and of its ancestors.
        bad("l = oErr:GetMessage(1).", "CHARACTER", "LOGICAL", "l"),
        bad("l = oErr:NumMessages.", "INTEGER", "LOGICAL", "l"),
        bad("l = oErr:ReturnValue.", "CHARACTER", "LOGICAL", "l"),
        bad(
            "i = oJson:GetCharacter(\"a\").",
            "CHARACTER",
            "INTEGER",
            "i",
        ),
        bad("i = oJson:Has(\"a\").", "LOGICAL", "INTEGER", "i"),
        // The arguments pick the candidates that they can take: a class never converts to
        // `CHARACTER`, so no candidate is left.
        silent("l = oJson:GetCharacter(oObj)."),
        // A method that returns an `EXTENT` and a property that holds one are arrays.
        bad(
            "c = oJson:GetNames().",
            "CHARACTER EXTENT",
            "CHARACTER",
            "c",
        ),
        bad("c = oHold:Value.", "CHARACTER EXTENT", "CHARACTER", "c"),
        // A `MEMPTR` is the primitive, never the class `OpenEdge.Core.Memptr`.
        bad("i = oBucket:Value.", "MEMPTR", "INTEGER", "i"),
        silent("oBucket:PutBytes(mp)."),
        // A `PROTECTED` member is not reached through an instance.
        bad("l = oArr:Size.", "INTEGER", "LOGICAL", "l"),
        silent("l = oArr:Length."),
        // A type that does not load has members with no type.
        silent("l = oCfg:FileCheckInterval."),
        // A type that does not give every member it has at run time (`OpenEdge.Core.String`,
        // `Progress.Lang.Class`) types no method, because another overload may be the one. A
        // property of it keeps its type.
        silent("l = oStr:ToString()."),
        bad("l = oStr:Value.", "LONGCHAR", "LOGICAL", "l"),
        silent("l = Progress.Lang.Class:GetClass(\"x\")."),
        // `Progress.Lang.Object` is the last level of every class and interface.
        bad("l = oObj:ToString().", "CHARACTER", "LOGICAL", "l"),
        bad("l = oShape:ToString().", "CHARACTER", "LOGICAL", "l").sources(),
        bad("l = oThing:ToString().", "CHARACTER", "LOGICAL", "l").sources(),
        bad("l = oNamed:ToString().", "CHARACTER", "LOGICAL", "l").sources(),
        // A class of the workspace with a built-in ancestor: its own members and the built-in
        // levels.
        bad("l = oOE:GetMessage(1).", "CHARACTER", "LOGICAL", "l").sources(),
        bad("l = oOE:NumMessages.", "INTEGER", "LOGICAL", "l").sources(),
        bad("l = oOE:OrderNum.", "INTEGER", "LOGICAL", "l").sources(),
        bad("l = oOE:Describe().", "CHARACTER", "LOGICAL", "l").sources(),
        // A member that the built-in class does not have.
        silent("l = oErr:NoSuchMember."),
        silent("l = oErr:NoSuchMethod(1)."),
        // An enum value is a static property of the enum, and the methods of an enum value
        // come from `Progress.Lang.Enum`.
        bad(
            "l = Progress.ApplicationServer.AdapterTypes:SOAP.",
            "Progress.ApplicationServer.AdapterTypes",
            "LOGICAL",
            "l",
        ),
        bad(
            "l = OpenEdge.Core.HashAlgorithmEnum:SHA-256:GetValue().",
            "INT64",
            "LOGICAL",
            "l",
        ),
    ]
}

pub fn members_program() -> String {
    program(MEMBERS_DECLS, &members_rows(), MEMBERS_TAIL)
}

/// The complete `LINT0004` list of `members.p`, or of `members.p` with no search path.
pub fn members_lint0004(sources: bool) -> Vec<Finding> {
    lint0004_of(&members_rows(), sources)
}

/// The rows of the class `app.ErrorUser` of the workspace (`INHERITS Progress.Lang.AppError`):
/// the built-in members through `THIS-OBJECT`, `SUPER` and a bare name. `MESSAGE NumMessagez`
/// is the one name that no level has.
pub fn error_user_lint() -> (Vec<Finding>, Vec<Finding>) {
    let message = |line: &str, from: &str, to: &str| finding(line, mismatch(from, to), "l");
    (
        vec![
            message("l = THIS-OBJECT:GetMessage(1).", "CHARACTER", "LOGICAL"),
            message("l = SUPER:GetMessage(1).", "CHARACTER", "LOGICAL"),
            message("l = GetMessage(1).", "CHARACTER", "LOGICAL"),
            message("l = NumMessages.", "INTEGER", "LOGICAL"),
        ],
        vec![finding(
            "MESSAGE NumMessagez.",
            "undefined symbol `NumMessagez`".to_string(),
            "NumMessagez",
        )],
    )
}

// ---------------------------------------------------------------------------
// Calls that no overload takes, and members that a type does not have
// ---------------------------------------------------------------------------

fn arguments(n: usize) -> String {
    match n {
        1 => "1 argument".to_string(),
        n => format!("{n} arguments"),
    }
}

pub fn no_overload_count(class: &str, member: &str, n: usize) -> String {
    format!("no overload of `{class}:{member}` takes {}", arguments(n))
}

pub fn no_overload_types(class: &str, member: &str, types: &[&str]) -> String {
    let types: Vec<String> = types.iter().map(|t| format!("`{t}`")).collect();
    format!(
        "no overload of `{class}:{member}` takes arguments of these types: {}",
        types.join(", ")
    )
}

pub fn no_overload_mode(class: &str, member: &str, position: usize, mode: &str) -> String {
    format!(
        "no overload of `{class}:{member}` takes a constant as argument {position}: \
         the parameter is {mode} and wants a variable"
    )
}

pub fn no_constructor(class: &str, n: usize) -> String {
    format!("no constructor of `{class}` takes {}", arguments(n))
}

pub fn no_member(class: &str, name: &str) -> String {
    format!("built-in type `{class}` has no member `{name}`")
}

const CALLS_DECLS: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
    DEFINE VARIABLE oArr AS Progress.Json.ObjectModel.JsonArray NO-UNDO.\n\
    DEFINE VARIABLE oIn AS Progress.IO.InputStream NO-UNDO.\n\
    DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\n\
    DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
    DEFINE VARIABLE oCls AS Progress.Lang.Class NO-UNDO.\n\
    DEFINE VARIABLE oH AS OpenEdge.Core.IOModeHelper NO-UNDO.\n\
    DEFINE VARIABLE oList AS Progress.Collections.List<OpenEdge.Core.String> NO-UNDO.\n";

const CALLS_DECL_OE: &str = "DEFINE VARIABLE oOE AS app.OrderError NO-UNDO.\n";

const CALLS_DECLS_END: &str = "DEFINE VARIABLE i64 AS INT64 NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n";

const CALLS_TAIL: &str = "DO ON ERROR UNDO, LEAVE:\n    lc = \"x\".\n    CATCH e AS Progress.Lang.Error:\n        \
    MESSAGE e:GetMessage().\n    END CATCH.\nEND.\n";

/// What a row of `calls.p` says: nothing, a `CL006` finding or a `CL007` finding.
pub enum Call {
    None,
    /// The message and the span text.
    Cl006(String, &'static str),
    Cl007(String, &'static str),
}

pub struct CallRow {
    pub line: &'static str,
    pub call: Call,
    /// The row uses `oOE` (a class of the workspace): it needs the declaration of `oOE`.
    pub oe: bool,
}

fn quiet(line: &'static str) -> CallRow {
    CallRow {
        line,
        call: Call::None,
        oe: false,
    }
}

fn cl006(line: &'static str, message: String, span: &'static str) -> CallRow {
    CallRow {
        line,
        call: Call::Cl006(message, span),
        oe: false,
    }
}

fn cl007(line: &'static str, message: String, span: &'static str) -> CallRow {
    CallRow {
        line,
        call: Call::Cl007(message, span),
        oe: false,
    }
}

/// The rows of `calls.p`. A row is a call or a member name of a built-in type; the rows that say
/// nothing are the facts that oxabl does not know.
pub fn calls_rows() -> Vec<CallRow> {
    let app_error = "Progress.Lang.AppError";
    let json = "Progress.Json.ObjectModel.JsonObject";
    let profiler = "Progress.Profiler.MemoryProfiler";
    let stream = "Progress.IO.InputStream";
    let oe = |mut row: CallRow| {
        row.oe = true;
        row
    };
    vec![
        // The count.
        cl006(
            "MESSAGE oErr:GetMessage(1, 2).",
            no_overload_count(app_error, "GetMessage", 2),
            "oErr:GetMessage(1, 2)",
        ),
        cl006(
            "MESSAGE oErr:GetMessage().",
            no_overload_count(app_error, "GetMessage", 0),
            "oErr:GetMessage()",
        ),
        quiet("MESSAGE oErr:GetMessage(1)."),
        cl006(
            "oErr:AddMessage(\"x\").",
            no_overload_count(app_error, "AddMessage", 1),
            "oErr:AddMessage(\"x\")",
        ),
        quiet("oErr:AddMessage(\"x\", 1)."),
        cl006(
            "MESSAGE oJson:GetCharacter(\"a\", \"b\", \"c\").",
            no_overload_count(json, "GetCharacter", 3),
            "oJson:GetCharacter(\"a\", \"b\", \"c\")",
        ),
        cl006(
            "MESSAGE oObj:Equals(1, 2).",
            no_overload_count("Progress.Lang.Object", "Equals", 2),
            "oObj:Equals(1, 2)",
        ),
        cl006(
            "MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(c, c).",
            no_overload_count(profiler, "GetOutputFileName", 2),
            "Progress.Profiler.MemoryProfiler:GetOutputFileName(c, c)",
        ),
        // The types: a family that never converts. A narrowing, `?` and a type that oxabl does
        // not know leave the overload possible.
        cl006(
            "MESSAGE oErr:GetMessage(\"1\").",
            no_overload_types(app_error, "GetMessage", &["CHARACTER"]),
            "oErr:GetMessage(\"1\")",
        ),
        cl006(
            "MESSAGE oErr:GetMessage(oJson).",
            no_overload_types(app_error, "GetMessage", &[json]),
            "oErr:GetMessage(oJson)",
        ),
        quiet("MESSAGE oErr:GetMessage(i64)."),
        quiet("MESSAGE oErr:GetMessage(?)."),
        quiet("MESSAGE oErr:GetMessage(1.5)."),
        cl006(
            "MESSAGE oJson:Add(\"k\", oObj).",
            no_overload_types(json, "Add", &["CHARACTER", "Progress.Lang.Object"]),
            "oJson:Add(\"k\", oObj)",
        ),
        quiet("MESSAGE oJson:Add(\"k\", oArr)."),
        quiet("MESSAGE oJson:Add(\"k\", 1)."),
        // `NEW`.
        cl006(
            "oErr = NEW Progress.Lang.AppError(\"a\", 1, 2).",
            no_constructor(app_error, 3),
            "NEW Progress.Lang.AppError(\"a\", 1, 2)",
        ),
        cl006(
            "oErr = NEW Progress.Lang.AppError(oJson).",
            format!("no constructor of `{app_error}` takes arguments of these types: `{json}`"),
            "NEW Progress.Lang.AppError(oJson)",
        ),
        quiet("oErr = NEW Progress.Lang.AppError()."),
        quiet("oErr = NEW Progress.Lang.AppError(\"a\")."),
        quiet("oErr = NEW Progress.Lang.AppError(\"a\", 1)."),
        // A constant at an `OUTPUT` position.
        cl006(
            "MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(\"x\").",
            no_overload_mode(profiler, "GetOutputFileName", 1, "OUTPUT"),
            "Progress.Profiler.MemoryProfiler:GetOutputFileName(\"x\")",
        ),
        quiet("MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(c)."),
        cl006(
            "oIn:Read(\"x\", \"y\").",
            no_overload_mode(stream, "Read", 2, "OUTPUT"),
            "oIn:Read(\"x\", \"y\")",
        ),
        cl006(
            "oIn:Read(\"x\", -1).",
            no_overload_types(stream, "Read", &["CHARACTER", "INTEGER"]),
            "oIn:Read(\"x\", -1)",
        ),
        quiet("oIn:Read(\"x\", c)."),
        quiet("oIn:Read(\"x\", lc)."),
        // A member name that the type does not have, and one that it has.
        cl007(
            "MESSAGE oErr:GetMesage(1).",
            no_member(app_error, "GetMesage"),
            "GetMesage",
        ),
        cl007(
            "MESSAGE oErr:CallStak.",
            no_member(app_error, "CallStak"),
            "CallStak",
        ),
        quiet("MESSAGE oErr:CallStack."),
        quiet("MESSAGE oErr:NumMessages()."),
        quiet("MESSAGE oErr:ToString()."),
        cl007(
            "MESSAGE oObj:Lookup(\"x\").",
            no_member("Progress.Lang.Object", "Lookup"),
            "Lookup",
        ),
        cl007(
            "MESSAGE Progress.Json.ObjectModel.JsonDataType:Strings.",
            no_member("Progress.Json.ObjectModel.JsonDataType", "Strings"),
            "Strings",
        ),
        cl007(
            "MESSAGE OpenEdge.Net.UriSchemeEnum:nosuch.",
            no_member("OpenEdge.Net.UriSchemeEnum", "nosuch"),
            "nosuch",
        ),
        quiet("MESSAGE OpenEdge.Net.UriSchemeEnum:http."),
        // A type that does not give every member it has at run time is not judged: another
        // overload or member may be the one. A generic type has no type.
        quiet("MESSAGE oStr:ToString(1, 2)."),
        quiet("MESSAGE oStr:NoSuch()."),
        quiet("MESSAGE OpenEdge.Core.String:IsNullOrEmpty(lc, 1)."),
        quiet("MESSAGE oCls:Invoke(oObj, \"x\", 1, 2, 3, 4, 5, 6, 7, 8, 9)."),
        quiet("MESSAGE oCls:NoSuch()."),
        quiet("MESSAGE oList:NoSuch()."),
        // A member of the name of a member of `Progress.Lang.Object` does not hide it: the
        // type has a static `ToString` with 2 parameters and the object's `ToString()` too.
        quiet("MESSAGE oH:ToString()."),
        quiet("MESSAGE oH:Equals(oObj)."),
        cl006(
            "MESSAGE oH:ToString(1, 2, 3).",
            no_overload_count("OpenEdge.Core.IOModeHelper", "ToString", 3),
            "oH:ToString(1, 2, 3)",
        ),
        // A class of the workspace that inherits a built-in class is not judged.
        oe(quiet("MESSAGE oOE:GetMesage(1).")),
        oe(quiet("MESSAGE oOE:GetMessage(1, 2).")),
        // An include that did not expand may hold the argument.
        quiet("MESSAGE oErr:GetMessage({missing-arg.i})."),
    ]
}

/// `calls.p`, with the declaration and the rows of `oOE` when `with_oe`.
pub fn calls_program(with_oe: bool) -> String {
    let mut text = CALLS_DECLS.to_string();
    if with_oe {
        text.push_str(CALLS_DECL_OE);
    }
    text.push_str(CALLS_DECLS_END);
    for row in calls_rows().iter().filter(|row| with_oe || !row.oe) {
        text.push_str(row.line);
        text.push('\n');
    }
    text.push_str(CALLS_TAIL);
    text
}

/// The complete `CL006` and `CL007` lists of `calls.p`, in source order.
pub fn calls_findings(with_oe: bool) -> (Vec<Finding>, Vec<Finding>) {
    let (mut c6, mut c7) = (Vec::new(), Vec::new());
    for row in calls_rows().iter().filter(|row| with_oe || !row.oe) {
        match &row.call {
            Call::None => {}
            Call::Cl006(message, span) => c6.push(finding(row.line, message.clone(), span)),
            Call::Cl007(message, span) => c7.push(finding(row.line, message.clone(), span)),
        }
    }
    c6.push(finding(
        "MESSAGE e:GetMessage().",
        no_overload_count("Progress.Lang.Error", "GetMessage", 0),
        "e:GetMessage()",
    ));
    (c6, c7)
}

// ---------------------------------------------------------------------------
// The binary
// ---------------------------------------------------------------------------

/// The diagnostics of one `oxabl check --json` run of one file.
pub struct Report {
    source: String,
    diagnostics: Vec<Value>,
}

impl Report {
    /// The findings of `code`, sorted by position.
    pub fn findings(&self, code: &str) -> Vec<Finding> {
        let mut found: Vec<(u64, u64, Finding)> = self
            .diagnostics
            .iter()
            .filter(|d| d["code"] == code)
            .map(|d| {
                let start = d["span"]["start"].as_u64().unwrap();
                let end = d["span"]["end"].as_u64().unwrap();
                let line = d["start"]["line"].as_u64().unwrap();
                let text = self.source.lines().nth(line as usize - 1).unwrap().trim();
                (
                    line,
                    start,
                    (
                        text.to_string(),
                        d["message"].as_str().unwrap().to_string(),
                        self.source[start as usize..end as usize].to_string(),
                    ),
                )
            })
            .collect();
        found.sort_by_key(|(line, start, _)| (*line, *start));
        found.into_iter().map(|(.., finding)| finding).collect()
    }

    pub fn span_texts(&self, code: &str) -> Vec<String> {
        self.findings(code)
            .into_iter()
            .map(|(.., span)| span)
            .collect()
    }
}

/// `oxabl check --json --no-format file` in `ws`, killed after `limit`. Fails
/// when the file was not checked, when a member name after a colon is reported
/// as an undefined symbol, or when a type name is.
#[track_caller]
pub fn check_within(ws: &Workspace, file: &str, limit: Duration) -> Report {
    let mut child = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--json", "--no-format", file])
        .current_dir(&ws.root)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdout = child.stdout.take().unwrap();
    let mut stderr = child.stderr.take().unwrap();
    let out = std::thread::spawn(move || {
        let mut text = String::new();
        stdout.read_to_string(&mut text).ok();
        text
    });
    let err = std::thread::spawn(move || {
        let mut text = String::new();
        stderr.read_to_string(&mut text).ok();
        text
    });
    let deadline = Instant::now() + limit;
    loop {
        if child.try_wait().unwrap().is_some() {
            break;
        }
        if Instant::now() >= deadline {
            child.kill().unwrap();
            child.wait().unwrap();
            panic!("`oxabl check {file}` did not end within {limit:?}");
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    let stdout = out.join().unwrap();
    let stderr = err.join().unwrap();
    let json: Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{stdout}\nstderr:\n{stderr}"));
    let failures = json["failures"].as_array().expect("failures array");
    assert!(
        failures.is_empty(),
        "`{file}` was not checked: {failures:?}"
    );
    let report = Report {
        source: std::fs::read_to_string(ws.path(file)).unwrap(),
        diagnostics: json["diagnostics"]
            .as_array()
            .expect("diagnostics array")
            .clone(),
    };
    assert_no_member_lint0001(&report);
    assert_no_type_lint0001(&report);
    report
}

#[track_caller]
pub fn check(ws: &Workspace, file: &str) -> Report {
    check_within(ws, file, Duration::from_secs(120))
}

/// No `LINT0001` names a word that follows a colon in the source: a member is
/// never an undefined symbol.
#[track_caller]
fn assert_no_member_lint0001(report: &Report) {
    let bytes = report.source.as_bytes();
    let mut members = Vec::new();
    for (at, byte) in bytes.iter().enumerate() {
        if *byte == b':' && bytes.get(at + 1).is_some_and(|b| b.is_ascii_alphabetic()) {
            let word: String = report.source[at + 1..]
                .chars()
                .take_while(|c| c.is_ascii_alphanumeric() || *c == '-' || *c == '_')
                .collect();
            members.push(word);
        }
    }
    let wrong: Vec<_> = report
        .span_texts("LINT0001")
        .into_iter()
        .filter(|name| members.iter().any(|m| m.eq_ignore_ascii_case(name)))
        .collect();
    assert!(
        wrong.is_empty(),
        "LINT0001 names members as undefined symbols: {wrong:?}"
    );
}

/// No `LINT0001` names a type that the source writes after `AS`, `NEW` or
/// `USING`, or as the qualified receiver of a static member.
#[track_caller]
fn assert_no_type_lint0001(report: &Report) {
    let mut types: Vec<String> = Vec::new();
    for line in report.source.lines() {
        let words: Vec<&str> = line.split_whitespace().collect();
        for pair in words.windows(2) {
            if ["AS", "NEW", "USING"].contains(&pair[0].to_ascii_uppercase().as_str()) {
                types.push(type_word(pair[1]));
            }
        }
        for word in &words {
            if let Some(at) = word.find(':')
                && word[..at].contains('.')
            {
                types.push(type_word(&word[..at]));
            }
        }
    }
    let wrong: Vec<_> = report
        .span_texts("LINT0001")
        .into_iter()
        .filter(|name| {
            let name = type_word(name);
            types.iter().any(|t| t.eq_ignore_ascii_case(&name))
        })
        .collect();
    assert!(
        wrong.is_empty(),
        "LINT0001 names types as undefined symbols: {wrong:?}"
    );
}

/// A type as the source spells it, with the closing punctuation and the
/// generic arguments cut off.
fn type_word(word: &str) -> String {
    let word = word.split('<').next().unwrap_or(word);
    word.trim_end_matches(['.', '*', ')', ',']).to_string()
}

fn show(findings: &[Finding]) -> String {
    if findings.is_empty() {
        return "  (none)".to_string();
    }
    findings
        .iter()
        .map(|(line, message, span)| format!("  {line}  |  {message}  |  span `{span}`"))
        .collect::<Vec<_>>()
        .join("\n")
}

/// The complete list of the findings of `code` equals `expected`.
#[track_caller]
pub fn assert_findings(report: &Report, code: &str, expected: Vec<Finding>) {
    let actual = report.findings(code);
    assert!(
        actual == expected,
        "{code} findings differ.\nexpected:\n{}\nactual:\n{}",
        show(&expected),
        show(&actual)
    );
}

#[track_caller]
pub fn assert_lint0004(report: &Report, expected: Vec<Finding>) {
    assert_findings(report, "LINT0004", expected);
}

/// Write `text` as `name`, check it and compare its `LINT0004` list.
#[track_caller]
pub fn assert_program(ws: &Workspace, name: &str, text: &str, expected: Vec<Finding>) {
    ws.write(name, text);
    assert_lint0004(&check(ws, name), expected);
}
