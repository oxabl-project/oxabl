//! Class sources of the `OpenEdge.*` and `Ccs.*` types from the installation (go to definition,
//! peek, the type hierarchy and the hover), through `oxabl lsp` with a synthetic folder of
//! sources. Filled by step 11 of `docs/design/builtin-classes-steps.md`. It uses the helpers of
//! `common/builtin_classes_ws.rs`.
//!
//! The folder holds files that stand in for the shipped classes: they hold no Progress text. A
//! test that must show that no other file is read lays a named pipe where such a file would
//! be: a read of it is an `open`, and the writer end that the test holds sees it.

use std::fs;
#[cfg(unix)]
use std::fs::OpenOptions;
#[cfg(unix)]
use std::os::unix::fs::OpenOptionsExt;
use std::path::{Path, PathBuf};
#[cfg(unix)]
use std::process::Command;
#[cfg(unix)]
use std::sync::Arc;
#[cfg(unix)]
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
#[cfg(unix)]
use std::thread::{self, JoinHandle};

use serde_json::{Value, json};
use tempfile::TempDir;

use crate::session::{Launch, Session, file_uri, uri_path};

/// The class `OpenEdge.Core.String` as the folder holds it: a stand-in with the doc comment forms
/// the shipped sources use, and with members of the catalog missing (`Value`, `Trim`).
const STRING_CLS: &str = r#"/* A stand-in for a shipped class. */
CLASS OpenEdge.Core.String:
    /* Gives the text of the object.

       @return CHARACTER The text */
    METHOD PUBLIC OVERRIDE CHARACTER ToString():
        RETURN "".
    END METHOD.

    /*------------------------------------------------------------------
      Purpose: Tells whether the text is quoted.
    ------------------------------------------------------------------*/
    METHOD PUBLIC STATIC LOGICAL IsQuoted(INPUT pcValue AS LONGCHAR):
        RETURN FALSE.
    END METHOD.

    // Tells whether the text is quoted with this character.
    @Note.
    METHOD PUBLIC STATIC LOGICAL IsQuoted(INPUT pcValue AS LONGCHAR, INPUT pcQuote AS CHARACTER):
        RETURN FALSE.
    END METHOD.

    /* A comment that a blank line parts from its method. */

    METHOD PUBLIC VOID Trim():
    END METHOD.

    DEFINE PUBLIC PROPERTY Size AS INT64 NO-UNDO GET. PRIVATE SET.
END CLASS.
"#;

/// `Ccs.Common.IManager`, an interface of the catalog with two methods.
const MANAGER_CLS: &str = r#"INTERFACE Ccs.Common.IManager:
    /* Starts the manager. */
    METHOD PUBLIC VOID initialize().

    METHOD PUBLIC VOID dispose().
END INTERFACE.
"#;

const PROGRAM: &str = r#"DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.
DEFINE VARIABLE c AS CHARACTER NO-UNDO.
DEFINE VARIABLE l AS LOGICAL NO-UNDO.
oStr = NEW OpenEdge.Core.String("x").
c = oStr:ToString().
l = OpenEdge.Core.String:IsQuoted("a").
MESSAGE oStr:Size oStr:Value.
oStr:Trim().
MESSAGE c l.
"#;

/// A class of the workspace that implements a built-in interface and overrides a method of
/// `Progress.Lang.Object`.
const MANAGER_CLASS: &str = r#"CLASS app.Mgr IMPLEMENTS Ccs.Common.IManager:
    METHOD PUBLIC VOID initialize():
    END METHOD.

    METHOD PUBLIC VOID dispose():
    END METHOD.

    METHOD PUBLIC OVERRIDE CHARACTER ToString():
        RETURN "mgr".
    END METHOD.
END CLASS.
"#;

/// A class with no type of the installation in its header.
const PLAIN_CLASS: &str = r#"CLASS app.Plain:
    METHOD PUBLIC OVERRIDE CHARACTER ToString():
        RETURN "plain".
    END METHOD.
END CLASS.
"#;

/// A program with no built-in type of the installation: only `Progress.*` types, which have no
/// source, and its own class.
const PLAIN_PROGRAM: &str = r#"DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
DEFINE VARIABLE oPlain AS app.Plain NO-UNDO.
DEFINE VARIABLE c AS CHARACTER NO-UNDO.
oPlain = NEW app.Plain().
c = oPlain:ToString().
c = oErr:GetMessage(1).
MESSAGE c.
"#;

/// Where the class sources come from.
#[derive(Clone, Copy)]
enum Folder {
    /// `[workspace.sources].dlc` of `oxabl.toml`.
    Config,
    /// `OXABL_DLC_SOURCES`, with no `dlc` in `oxabl.toml`.
    Variable,
    /// Neither is set.
    None,
}

/// A workspace and a folder of class sources, each in a directory of its own.
struct Project {
    _root: TempDir,
    _dlc: TempDir,
    root: PathBuf,
    dlc: PathBuf,
    from: Folder,
}

impl Project {
    fn new(from: Folder, dlc_files: &[(&str, &str)], root_files: &[(&str, &str)]) -> Project {
        let root_dir = tempfile::tempdir().unwrap();
        let dlc_dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(root_dir.path()).unwrap();
        let dlc = oxabl_common::canonical_path(dlc_dir.path()).unwrap();
        let mut config = String::from(
            "[workspace]\nname = \"sources\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
        );
        if matches!(from, Folder::Config) {
            config.push_str(&format!("dlc = '{}'\n", dlc.display()));
        }
        let project = Project {
            _root: root_dir,
            _dlc: dlc_dir,
            root,
            dlc,
            from,
        };
        project.write_root("oxabl.toml", &config);
        for (name, text) in dlc_files {
            let path = project.dlc.join(name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        }
        for (name, text) in root_files {
            project.write_root(name, text);
        }
        project
    }

    fn write_root(&self, name: &str, text: &str) {
        let path = self.root.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }

    fn dlc_path(&self, name: &str) -> PathBuf {
        self.dlc.join(name)
    }

    /// A session over the workspace. The environment of the test run never reaches it: the
    /// variable is empty unless the project takes the folder from it.
    fn session(&self) -> Session {
        let dlc = self.dlc.display().to_string();
        let value = match self.from {
            Folder::Variable => dlc.as_str(),
            _ => "",
        };
        let env = [("OXABL_DLC_SOURCES", value)];
        let launch = Launch {
            env: &env,
            ..Launch::default()
        };
        Session::launch_with(&self.root, json!({"capabilities": {}}), launch, |_| {})
            .await_initialize()
            .0
    }
}

/// The byte of occurrence `nth` of `needle` in `text`.
#[track_caller]
fn nth(text: &str, needle: &str, nth: usize) -> usize {
    text.match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of `{needle}`"))
        .0
}

/// The UTF-16 `(line, character)` of byte `at` in `text`.
fn utf16_at(text: &str, at: usize) -> (u64, u64) {
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    let line = text[..at].matches('\n').count();
    let character = text[line_start..at].encode_utf16().count();
    (line as u64, character as u64)
}

/// The request parameters for the cursor one character into occurrence `occurrence` of `needle`.
fn at(file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    let (line, character) = utf16_at(text, nth(text, needle, occurrence) + 1);
    json!({
        "textDocument": {"uri": file_uri(file)},
        "position": {"line": line, "character": character}
    })
}

/// The range of `name` as it stands in the first `context` of `text`.
fn name_range(text: &str, context: &str, name: &str) -> Value {
    let start = nth(text, context, 0) + context.find(name).expect("name in context");
    let (line, character) = utf16_at(text, start);
    let (end_line, end_character) = utf16_at(text, start + name.len());
    json!({
        "start": {"line": line, "character": character},
        "end": {"line": end_line, "character": end_character}
    })
}

/// Checks that the `uri` of an answer names `file`, as a path: a server percent-encodes a Windows
/// drive colon, so the text of two URIs for one file can differ.
fn assert_uri(item: &Value, file: &Path) {
    let uri = item["uri"]
        .as_str()
        .unwrap_or_else(|| panic!("no uri in {item}"));
    assert_eq!(uri_path(uri), file, "{uri}");
}

fn location(file: &Path, range: Value) -> Value {
    json!({"uri": file_uri(file), "range": range})
}

/// The `result` of `method`; fails on an error.
#[track_caller]
fn ask(session: &mut Session, method: &str, params: Value) -> Value {
    let answer = session.request(method, params);
    assert!(
        answer.get("error").is_none(),
        "`{method}` gave an error: {}",
        answer["error"]
    );
    same_form(answer["result"].clone())
}

/// `value` with each `uri` written as `file_uri` writes it: a server percent-encodes a Windows
/// drive colon, so the text of two URIs for one file can differ.
fn same_form(value: Value) -> Value {
    match value {
        Value::Array(items) => Value::Array(items.into_iter().map(same_form).collect()),
        Value::Object(fields) => Value::Object(
            fields
                .into_iter()
                .map(|(key, field)| match field {
                    Value::String(uri) if key == "uri" && uri.starts_with("file:") => {
                        (key, Value::String(file_uri(&uri_path(&uri))))
                    }
                    other => (key, same_form(other)),
                })
                .collect(),
        ),
        other => other,
    }
}

#[track_caller]
fn definition(session: &mut Session, file: &Path, text: &str, needle: &str, nth: usize) -> Value {
    ask(
        session,
        "textDocument/definition",
        at(file, text, needle, nth),
    )
}

/// The markdown of the hover, or an empty text.
#[track_caller]
fn hover(session: &mut Session, file: &Path, text: &str, needle: &str, nth: usize) -> String {
    let result = ask(session, "textDocument/hover", at(file, text, needle, nth));
    result["contents"]["value"]
        .as_str()
        .unwrap_or_default()
        .to_string()
}

fn open_program(project: &Project, session: &mut Session) -> PathBuf {
    let program = project.path("use.p");
    session.open(&program, PROGRAM);
    program
}

// ---------------------------------------------------------------------------
// Go to definition
// ---------------------------------------------------------------------------

#[test]
fn go_to_definition_of_a_built_in_type_and_its_members_opens_the_class_file() {
    let project = Project::new(
        Folder::Config,
        &[("OpenEdge/Core/String.cls", STRING_CLS)],
        &[("use.p", PROGRAM)],
    );
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let file = project.dlc_path("OpenEdge/Core/String.cls");

    // The type, at its name in a declaration, a `NEW` and a type name before a static call.
    let class = location(
        &file,
        name_range(
            STRING_CLS,
            "CLASS OpenEdge.Core.String",
            "OpenEdge.Core.String",
        ),
    );
    for occurrence in 0..3 {
        assert_eq!(
            definition(
                &mut session,
                &program,
                PROGRAM,
                "OpenEdge.Core.String",
                occurrence
            ),
            json!([class]),
            "type name {occurrence}"
        );
    }

    // An instance method, a property and a static method with two overloads in the file.
    assert_eq!(
        definition(&mut session, &program, PROGRAM, "ToString", 0),
        json!([location(
            &file,
            name_range(STRING_CLS, "CHARACTER ToString(", "ToString")
        )])
    );
    assert_eq!(
        definition(&mut session, &program, PROGRAM, "Size", 0),
        json!([location(
            &file,
            name_range(STRING_CLS, "PROPERTY Size", "Size")
        )])
    );
    assert_eq!(
        definition(&mut session, &program, PROGRAM, "IsQuoted", 0),
        json!([
            location(
                &file,
                name_range(
                    STRING_CLS,
                    "LOGICAL IsQuoted(INPUT pcValue AS LONGCHAR)",
                    "IsQuoted"
                )
            ),
            location(
                &file,
                name_range(
                    STRING_CLS,
                    "LOGICAL IsQuoted(INPUT pcValue AS LONGCHAR, ",
                    "IsQuoted"
                )
            ),
        ])
    );
}

#[test]
fn a_member_that_the_catalog_has_and_the_file_does_not_show_has_no_location() {
    let project = Project::new(
        Folder::Config,
        &[("OpenEdge/Core/String.cls", STRING_CLS)],
        &[("use.p", PROGRAM)],
    );
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    // `Value` is a property of the catalog that the file does not declare.
    assert_eq!(
        definition(&mut session, &program, PROGRAM, "Value", 0),
        Value::Null
    );
    // `Trim` is declared, so the same file does give a location.
    assert_ne!(
        definition(&mut session, &program, PROGRAM, "Trim", 0),
        Value::Null
    );
}

#[test]
fn without_the_folder_or_the_file_a_built_in_name_has_no_location_and_no_error() {
    let cases: [(&str, Project); 3] = [
        (
            "no folder",
            Project::new(Folder::None, &[], &[("use.p", PROGRAM)]),
        ),
        (
            "a folder with no file for the type",
            Project::new(
                Folder::Config,
                &[("Ccs/Common/IManager.cls", MANAGER_CLS)],
                &[("use.p", PROGRAM)],
            ),
        ),
        (
            "a file that does not declare the type",
            Project::new(
                Folder::Config,
                &[("OpenEdge/Core/String.cls", MANAGER_CLS)],
                &[("use.p", PROGRAM)],
            ),
        ),
    ];
    for (name, project) in &cases {
        let mut session = project.session();
        let program = open_program(project, &mut session);
        for (needle, occurrence) in [
            ("OpenEdge.Core.String", 0),
            ("ToString", 0),
            ("IsQuoted", 0),
        ] {
            assert_eq!(
                definition(&mut session, &program, PROGRAM, needle, occurrence),
                Value::Null,
                "{name}: `{needle}`"
            );
        }
    }
}

#[test]
fn the_folder_can_come_from_the_environment() {
    let project = Project::new(
        Folder::Variable,
        &[("OpenEdge/Core/String.cls", STRING_CLS)],
        &[("use.p", PROGRAM)],
    );
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let file = project.dlc_path("OpenEdge/Core/String.cls");
    assert_eq!(
        definition(&mut session, &program, PROGRAM, "OpenEdge.Core.String", 0),
        json!([location(
            &file,
            name_range(
                STRING_CLS,
                "CLASS OpenEdge.Core.String",
                "OpenEdge.Core.String"
            )
        )])
    );
}

#[test]
fn a_workspace_class_of_the_same_name_wins() {
    let own = "CLASS OpenEdge.Core.String:\n    METHOD PUBLIC CHARACTER ToString():\n        \
               RETURN \"own\".\n    END METHOD.\nEND CLASS.\n";
    let project = Project::new(
        Folder::Config,
        &[("OpenEdge/Core/String.cls", STRING_CLS)],
        &[("use.p", PROGRAM), ("OpenEdge/Core/String.cls", own)],
    );
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let workspace_file = project.path("OpenEdge/Core/String.cls");
    assert_eq!(
        definition(&mut session, &program, PROGRAM, "OpenEdge.Core.String", 0),
        json!([location(
            &workspace_file,
            name_range(own, "CLASS OpenEdge.Core.String", "OpenEdge.Core.String")
        )])
    );
    assert_eq!(
        definition(&mut session, &program, PROGRAM, "ToString", 0),
        json!([location(
            &workspace_file,
            name_range(own, "CHARACTER ToString(", "ToString")
        )])
    );
    let text = hover(&mut session, &program, PROGRAM, "ToString", 0);
    assert!(!text.contains("Built-in"), "{text}");
    assert!(!text.contains("Gives the text"), "{text}");
}

#[test]
fn a_progress_type_has_no_source() {
    // A file at the path that a `Progress.*` type would have is never read as its source.
    let project = Project::new(
        Folder::Config,
        &[(
            "Progress/Lang/AppError.cls",
            "CLASS Progress.Lang.AppError:\nEND CLASS.\n",
        )],
        &[("use.p", PLAIN_PROGRAM), ("app/Plain.cls", PLAIN_CLASS)],
    );
    let mut session = project.session();
    let program = project.path("use.p");
    session.open(&program, PLAIN_PROGRAM);
    for (needle, occurrence) in [("Progress.Lang.AppError", 0), ("GetMessage", 0)] {
        assert_eq!(
            definition(&mut session, &program, PLAIN_PROGRAM, needle, occurrence),
            Value::Null,
            "`{needle}`"
        );
    }
}

// ---------------------------------------------------------------------------
// Hover
// ---------------------------------------------------------------------------

#[test]
fn the_hover_of_a_built_in_member_shows_the_doc_comment_of_the_file() {
    let project = Project::new(
        Folder::Config,
        &[("OpenEdge/Core/String.cls", STRING_CLS)],
        &[("use.p", PROGRAM)],
    );
    let mut session = project.session();
    let program = open_program(&project, &mut session);

    // A block comment, with its blank line kept and `@return` as written.
    let text = hover(&mut session, &program, PROGRAM, "ToString", 0);
    let doc = text
        .find("Gives the text of the object.")
        .unwrap_or_else(|| panic!("no doc comment in {text}"));
    let tag = text.find("@return CHARACTER The text").expect("the tag");
    let declared = text.find("Declared in built-in class").expect("the line");
    let signature = text
        .find("METHOD ToString() AS CHARACTER")
        .expect("signature");
    assert!(signature < doc && doc < tag && tag < declared, "{text}");
    assert!(text[doc..tag].contains("\n\n"), "the blank line: {text}");

    // Overloads: each declaration brings its comment (a banner block, then a `//` line that an
    // annotation line parts from its method), and the marks and rules are gone.
    let text = hover(&mut session, &program, PROGRAM, "IsQuoted", 0);
    assert!(
        text.contains("Purpose: Tells whether the text is quoted."),
        "{text}"
    );
    assert!(
        text.contains("Tells whether the text is quoted with this character."),
        "{text}"
    );
    assert!(
        !text.contains("/*") && !text.contains("*/") && !text.contains("-----"),
        "{text}"
    );
}

#[test]
fn a_comment_that_a_blank_line_parts_from_its_member_is_no_doc_comment() {
    let project = Project::new(
        Folder::Config,
        &[("OpenEdge/Core/String.cls", STRING_CLS)],
        &[("use.p", PROGRAM)],
    );
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let text = hover(&mut session, &program, PROGRAM, "Trim", 0);
    assert!(text.contains("METHOD Trim() AS VOID"), "{text}");
    assert!(
        !text.contains("A comment that a blank line parts"),
        "{text}"
    );
}

#[test]
fn without_the_file_the_hover_of_a_built_in_member_is_the_one_of_the_catalog() {
    let with = Project::new(
        Folder::Config,
        &[("OpenEdge/Core/String.cls", STRING_CLS)],
        &[("use.p", PROGRAM)],
    );
    let without = Project::new(Folder::None, &[], &[("use.p", PROGRAM)]);
    let mut shown = Vec::new();
    for project in [&with, &without] {
        let mut session = project.session();
        let program = open_program(project, &mut session);
        shown.push(hover(&mut session, &program, PROGRAM, "ToString", 0));
    }
    assert!(shown[0].contains("Gives the text of the object."));
    assert!(!shown[1].contains("Gives the text"), "{}", shown[1]);
    assert!(
        shown[1].contains("METHOD ToString() AS CHARACTER"),
        "{}",
        shown[1]
    );
    // The doc comment is the only difference.
    let plain = shown[0].replace(
        &shown[0][shown[0].find("Gives the text").unwrap()
            ..shown[0].find("Declared in built-in class").unwrap()],
        "",
    );
    assert_eq!(plain, shown[1]);
}

// ---------------------------------------------------------------------------
// Go to super method and the type hierarchy
// ---------------------------------------------------------------------------

fn with_builtins(mut params: Value) -> Value {
    params["builtins"] = json!(true);
    params
}

#[test]
fn go_to_super_method_of_an_override_of_a_built_in_method_gives_a_location() {
    let project = Project::new(
        Folder::Config,
        &[("Ccs/Common/IManager.cls", MANAGER_CLS)],
        &[("app/Mgr.cls", MANAGER_CLASS)],
    );
    let mut session = project.session();
    let class = project.path("app/Mgr.cls");
    session.open(&class, MANAGER_CLASS);
    let file = project.dlc_path("Ccs/Common/IManager.cls");

    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(at(&class, MANAGER_CLASS, "initialize", 0)),
    );
    assert_eq!(
        answer["locations"],
        json!([location(
            &file,
            name_range(MANAGER_CLS, "VOID initialize()", "initialize")
        )]),
        "{answer}"
    );
    assert_eq!(
        answer["builtins"],
        json!([]),
        "a match with a place is no built-in entry"
    );
    assert_eq!(answer["gaps"], json!([]), "{answer}");

    // The same for a client that does not ask for `builtins`.
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        at(&class, MANAGER_CLASS, "dispose", 0),
    );
    assert_eq!(
        answer["locations"],
        json!([location(
            &file,
            name_range(MANAGER_CLS, "VOID dispose()", "dispose")
        )]),
        "{answer}"
    );
    assert_eq!(answer["gaps"], json!([]), "{answer}");
}

#[test]
fn a_super_method_with_no_source_keeps_its_built_in_entry() {
    let cases = [
        // No folder at all.
        Project::new(Folder::None, &[], &[("app/Mgr.cls", MANAGER_CLASS)]),
        // A folder with no file for the interface.
        Project::new(
            Folder::Config,
            &[("OpenEdge/Core/String.cls", STRING_CLS)],
            &[("app/Mgr.cls", MANAGER_CLASS)],
        ),
        // A file that does not show the method.
        Project::new(
            Folder::Config,
            &[(
                "Ccs/Common/IManager.cls",
                "INTERFACE Ccs.Common.IManager:\n    METHOD PUBLIC VOID dispose().\nEND INTERFACE.\n",
            )],
            &[("app/Mgr.cls", MANAGER_CLASS)],
        ),
    ];
    for (at_case, project) in cases.iter().enumerate() {
        let mut session = project.session();
        let class = project.path("app/Mgr.cls");
        session.open(&class, MANAGER_CLASS);
        let answer = ask(
            &mut session,
            "oxabl/superMethod",
            with_builtins(at(&class, MANAGER_CLASS, "initialize", 0)),
        );
        assert_eq!(answer["locations"], json!([]), "case {at_case}: {answer}");
        let entries = answer["builtins"].as_array().expect("builtins");
        assert_eq!(entries.len(), 1, "case {at_case}: {answer}");
        assert_eq!(entries[0]["class"], "Ccs.Common.IManager", "case {at_case}");
        assert_eq!(entries[0]["member"], "initialize", "case {at_case}");
    }
}

#[test]
fn a_progress_super_method_keeps_its_built_in_entry_beside_a_source_folder() {
    let project = Project::new(
        Folder::Config,
        &[("Ccs/Common/IManager.cls", MANAGER_CLS)],
        &[("app/Mgr.cls", MANAGER_CLASS)],
    );
    let mut session = project.session();
    let class = project.path("app/Mgr.cls");
    session.open(&class, MANAGER_CLASS);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(at(&class, MANAGER_CLASS, "ToString", 0)),
    );
    assert_eq!(answer["locations"], json!([]), "{answer}");
    assert_eq!(
        answer["builtins"][0]["class"], "Progress.Lang.Object",
        "{answer}"
    );
}

fn prepared(session: &mut Session, file: &Path, text: &str, needle: &str, nth: usize) -> Value {
    let result = ask(
        session,
        "textDocument/prepareTypeHierarchy",
        at(file, text, needle, nth),
    );
    let items = result
        .as_array()
        .unwrap_or_else(|| panic!("no items: {result}"));
    assert_eq!(items.len(), 1, "items at `{needle}`: {items:?}");
    items[0].clone()
}

#[test]
fn a_built_in_type_in_the_type_hierarchy_is_placed_in_its_class_file() {
    let project = Project::new(
        Folder::Config,
        &[
            ("OpenEdge/Core/String.cls", STRING_CLS),
            ("Ccs/Common/IManager.cls", MANAGER_CLS),
        ],
        &[("use.p", PROGRAM), ("app/Mgr.cls", MANAGER_CLASS)],
    );
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let class = project.path("app/Mgr.cls");
    session.open(&class, MANAGER_CLASS);
    let string_file = project.dlc_path("OpenEdge/Core/String.cls");
    let manager_file = project.dlc_path("Ccs/Common/IManager.cls");

    // The type at the cursor.
    let item = prepared(&mut session, &program, PROGRAM, "OpenEdge.Core.String", 0);
    assert_eq!(item["name"], "OpenEdge.Core.String");
    assert_uri(&item, &string_file);
    assert_eq!(
        item["selectionRange"],
        name_range(
            STRING_CLS,
            "CLASS OpenEdge.Core.String",
            "OpenEdge.Core.String"
        )
    );
    assert_eq!(item["detail"], "built-in type");

    // The supertypes of a class of the workspace: the interface has a file, `Object` has none and
    // stays at the class that names it.
    let mgr = prepared(&mut session, &class, MANAGER_CLASS, "app.Mgr", 0);
    let supers = ask(
        &mut session,
        "typeHierarchy/supertypes",
        json!({"item": mgr}),
    );
    let supers = supers.as_array().expect("items");
    let place = |name: &str| -> &Value {
        supers
            .iter()
            .find(|item| item["name"] == name)
            .unwrap_or_else(|| panic!("no {name} in {supers:?}"))
    };
    let manager = place("Ccs.Common.IManager");
    assert_uri(manager, &manager_file);
    assert_eq!(
        manager["selectionRange"],
        name_range(
            MANAGER_CLS,
            "INTERFACE Ccs.Common.IManager",
            "Ccs.Common.IManager"
        )
    );
    assert_eq!(manager["detail"], "IMPLEMENTS (built-in type)");
    let object = place("Progress.Lang.Object");
    assert_uri(object, &class);
    assert_eq!(object["detail"], "INHERITS (built-in type, no source file)");
}

#[test]
fn without_the_folder_a_built_in_type_in_the_type_hierarchy_stays_where_the_code_names_it() {
    let project = Project::new(Folder::None, &[], &[("use.p", PROGRAM)]);
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let item = prepared(&mut session, &program, PROGRAM, "OpenEdge.Core.String", 0);
    assert_uri(&item, &program);
    assert_eq!(item["detail"], "built-in type, no source file");
}

// ---------------------------------------------------------------------------
// No other file is read
// ---------------------------------------------------------------------------

/// Named pipes in place of class files (`mkfifo` and a non-blocking open: a Unix system only). A reader that opens one makes a writer end of the test
/// return from its `open`, and the pipe then reads as empty, so a read never hangs the server.
/// A writer opens again after each read, so a second read does not hang it either.
#[cfg(unix)]
struct Tripwires {
    seen: Vec<(PathBuf, Arc<AtomicUsize>)>,
    stop: Arc<AtomicBool>,
    threads: Vec<JoinHandle<()>>,
}

#[cfg(unix)]
impl Tripwires {
    fn lay(paths: &[PathBuf]) -> Tripwires {
        let stop = Arc::new(AtomicBool::new(false));
        let mut seen = Vec::new();
        let mut threads = Vec::new();
        for path in paths {
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            let made = Command::new("mkfifo").arg(path).status().expect("mkfifo");
            assert!(made.success(), "mkfifo {}", path.display());
            let opens = Arc::new(AtomicUsize::new(0));
            let (writer, count, stopped) = (path.clone(), Arc::clone(&opens), Arc::clone(&stop));
            threads.push(thread::spawn(move || {
                // Each `open` blocks until a reader opens the pipe.
                while OpenOptions::new().write(true).open(&writer).is_ok() {
                    if stopped.load(Ordering::SeqCst) {
                        return;
                    }
                    count.fetch_add(1, Ordering::SeqCst);
                }
            }));
            seen.push((path.clone(), opens));
        }
        Tripwires {
            seen,
            stop,
            threads,
        }
    }

    /// The pipes that something opened so far.
    fn opened(&self) -> Vec<&Path> {
        self.seen
            .iter()
            .filter(|(_, opens)| opens.load(Ordering::SeqCst) > 0)
            .map(|(path, _)| path.as_path())
            .collect()
    }

    /// End the writers: each one that waits is woken by a read open of its own.
    fn release(self) {
        const O_NONBLOCK: i32 = 0o4000;
        self.stop.store(true, Ordering::SeqCst);
        for (path, _) in &self.seen {
            // A non-blocking read open succeeds at once and ends a writer's blocked open.
            let _ = OpenOptions::new()
                .read(true)
                .custom_flags(O_NONBLOCK)
                .open(path);
        }
        for thread in self.threads {
            let _ = thread.join();
        }
    }
}

#[cfg(unix)]
#[test]
fn only_the_file_of_the_asked_type_is_read() {
    let project = Project::new(
        Folder::Config,
        &[
            ("OpenEdge/Core/String.cls", STRING_CLS),
            ("Ccs/Common/IManager.cls", MANAGER_CLS),
        ],
        &[("use.p", PROGRAM), ("app/Mgr.cls", MANAGER_CLASS)],
    );
    // Where a walk of the folder, or a read of a neighbour, would go.
    let decoys: Vec<PathBuf> = [
        "OpenEdge/Core/Assert.cls",
        "OpenEdge/Core/Collections/List.cls",
        "OpenEdge/Net/HTTP/HttpClient.cls",
        "Ccs/Common/IService.cls",
        "Zzz.cls",
    ]
    .iter()
    .map(|name| project.dlc_path(name))
    .collect();
    let wires = Tripwires::lay(&decoys);

    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let class = project.path("app/Mgr.cls");
    session.open(&class, MANAGER_CLASS);
    definition(&mut session, &program, PROGRAM, "OpenEdge.Core.String", 0);
    definition(&mut session, &program, PROGRAM, "ToString", 0);
    hover(&mut session, &program, PROGRAM, "IsQuoted", 0);
    prepared(&mut session, &program, PROGRAM, "OpenEdge.Core.String", 0);
    ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(at(&class, MANAGER_CLASS, "initialize", 0)),
    );
    let mgr = prepared(&mut session, &class, MANAGER_CLASS, "app.Mgr", 0);
    ask(
        &mut session,
        "typeHierarchy/supertypes",
        json!({"item": mgr}),
    );

    let opened: Vec<PathBuf> = wires.opened().into_iter().map(Path::to_path_buf).collect();
    wires.release();
    assert_eq!(
        opened,
        Vec::<PathBuf>::new(),
        "files read that no request asked for"
    );
}

/// A named pipe where the class file of a built-in type would be: the type hierarchy must not
/// open it (a read would block until a writer comes), and the type stays where the code names it.
#[cfg(unix)]
#[test]
fn a_named_pipe_in_place_of_a_class_file_is_not_opened_by_the_type_hierarchy() {
    let project = Project::new(
        Folder::Config,
        &[("Ccs/Common/IManager.cls", MANAGER_CLS)],
        &[("use.p", PROGRAM), ("app/Mgr.cls", MANAGER_CLASS)],
    );
    let wires = Tripwires::lay(&[project.dlc_path("OpenEdge/Core/String.cls")]);
    let mut session = project.session();
    let program = open_program(&project, &mut session);
    let item = prepared(&mut session, &program, PROGRAM, "OpenEdge.Core.String", 0);
    let opened: Vec<PathBuf> = wires.opened().into_iter().map(Path::to_path_buf).collect();
    wires.release();
    assert_eq!(
        opened,
        Vec::<PathBuf>::new(),
        "the pipe was opened by the server"
    );
    assert_uri(&item, &program);
    assert_eq!(item["detail"], "built-in type, no source file");
}

#[cfg(unix)]
#[test]
fn a_file_with_no_built_in_type_of_the_installation_reads_nothing_from_the_folder() {
    let project = Project::new(
        Folder::Config,
        &[],
        &[("use.p", PLAIN_PROGRAM), ("app/Plain.cls", PLAIN_CLASS)],
    );
    // The files that the other programs of this module read, and the file that a `Progress.*`
    // type would have if it had a source.
    let wires = Tripwires::lay(
        &[
            "OpenEdge/Core/String.cls",
            "Ccs/Common/IManager.cls",
            "Progress/Lang/AppError.cls",
            "Progress/Lang/Object.cls",
        ]
        .map(|name| project.dlc_path(name)),
    );

    let mut session = project.session();
    let program = project.path("use.p");
    session.open(&program, PLAIN_PROGRAM);
    let class = project.path("app/Plain.cls");
    session.open(&class, PLAIN_CLASS);
    // Every request that reads a source, over the names of a program that has none.
    for needle in [
        "Progress.Lang.AppError",
        "app.Plain",
        "ToString",
        "GetMessage",
    ] {
        definition(&mut session, &program, PLAIN_PROGRAM, needle, 0);
        hover(&mut session, &program, PLAIN_PROGRAM, needle, 0);
    }
    prepared(
        &mut session,
        &program,
        PLAIN_PROGRAM,
        "Progress.Lang.AppError",
        0,
    );
    let plain = prepared(&mut session, &class, PLAIN_CLASS, "app.Plain", 0);
    ask(
        &mut session,
        "typeHierarchy/supertypes",
        json!({"item": plain}),
    );
    ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(at(&class, PLAIN_CLASS, "ToString", 0)),
    );

    let opened: Vec<PathBuf> = wires.opened().into_iter().map(Path::to_path_buf).collect();
    wires.release();
    assert_eq!(
        opened,
        Vec::<PathBuf>::new(),
        "files read for a program with no source type"
    );
}
