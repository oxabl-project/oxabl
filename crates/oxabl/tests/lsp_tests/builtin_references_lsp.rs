//! Find references of built-in types and members from the workspace, and the refusal of rename,
//! through `oxabl lsp` on a workspace of four files. Filled by step 12 of
//! `docs/design/builtin-classes-steps.md` (`docs/design/builtin-data-layout.md`,
//! "References").

use std::cell::RefCell;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use serde_json::{Value, json};

use crate::session::{self, Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"builtin-references\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

/// The cursor's file: a `CATCH` of the interface type and a call of the inherited `GetMessage`.
const CATCHER: &str = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    DO ON ERROR UNDO, LEAVE:\n\
    \x20   c = \"x\".\n\
    \x20   CATCH e AS Progress.Lang.Error:\n\
    \x20       c = e:GetMessage(1).\n\
    \x20   END CATCH.\n\
    END.\n";

/// A user subclass of the built-in `AppError`.
const SUB: &str = "USING Progress.Lang.*.\n\
    CLASS app.Sub INHERITS Progress.Lang.AppError:\n\
    \x20   METHOD PUBLIC CHARACTER Text():\n\
    \x20       RETURN THIS-OBJECT:GetMessage(1).\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// A variable of `ProError`, a variable of the subclass, and `AppError` as a bare name.
const VIEWER: &str = "USING Progress.Lang.*.\n\
    DEFINE VARIABLE oPro AS ProError NO-UNDO.\n\
    DEFINE VARIABLE oApp AS AppError NO-UNDO.\n\
    DEFINE VARIABLE oSub AS app.Sub NO-UNDO.\n\
    DEFINE VARIABLE oOther AS app.Other NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    c = oPro:GetMessage(1).\n\
    c = oSub:GetMessage(2).\n\
    c = oOther:GetMessage(1).\n\
    oApp = NEW AppError(\"a\", \"b\").\n";

/// A class of the workspace with a method of the same name, and no built-in type.
const OTHER: &str = "CLASS app.Other:\n\
    \x20   METHOD PUBLIC CHARACTER GetMessage(INPUT piIndex AS INTEGER):\n\
    \x20       RETURN \"other\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
    /// The text of each open document, by file name below the root.
    buffers: RefCell<BTreeMap<String, String>>,
}

impl Workspace {
    fn new(config: &str, files: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        std::fs::write(root.join("oxabl.toml"), config).unwrap();
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace {
            _dir: dir,
            root,
            buffers: RefCell::new(BTreeMap::new()),
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }

    /// Open `name` with its text on disk.
    fn open(&self, session: &mut Session, name: &str) {
        let text = std::fs::read_to_string(self.path(name)).unwrap();
        session.open(&self.path(name), &text);
        self.buffers.borrow_mut().insert(name.to_string(), text);
    }

    /// Replace the text of the open document `name`.
    fn change(&self, session: &mut Session, name: &str, version: u32, text: &str) {
        session.send(json!({
            "jsonrpc": "2.0", "method": "textDocument/didChange",
            "params": {
                "textDocument": {"uri": file_uri(&self.path(name)), "version": version},
                "contentChanges": [{"text": text}]
            }
        }));
        self.buffers
            .borrow_mut()
            .insert(name.to_string(), text.to_string());
    }

    /// The text of `name`: the open document, else the file.
    fn text(&self, name: &str) -> String {
        match self.buffers.borrow().get(name) {
            Some(text) => text.clone(),
            None => std::fs::read_to_string(self.path(name)).unwrap(),
        }
    }
}

fn four_files() -> Workspace {
    Workspace::new(
        CONFIG,
        &[
            ("catcher.p", CATCHER),
            ("app/Sub.cls", SUB),
            ("viewer.p", VIEWER),
            ("app/Other.cls", OTHER),
        ],
    )
}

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
    (
        line as u64,
        text[line_start..at].encode_utf16().count() as u64,
    )
}

/// A position one character into occurrence `occurrence` of `needle`.
fn position(file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    let (line, character) = utf16_at(text, nth(text, needle, occurrence) + 1);
    json!({
        "textDocument": {"uri": file_uri(file)},
        "position": {"line": line, "character": character}
    })
}

/// A place of a references answer: the file below the root, the line (1-based) and the
/// characters of the line that the range covers.
type Place = (String, u64, String);

fn places(ws: &Workspace, result: &Value) -> Vec<Place> {
    let mut found: Vec<Place> = result
        .as_array()
        .cloned()
        .unwrap_or_default()
        .iter()
        .map(|location| {
            let uri = location["uri"].as_str().unwrap();
            let path = session::uri_path(uri);
            let relative = path
                .strip_prefix(&ws.root)
                .unwrap()
                .display()
                .to_string()
                .replace('\\', "/");
            let text = ws.text(&relative);
            let range = &location["range"];
            let line = range["start"]["line"].as_u64().unwrap();
            assert_eq!(range["end"]["line"].as_u64().unwrap(), line, "{location}");
            let units: Vec<u16> = text
                .split('\n')
                .nth(usize::try_from(line).unwrap())
                .unwrap()
                .encode_utf16()
                .collect();
            let from = usize::try_from(range["start"]["character"].as_u64().unwrap()).unwrap();
            let to = usize::try_from(range["end"]["character"].as_u64().unwrap()).unwrap();
            (
                relative,
                line + 1,
                String::from_utf16(&units[from..to]).unwrap(),
            )
        })
        .collect();
    found.sort();
    found
}

/// The places and the warnings of a references request.
struct Answer {
    places: Vec<Place>,
    shown: Vec<String>,
}

fn ask(
    session: &mut Session,
    ws: &Workspace,
    file: &str,
    (needle, occurrence): (&str, usize),
    include_declaration: bool,
) -> Answer {
    let text = ws.text(file);
    let mut params = position(&ws.path(file), &text, needle, occurrence);
    params["context"] = json!({"includeDeclaration": include_declaration});
    let id = session.next_request_id();
    session.send(
        json!({"jsonrpc": "2.0", "id": id, "method": "textDocument/references", "params": params}),
    );
    let mut shown = Vec::new();
    let answer = loop {
        let message = session.wait_for(|_| true);
        if message["method"] == json!("window/showMessage") {
            shown.push(message["params"]["message"].as_str().unwrap().to_string());
        }
        if message["id"] == json!(id) && message.get("method").is_none() {
            break message;
        }
    };
    assert!(answer.get("error").is_none(), "{answer}");
    Answer {
        places: places(ws, &answer["result"]),
        shown,
    }
}

fn place(file: &str, line: u64, text: &str) -> Place {
    (file.to_string(), line, text.to_string())
}

fn open_all(session: &mut Session, ws: &Workspace) {
    for name in ["catcher.p", "viewer.p", "app/Sub.cls"] {
        ws.open(session, name);
    }
}

#[test]
fn the_references_of_a_built_in_method_are_its_uses_through_every_type_of_its_family() {
    let ws = four_files();
    let mut session = Session::start(&ws.root);
    open_all(&mut session, &ws);
    // The interface member through a `CATCH` variable: the uses through the implementing class
    // `ProError`, through a user subclass of `AppError` and through that subclass's own `this`.
    let found = ask(&mut session, &ws, "catcher.p", ("GetMessage", 0), true);
    assert_eq!(
        found.places,
        [
            place("app/Sub.cls", 4, "GetMessage"),
            place("catcher.p", 5, "GetMessage"),
            place("viewer.p", 7, "GetMessage"),
            place("viewer.p", 8, "GetMessage"),
        ],
        "the method of the unrelated app.Other (viewer.p line 9) is not one of them"
    );
    assert_eq!(
        found.shown,
        Vec::<String>::new(),
        "a complete answer warns of nothing"
    );
    // The arguments of the call are not the name.
    let on_argument = ask(&mut session, &ws, "catcher.p", ("1)", 0), true);
    assert_eq!(on_argument.places, Vec::<Place>::new());
    // The same family from any of its members.
    for (file, needle, occurrence) in [
        ("viewer.p", "GetMessage", 0),
        ("viewer.p", "GetMessage", 1),
        ("app/Sub.cls", "GetMessage", 0),
    ] {
        let again = ask(&mut session, &ws, file, (needle, occurrence), true);
        assert_eq!(
            again.places, found.places,
            "from {file} {needle} {occurrence}"
        );
    }
}

#[test]
fn a_built_in_referent_has_no_declaration_to_add() {
    let ws = four_files();
    let mut session = Session::start(&ws.root);
    open_all(&mut session, &ws);
    for (file, needle) in [
        ("catcher.p", "GetMessage"),
        ("viewer.p", "AppError NO-UNDO"),
    ] {
        let with = ask(&mut session, &ws, file, (needle, 0), true);
        let without = ask(&mut session, &ws, file, (needle, 0), false);
        assert!(!with.places.is_empty(), "{needle}");
        assert_eq!(with.places, without.places, "{needle}");
    }
}

#[test]
fn the_references_of_a_built_in_type_are_each_file_that_names_it() {
    let ws = four_files();
    let mut session = Session::start(&ws.root);
    open_all(&mut session, &ws);
    // The header of a user subclass, a bare name under `USING Progress.Lang.*`, and `NEW`.
    let expected = [
        place("app/Sub.cls", 2, "AppError"),
        place("viewer.p", 3, "AppError"),
        place("viewer.p", 10, "AppError"),
    ];
    for (file, needle) in [
        ("viewer.p", "AppError NO-UNDO"),
        ("app/Sub.cls", "AppError:"),
        ("viewer.p", "AppError(\"a\""),
    ] {
        let found = ask(&mut session, &ws, file, (needle, 0), true);
        assert_eq!(found.places, expected, "from `{needle}` in {file}");
        assert_eq!(found.shown, Vec::<String>::new());
    }
    // A type that only one file names.
    let found = ask(&mut session, &ws, "catcher.p", ("Error:", 0), true);
    assert_eq!(found.places, [place("catcher.p", 4, "Error")]);
}

/// The files that the daemon analysed again for a request, as it counts them in a test build:
/// the navigation models built under the label of each file (`OXABL_TEST_TALLY`).
fn analysed(session: &Session, ws: &Workspace) -> Vec<String> {
    let stderr = session.stderr();
    let mut files: Vec<String> = stderr
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: tally navigation.model "))
        .filter_map(|rest| rest.split_once(" references "))
        .map(|(_, path)| {
            Path::new(path)
                .strip_prefix(&ws.root)
                .unwrap_or_else(|_| Path::new(path))
                .display()
                .to_string()
                .replace('\\', "/")
        })
        .collect();
    files.sort();
    files.dedup();
    files
}

#[test]
fn the_search_analyses_only_the_files_that_hold_the_id() {
    let ws = four_files();
    let launch = session::Launch {
        env: &[("OXABL_TEST_TALLY", "1")],
        ..session::Launch::default()
    };
    let mut session = Session::launch_with(&ws.root, json!({"capabilities": {}}), launch, |_| {})
        .await_initialize()
        .0;
    open_all(&mut session, &ws);
    let found = ask(&mut session, &ws, "catcher.p", ("GetMessage", 0), true);
    assert_eq!(found.places.len(), 4, "{:?}", found.places);
    // The two other files that use a row of the family. Not `app/Other.cls`, which names no
    // built-in type: it holds no id. (The unit that asked is analysed before the search.)
    assert_eq!(analysed(&session, &ws), ["app/Sub.cls", "viewer.p"]);
}

const FACADE: &str = "CLASS OpenEdge.Core.Facade:\n\
    \x20   METHOD PUBLIC CHARACTER Fail():\n\
    \x20       DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    \x20       RETURN oErr:GetMessage(1).\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_file_under_the_sources_of_the_installation_is_not_searched() {
    let sources = format!("{CONFIG}dlc = \"dlc\"\n");
    let files = [
        ("catcher.p", CATCHER),
        ("viewer.p", VIEWER),
        ("app/Other.cls", OTHER),
        ("dlc/OpenEdge/Core/Facade.cls", FACADE),
    ];
    // The control: the same files with no installation configured are all searched.
    let plain = Workspace::new(CONFIG, &files);
    let mut session = Session::start(&plain.root);
    plain.open(&mut session, "catcher.p");
    let found = ask(&mut session, &plain, "catcher.p", ("GetMessage", 0), true);
    assert!(
        found
            .places
            .contains(&place("dlc/OpenEdge/Core/Facade.cls", 4, "GetMessage")),
        "{:?}",
        found.places
    );
    // The folder of the installation: its files are never read for the search.
    let ws = Workspace::new(&sources, &files);
    let mut session = Session::start(&ws.root);
    ws.open(&mut session, "catcher.p");
    let found = ask(&mut session, &ws, "catcher.p", ("GetMessage", 0), true);
    assert_eq!(
        found.places,
        [
            place("catcher.p", 5, "GetMessage"),
            place("viewer.p", 7, "GetMessage")
        ]
    );
    let found = ask(&mut session, &ws, "catcher.p", ("Error:", 0), true);
    assert_eq!(found.places, [place("catcher.p", 4, "Error")]);
}

const LATE: &str = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = \"none\".\n";
const LATE_EDITED: &str = "DEFINE VARIABLE e AS Progress.Lang.ProError NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = e:GetMessage(1).\n";

#[test]
fn an_edit_that_adds_or_drops_a_built_in_use_changes_the_next_search() {
    let ws = Workspace::new(
        CONFIG,
        &[
            ("catcher.p", CATCHER),
            ("late.p", LATE),
            ("app/Other.cls", OTHER),
        ],
    );
    let mut session = Session::start(&ws.root);
    ws.open(&mut session, "catcher.p");
    ws.open(&mut session, "late.p");
    let before = ask(&mut session, &ws, "catcher.p", ("GetMessage", 0), true);
    assert_eq!(before.places, [place("catcher.p", 5, "GetMessage")]);
    // The file had no built-in use: the next pass keeps its new uses.
    ws.change(&mut session, "late.p", 2, LATE_EDITED);
    let after = ask(&mut session, &ws, "catcher.p", ("GetMessage", 0), true);
    assert_eq!(
        after.places,
        [
            place("catcher.p", 5, "GetMessage"),
            place("late.p", 3, "GetMessage")
        ]
    );
    ws.change(&mut session, "late.p", 3, LATE);
    let gone = ask(&mut session, &ws, "catcher.p", ("GetMessage", 0), true);
    assert_eq!(gone.places, before.places);
}

const BROKEN: &str = "DEFINE VARIABLE e AS Progress.Lang.ProError NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = e:GetMessage(1).\nIF THEN THEN THEN.\n";

#[test]
fn a_file_that_cannot_be_read_in_full_is_a_gap_of_the_answer() {
    let ws = Workspace::new(CONFIG, &[("catcher.p", CATCHER), ("broken.p", BROKEN)]);
    let mut session = Session::start(&ws.root);
    session.open(&ws.path("catcher.p"), CATCHER);
    let found = ask(&mut session, &ws, "catcher.p", ("GetMessage", 0), true);
    assert!(
        found.places.contains(&place("broken.p", 3, "GetMessage")),
        "{:?}",
        found.places
    );
    assert!(
        found
            .shown
            .iter()
            .any(|message| message.contains("parse error")),
        "{:?}",
        found.shown
    );
}

const THING: &str = "CLASS app.Thing:\n\
    \x20   DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET. SET.\n\
    END CLASS.\n";

const KINDS: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
    DEFINE VARIABLE oThing AS app.Thing NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    i = oErr:NumMessages.\n\
    i = oErr:NumMessages + 1.\n\
    oJson:Add(\"k\", \"v\").\n\
    oJson:Add(\"n\", 1).\n\
    MESSAGE Progress.ApplicationServer.AdapterTypes:SOAP.\n\
    c = oErr:ToString().\n\
    c = oThing:ToString().\n\
    c = oThing:Label.\n";

const KINDS_TOO: &str = "DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
    DEFINE VARIABLE oThing AS app.Thing NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    oJson:Add(\"z\", \"y\").\n\
    MESSAGE Progress.ApplicationServer.AdapterTypes:SOAP.\n\
    c = oThing:ToString().\n\
    DEFINE VARIABLE oArr AS Progress.Json.ObjectModel.JsonArray NO-UNDO.\n\
    oArr:Add(\"x\").\n";

#[test]
fn a_property_an_overload_set_an_enum_member_and_an_object_member_are_referents() {
    let ws = Workspace::new(
        CONFIG,
        &[
            ("kinds.p", KINDS),
            ("kinds-too.p", KINDS_TOO),
            ("app/Thing.cls", THING),
        ],
    );
    let mut session = Session::start(&ws.root);
    ws.open(&mut session, "kinds.p");
    let found = |session: &mut Session, needle: &str, occurrence: usize| {
        let found = ask(session, &ws, "kinds.p", (needle, occurrence), true);
        assert_eq!(found.shown, Vec::<String>::new(), "{needle}");
        found.places
    };
    // A property.
    assert_eq!(
        found(&mut session, "NumMessages", 0),
        [
            place("kinds.p", 6, "NumMessages"),
            place("kinds.p", 7, "NumMessages")
        ]
    );
    // An overload set: a call refers to each overload of the name, as for a workspace method.
    assert_eq!(
        found(&mut session, "Add(", 0),
        [
            place("kinds-too.p", 4, "Add"),
            place("kinds.p", 8, "Add"),
            place("kinds.p", 9, "Add")
        ]
    );
    // A sibling class with a method of the same name is another family.
    ws.open(&mut session, "kinds-too.p");
    let sibling = ask(&mut session, &ws, "kinds-too.p", ("Add(\"x", 0), true);
    assert_eq!(sibling.places, [place("kinds-too.p", 8, "Add")]);
    // A member of an enum, in two files.
    assert_eq!(
        found(&mut session, "SOAP", 0),
        [
            place("kinds-too.p", 5, "SOAP"),
            place("kinds.p", 10, "SOAP")
        ]
    );
    // A member of `Progress.Lang.Object`: a class of the workspace has it, and so has `AppError`.
    let object_rows = [
        place("kinds-too.p", 6, "ToString"),
        place("kinds.p", 11, "ToString"),
        place("kinds.p", 12, "ToString"),
    ];
    assert_eq!(found(&mut session, "ToString", 1), object_rows);
    assert_eq!(found(&mut session, "ToString", 0), object_rows);
    // A member of a workspace class is not built in: it has its own references.
    assert_eq!(
        found(&mut session, "Label.", 0),
        [
            place("app/Thing.cls", 2, "Label"),
            place("kinds.p", 13, "Label")
        ]
    );
}

#[test]
fn a_workspace_method_named_like_a_built_in_member_has_its_own_references_and_no_false_gap() {
    let ws = four_files();
    let mut session = Session::start(&ws.root);
    open_all(&mut session, &ws);
    // The built-in calls of the same name in `viewer.p` are resolved: they are other referents,
    // and not names that oxabl failed to resolve.
    let found = ask(&mut session, &ws, "viewer.p", ("GetMessage(", 2), true);
    assert_eq!(
        found.places,
        [
            place("app/Other.cls", 2, "GetMessage"),
            place("viewer.p", 9, "GetMessage")
        ]
    );
    assert_eq!(found.shown, Vec::<String>::new());
}
