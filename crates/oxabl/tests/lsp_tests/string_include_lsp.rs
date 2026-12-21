//! An include reference in a quoted string through the real `oxabl lsp`: it is
//! linked and followed, and what comes after it keeps its position although
//! the expansion is longer than the reference.

use crate::session;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"strings\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

const INCLUDE: &str = "a text that is much longer than the reference that names this file";

const MAIN: &str = "DEFINE VARIABLE total AS INTEGER NO-UNDO.\n\
    MESSAGE \"é {x.i}\" total.\n";

fn position(line: u32, character: u32) -> Value {
    json!({"line": line, "character": character})
}

fn range(line: u32, start: u32, end: u32) -> Value {
    json!({"start": position(line, start), "end": position(line, end)})
}

#[test]
fn an_include_in_a_string_keeps_the_positions_of_the_file() {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("x.i", INCLUDE), ("t.p", MAIN)] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let path = dir.path().join("t.p");
    let uri = file_uri(&path);
    let include_uri = file_uri(&dir.path().join("x.i"));
    let mut session = Session::start(dir.path());
    session.open(&path, MAIN);
    let document = json!({"textDocument": {"uri": uri}});

    let links = session.request("textDocument/documentLink", document);
    let found: Vec<(&Value, &Value)> = links["result"]
        .as_array()
        .unwrap_or_else(|| panic!("no links: {links}"))
        .iter()
        .map(|link| (&link["range"], &link["target"]))
        .collect();
    assert_eq!(found, [(&range(1, 11, 16), &json!(include_uri))], "{links}");

    // Go to definition on the reference, and on `total` written after it.
    let at_reference = json!({"textDocument": {"uri": uri}, "position": position(1, 13)});
    let definition = session.request("textDocument/definition", at_reference);
    let found = &definition["result"];
    let found = found.get(0).unwrap_or(found);
    assert_eq!(found["uri"], json!(include_uri), "{definition}");

    let at_total = json!({"textDocument": {"uri": uri}, "position": position(1, 19)});
    let definition = session.request("textDocument/definition", at_total);
    let found = &definition["result"];
    let found = found.get(0).unwrap_or(found);
    assert_eq!(found["range"], range(0, 16, 21), "{definition}");
}
