//! Navigation on the `NEW BUFFER` and `OLD BUFFER` names of an `ON ... OF` trigger,
//! through the real `oxabl lsp`.

use crate::session;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"triggers\"\n[workspace.schema]\nfiles = [\"s.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"acct\"\nADD FIELD \"ka\" OF \"acct\" AS character\n";

const MAIN: &str = "ON WRITE OF acct NEW BUFFER nb OLD BUFFER ob DO:\n\
    \x20 DISPLAY nb.ka ob.ka.\n\
    END.\n";

fn position(line: u32, character: u32) -> Value {
    json!({"line": line, "character": character})
}

fn range(line: u32, start: u32, end: u32) -> Value {
    json!({"start": position(line, start), "end": position(line, end)})
}

#[test]
fn a_trigger_buffer_name_can_be_followed() {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("s.df", SCHEMA), ("t.p", MAIN)] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let path = dir.path().join("t.p");
    let uri = file_uri(&path);
    let mut session = Session::start(dir.path());
    session.open(&path, MAIN);

    // `nb` is at 0:28 and 1:10, `ob` at 0:42 and 1:16.
    for (declared_at, used_at) in [(28, 10), (42, 16)] {
        let declaration = range(0, declared_at, declared_at + 2);
        let usage = range(1, used_at, used_at + 2);
        let at_use = json!({"textDocument": {"uri": uri}, "position": position(1, used_at)});

        let definition = session.request("textDocument/definition", at_use.clone());
        let found = &definition["result"];
        let found = found.get(0).unwrap_or(found);
        assert_eq!(found["range"], declaration, "{definition}");

        let mut params = at_use;
        params["context"] = json!({"includeDeclaration": true});
        let references = session.request("textDocument/references", params);
        let ranges: Vec<&Value> = references["result"]
            .as_array()
            .unwrap_or_else(|| panic!("no references: {references}"))
            .iter()
            .map(|found| &found["range"])
            .collect();
        assert_eq!(ranges, [&declaration, &usage], "{references}");
    }
}

const PROCEDURE: &str = "TRIGGER PROCEDURE FOR WRITE OF acct NEW BUFFER nb OLD BUFFER ob.\n\
    DISPLAY nb.ka ob.ka.\n";

/// Each file, and the line and character of each buffer name: where it is declared and used.
const FORMS: [(&str, [(u32, u32); 2]); 2] = [
    (MAIN, [(28, 10), (42, 16)]),
    (PROCEDURE, [(47, 8), (61, 14)]),
];

fn workspace(source: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("s.df", SCHEMA), ("t.p", source)] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let path = dir.path().join("t.p");
    (dir, path)
}

#[test]
fn a_trigger_buffer_name_has_a_hover() {
    for (source, places) in FORMS {
        let (dir, path) = workspace(source);
        let uri = file_uri(&path);
        let mut session = Session::start(dir.path());
        session.open(&path, source);
        for ((declared_at, used_at), (name, which)) in
            places.into_iter().zip([("nb", "NEW"), ("ob", "OLD")])
        {
            for at in [position(0, declared_at), position(1, used_at)] {
                let answer = session.request(
                    "textDocument/hover",
                    json!({"textDocument": {"uri": uri}, "position": at}),
                );
                assert_eq!(
                    answer["result"]["contents"]["value"],
                    format!(
                        "```abl\nDEFINE BUFFER {name} FOR acct\n```\n\nThe `{which} BUFFER` of a trigger."
                    ),
                    "{source}{answer}"
                );
            }
        }
    }
}

#[test]
fn a_trigger_buffer_name_can_be_renamed() {
    for (source, places) in FORMS {
        let (dir, path) = workspace(source);
        let uri = file_uri(&path);
        let mut session = Session::start(dir.path());
        session.open(&path, source);
        for (declared_at, used_at) in places {
            let answer = session.request(
                "textDocument/rename",
                json!({
                    "textDocument": {"uri": uri},
                    "position": position(1, used_at),
                    "newName": "bRow"
                }),
            );
            let edits = &answer["result"]["changes"][&uri];
            let ranges: Vec<&Value> = edits
                .as_array()
                .unwrap_or_else(|| panic!("{source}{answer}"))
                .iter()
                .map(|edit| &edit["range"])
                .collect();
            assert_eq!(
                ranges,
                [
                    &range(0, declared_at, declared_at + 2),
                    &range(1, used_at, used_at + 2)
                ],
                "{source}{answer}"
            );
        }
    }
}
