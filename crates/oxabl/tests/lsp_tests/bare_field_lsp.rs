//! Navigation on a bare field of the record that an earlier
//! statement puts in scope, through the real `oxabl lsp`.

use crate::session;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"bare\"\n[workspace.schema]\nfiles = [\"s.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"acct\"\n\n\
    ADD FIELD \"balance\" OF \"acct\" AS integer\n\n\
    ADD TABLE \"item\"\n\n\
    ADD FIELD \"weight\" OF \"item\" AS integer\n";

/// `balance` after a `FIND`, and `weight` of the second record of a join.
const MAIN: &str = "FIND FIRST acct NO-LOCK.\n\
    DISPLAY balance.\n\
    FOR EACH acct NO-LOCK, EACH item NO-LOCK:\n\
    END.\n\
    DISPLAY weight.\n";

fn position(line: u32, character: u32) -> Value {
    json!({"line": line, "character": character})
}

fn range(line: u32, start: u32, end: u32) -> Value {
    json!({"start": position(line, start), "end": position(line, end)})
}

#[test]
fn a_bare_field_can_be_hovered_and_followed() {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("s.df", SCHEMA), ("a.p", MAIN)] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let path = dir.path().join("a.p");
    let uri = file_uri(&path);
    let mut session = Session::start(dir.path());
    session.open(&path, MAIN);

    // `balance` is at 1:8 and on line 2 of `s.df`, `weight` at 4:8 and line 6.
    for (line, name, declared_on) in [(1, "balance", 2), (4, "weight", 6)] {
        let at_use = json!({"textDocument": {"uri": uri}, "position": position(line, 9)});

        let hover = session.request("textDocument/hover", at_use.clone());
        let text = hover["result"]["contents"]["value"]
            .as_str()
            .unwrap_or_else(|| panic!("no hover: {hover}"));
        assert!(text.contains(name) && text.contains("INTEGER"), "{text}");

        let definition = session.request("textDocument/definition", at_use.clone());
        let found = &definition["result"];
        let found = found.get(0).unwrap_or(found);
        assert!(
            found["uri"].as_str().unwrap_or_default().ends_with("/s.df"),
            "{definition}"
        );
        assert_eq!(
            found["range"]["start"]["line"],
            json!(declared_on),
            "{definition}"
        );

        let mut params = at_use;
        params["context"] = json!({"includeDeclaration": false});
        let references = session.request("textDocument/references", params);
        let used = range(line, 8, 8 + u32::try_from(name.len()).unwrap());
        assert!(
            references["result"]
                .as_array()
                .unwrap_or_else(|| panic!("no references: {references}"))
                .iter()
                .any(|found| found["range"] == used),
            "{references}"
        );
    }
}
