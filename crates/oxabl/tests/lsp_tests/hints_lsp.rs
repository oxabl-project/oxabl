//! Hints on findings in the editor (`docs/design/finding-hints.md`), through
//! the real `oxabl lsp`. Synthetic ABL only.

use crate::session;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONF: &str = "[workspace]\nname = \"hints\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n";
const SCHEMA: &str = "ADD TABLE \"Customer\"\nADD FIELD \"Cust-Num\" OF \"Customer\" AS integer\nADD FIELD \"Price-A\" OF \"Customer\" AS decimal\nADD FIELD \"Price-B\" OF \"Customer\" AS decimal\n";

#[test]
fn the_message_has_the_hint_and_the_quick_fix_is_not_preferred() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("oxabl.toml"), CONF).unwrap();
    std::fs::write(dir.path().join("schema.df"), SCHEMA).unwrap();
    let path = dir.path().join("main.p");
    let text = "DISPLAY customer.custnum.\n\
        DISPLAY customer.price-c.\n\
        DISPLAY customer.balance.\n\
        DEFINE VARIABLE totalA AS INTEGER.\n\
        DEFINE VARIABLE totalB AS INTEGER.\n\
        DISPLAY totall.\n\
        DISPLAY totalC.\n\
        DISPLAY balance.\n";
    std::fs::write(&path, text).unwrap();
    let capabilities = json!({"textDocument": {
        "publishDiagnostics": {},
        "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}}
    }});
    let mut session = Session::start_with(dir.path(), capabilities);
    session.open(&path, text);
    let uri = file_uri(&path);
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == json!(uri)
    });
    let found = published["params"]["diagnostics"].as_array().unwrap();
    let message = |line: u32| -> &Value {
        let on_line: Vec<&Value> = found
            .iter()
            .filter(|d| {
                d["range"]["start"]["line"] == json!(line)
                    && (d["code"] == "LINT0001" || d["code"] == "LINT0003")
            })
            .collect();
        assert_eq!(on_line.len(), 1, "line {line}: {published}");
        on_line[0]
    };
    for (line, expected) in [
        (0, "unknown field `custnum`\ndid you mean `Cust-Num`?"),
        (
            1,
            "unknown field `price-c`\ndid you mean `Price-A` or `Price-B`?",
        ),
        (2, "unknown field `balance`"),
        (
            5,
            "undefined symbol `totall`\ndid you mean `totalA` or `totalB`?",
        ),
        (
            6,
            "undefined symbol `totalC`\ndid you mean `totalA` or `totalB`?",
        ),
        (7, "undefined symbol `balance`"),
    ] {
        assert_eq!(message(line)["message"], json!(expected), "line {line}");
    }
    let found = message(0);

    let answer = session.request(
        "textDocument/codeAction",
        json!({"textDocument": {"uri": uri}, "range": found["range"], "context": {"diagnostics": []}}),
    );
    let action = answer["result"]
        .as_array()
        .unwrap()
        .iter()
        .find(|a| a["title"] == "Change to `Cust-Num`")
        .unwrap_or_else(|| panic!("no fix: {answer}"));
    assert_ne!(action["isPreferred"], json!(true), "{action}");
}
