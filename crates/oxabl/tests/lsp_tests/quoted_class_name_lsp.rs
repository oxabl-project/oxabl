//! Go to definition on a class name written as a string, through the real
//! `oxabl lsp`.

use crate::session;

use crate::completion;

use completion::{Case, Files};
use serde_json::json;
use session::file_uri;

#[test]
fn a_quoted_class_name_goes_to_its_class() {
    let mut ws = Files::config_a(Case::Upper)
        .file("lib/pk/Deco.cls", "CLASS pk.Deco:\nEND CLASS.\n")
        .start();
    for marked in [
        "DEFINE VARIABLE o AS CLASS \"pk.De|co\" NO-UNDO.\n",
        "DEFINE VARIABLE o AS 'pk.De|co' NO-UNDO.\n",
        "CLASS User INHERITS \"pk.De|co\":\nEND CLASS.\n",
    ] {
        let file = if marked.starts_with("CLASS") {
            "User.cls"
        } else {
            "main.p"
        };
        let cursor = ws.open_marked(file, marked);
        let response = ws.session.request(
            "textDocument/definition",
            json!({
                "textDocument": {"uri": file_uri(&ws.path(file))},
                "position": cursor.json()
            }),
        );
        let result = &response["result"];
        let first = if result.is_array() {
            &result[0]
        } else {
            result
        };
        assert!(
            first["uri"]
                .as_str()
                .is_some_and(|uri| uri.ends_with("lib/pk/Deco.cls")),
            "{marked}: {response}"
        );
    }
}
