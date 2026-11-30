//! A class variable defined in a `DO` block through the real `oxabl lsp`.
//!
//! ABL scopes the `DEFINE VARIABLE` to the external procedure, internal
//! procedure or method that holds the block, so its members resolve as those
//! of the same variable defined at the top: go to definition, hover and member
//! completion. All fixtures are synthetic ABL.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

#[path = "lsp/completion.rs"]
mod completion;

use completion::{Case, Files, METHOD, Ws};
use serde_json::{Value, json};
use session::file_uri;

const DECO: &str = "CLASS pk.Deco:
    METHOD PUBLIC LOGICAL single(INPUT a AS CHARACTER):
        RETURN TRUE.
    END METHOD.
END CLASS.
";

/// Where the variable is defined and used.
#[derive(Clone, Copy, Debug)]
enum Place {
    TopLevel,
    InternalProcedure,
    Method,
}

const PLACES: [Place; 3] = [Place::TopLevel, Place::InternalProcedure, Place::Method];

impl Place {
    fn file(self) -> &'static str {
        match self {
            Place::Method => "lib/pk/User.cls",
            Place::TopLevel | Place::InternalProcedure => "main.p",
        }
    }

    /// A source with a `DO` block that holds `line`. The `DEFINE` of `b1` is in
    /// the block, or before it when `defined_in_block` is false.
    fn source(self, line: &str, defined_in_block: bool) -> String {
        let define = "DEFINE VARIABLE b1 AS CLASS pk.Deco NO-UNDO.";
        let (top, inner) = if defined_in_block {
            (String::new(), format!("        {define}\n"))
        } else {
            (format!("    {define}\n"), String::new())
        };
        let block =
            format!("{top}    DO:\n{inner}        b1 = NEW pk.Deco().\n        {line}\n    END.\n");
        match self {
            Place::TopLevel => block.replace("\n    ", "\n").trim_start().to_string(),
            Place::InternalProcedure => format!("PROCEDURE inner:\n{block}END PROCEDURE.\n"),
            Place::Method => format!(
                "CLASS pk.User:\n    METHOD PUBLIC VOID run():\n{block}    END METHOD.\nEND CLASS.\n"
            ),
        }
    }
}

fn start() -> Ws {
    Files::config_a(Case::Upper)
        .file("lib/pk/Deco.cls", DECO)
        .start()
}

/// The position request `method` at the `|` of `marked`, opened as `place`'s file.
fn ask(ws: &mut Ws, place: Place, method: &str, marked: &str) -> Value {
    let cursor = ws.open_marked(place.file(), marked);
    let response = ws.session.request(
        method,
        json!({
            "textDocument": {"uri": file_uri(&ws.path(place.file()))},
            "position": cursor.json()
        }),
    );
    assert!(response.get("error").is_none(), "{method}: {response}");
    response["result"].clone()
}

#[track_caller]
fn assert_goes_to_single(result: &Value, context: &str) {
    let first = if result.is_array() {
        &result[0]
    } else {
        result
    };
    let uri = first["uri"]
        .as_str()
        .unwrap_or_else(|| panic!("go to definition of `single` gave {result} {context}"));
    assert!(uri.ends_with("lib/pk/Deco.cls"), "{uri} {context}");
    // `METHOD PUBLIC LOGICAL single` is the second line of the class.
    let range = first.get("range").or(first.get("targetRange")).unwrap();
    assert_eq!(range["start"]["line"], 1, "{result} {context}");
}

#[test]
fn go_to_definition_of_a_member_reaches_the_method() {
    for place in PLACES {
        for in_block in [false, true] {
            let marked = place.source("b1:si|ngle(\"x\").", in_block);
            let result = ask(&mut start(), place, "textDocument/definition", &marked);
            assert_goes_to_single(
                &result,
                &format!("({place:?}, defined in a block: {in_block})"),
            );
        }
    }
}

#[test]
fn hover_on_a_member_shows_the_method() {
    for place in PLACES {
        for in_block in [false, true] {
            let marked = place.source("b1:si|ngle(\"x\").", in_block);
            let result = ask(&mut start(), place, "textDocument/hover", &marked);
            let text = result["contents"]["value"].as_str().unwrap_or_else(|| {
                panic!("hover on `single` gave {result} ({place:?}, in a block: {in_block})")
            });
            assert!(
                text.contains("single"),
                "{text} ({place:?}, in a block: {in_block})"
            );
        }
    }
}

#[test]
fn completion_after_the_colon_lists_the_members() {
    for place in PLACES {
        for in_block in [false, true] {
            let marked = place.source("b1:|", in_block);
            let mut ws = start();
            let cursor = ws.open_marked(place.file(), &marked);
            let answer = ws.complete_at(place.file(), cursor, Some(":"));
            let context = format!("({place:?}, in a block: {in_block})");
            let list = match &answer {
                completion::Answer::List(list) => list,
                completion::Answer::Null => panic!("completion gave null {context}"),
            };
            assert!(
                list.items
                    .iter()
                    .any(|i| completion::label(i) == "single" && i["kind"] == METHOD),
                "`single` is missing in {} {context}",
                list.summary()
            );
        }
    }
}
