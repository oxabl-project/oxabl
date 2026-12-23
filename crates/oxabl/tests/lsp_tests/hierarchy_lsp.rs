//! Go to implementation, go to super method and the type hierarchy through the
//! real `oxabl lsp` and its daemon: interfaces, abstract methods and override
//! chains across files that are not open, supertypes that do not resolve, and
//! answers that can be short.

use crate::session;

use std::path::{Path, PathBuf};
use std::time::Duration;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"hierarchy\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

const IPAYMENT: &str = "INTERFACE app.IPayment:\n\
    \x20   METHOD PUBLIC DECIMAL Charge(INPUT pdAmount AS DECIMAL).\n\
    \x20   METHOD PUBLIC VOID Refund(INPUT pdAmount AS DECIMAL).\n\
    END INTERFACE.\n";

const IAUDITED: &str = "INTERFACE app.IAudited:\n\
    \x20   METHOD PUBLIC VOID Audit().\n\
    END INTERFACE.\n";

const IREFUNDABLE: &str = "INTERFACE app.IRefundable INHERITS app.IPayment:\n\
    \x20   METHOD PUBLIC VOID Reverse().\n\
    END INTERFACE.\n";

const CARD: &str = "USING app.*.\n\
    CLASS app.Card IMPLEMENTS IPayment, IAudited:\n\
    \x20   METHOD PUBLIC DECIMAL Charge(INPUT pdAmount AS DECIMAL):\n\
    \x20       RETURN pdAmount.\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC VOID Refund(INPUT pdAmount AS DECIMAL):\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC VOID Audit():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const GOLD_CARD: &str = "CLASS app.GoldCard INHERITS app.Card:\n\
    \x20   METHOD PUBLIC OVERRIDE DECIMAL Charge(INPUT pdAmount AS DECIMAL):\n\
    \x20       RETURN pdAmount * 2.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const CASH: &str = "CLASS app.Cash IMPLEMENTS app.IPayment:\n\
    \x20   METHOD PUBLIC DECIMAL Charge(INPUT pdAmount AS DECIMAL):\n\
    \x20       RETURN pdAmount.\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC DECIMAL Charge(INPUT pcNote AS CHARACTER):\n\
    \x20       RETURN 0.\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC VOID Refund(INPUT pdAmount AS DECIMAL):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const BASE_PAYMENT: &str = "CLASS ABSTRACT app.BasePayment IMPLEMENTS app.IPayment:\n\
    \x20   METHOD PUBLIC DECIMAL Charge(INPUT pdAmount AS DECIMAL):\n\
    \x20       RETURN pdAmount.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const SHAPE: &str = "CLASS app.Shape:\n\
    \x20   METHOD PUBLIC CHARACTER Describe():\n\
    \x20       RETURN \"shape\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const POLYGON: &str = "CLASS app.Polygon INHERITS app.Shape:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER Describe():\n\
    \x20       RETURN \"polygon\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const SQUARE: &str = "CLASS app.Square INHERITS app.Polygon:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER Describe():\n\
    \x20       RETURN \"square\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const PLAIN: &str = "CLASS app.Plain INHERITS app.Shape:\n\
    END CLASS.\n";

const UNRELATED: &str = "CLASS app.Unrelated:\n\
    \x20   METHOD PUBLIC CHARACTER Describe():\n\
    \x20       RETURN \"unrelated\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const ACCOUNT: &str = "CLASS ABSTRACT app.Account:\n\
    \x20   METHOD PUBLIC ABSTRACT DECIMAL Fee().\n\
    END CLASS.\n";

const SAVINGS: &str = "CLASS app.Savings INHERITS app.Account:\n\
    \x20   METHOD PUBLIC OVERRIDE DECIMAL Fee():\n\
    \x20       RETURN 1.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const CHECKING: &str = "CLASS app.Checking INHERITS app.Account:\n\
    \x20   METHOD PUBLIC OVERRIDE DECIMAL Fee():\n\
    \x20       RETURN 2.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const SHOP: &str = "USING app.*.\n\
    DEFINE VARIABLE pay AS IPayment NO-UNDO.\n\
    DEFINE VARIABLE oCard AS Card NO-UNDO.\n\
    pay = NEW Card().\n\
    pay:Charge(10).\n\
    oCard = NEW Card().\n";

/// A class with a parent, two interfaces and an interface that extends one.
const PREMIUM: &str = "CLASS app.Premium INHERITS app.Card IMPLEMENTS app.IRefundable, app.IAudited:\n\
    END CLASS.\n";

/// A class with a built-in parent, a workspace interface and an interface
/// that no file declares.
const PAY_ERROR: &str = "USING Progress.Lang.*.\n\
    CLASS app.PayError INHERITS AppError IMPLEMENTS app.IPayment, app.IMissing:\n\
    END CLASS.\n";

/// A class that names a supertype spelled like `IPayment` that no file
/// declares: it can implement the interface.
const ORPHAN: &str = "CLASS app.Orphan IMPLEMENTS vendor.IPayment:\n\
    END CLASS.\n";

/// A class whose parent no file declares, spelled like nothing asked about.
const LOST: &str = "CLASS app.Lost INHERITS app.Gone:\n\
    END CLASS.\n";

/// A class file that does not parse.
const BROKEN: &str = "CLASS app.Broken INHERITS app.Card\n\
    METHOD PUBLIC VOID (:\n\
    END CLASS.\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new(files: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace { _dir: dir, root }
    }

    /// Every class above, none open.
    fn standard() -> Workspace {
        Workspace::new(&[
            ("oxabl.toml", CONFIG),
            ("app/IPayment.cls", IPAYMENT),
            ("app/IAudited.cls", IAUDITED),
            ("app/IRefundable.cls", IREFUNDABLE),
            ("app/Card.cls", CARD),
            ("app/GoldCard.cls", GOLD_CARD),
            ("app/Cash.cls", CASH),
            ("app/BasePayment.cls", BASE_PAYMENT),
            ("app/Shape.cls", SHAPE),
            ("app/Polygon.cls", POLYGON),
            ("app/Square.cls", SQUARE),
            ("app/Plain.cls", PLAIN),
            ("app/Unrelated.cls", UNRELATED),
            ("app/Account.cls", ACCOUNT),
            ("app/Savings.cls", SAVINGS),
            ("app/Checking.cls", CHECKING),
            ("shop.p", SHOP),
        ])
    }

    /// The standard classes and the ones with several supertypes.
    fn with_extras(extras: &[(&str, &str)]) -> Workspace {
        let ws = Workspace::standard();
        for (name, text) in extras {
            let path = ws.root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        ws
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

/// The UTF-16 `(line, character)` of byte `at` in `text`.
fn utf16_at(text: &str, at: usize) -> (u64, u64) {
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    let line = text[..at].matches('\n').count();
    let character = text[line_start..at].encode_utf16().count();
    (line as u64, character as u64)
}

/// The byte of the `nth` (0-based) occurrence of `needle` in `text`.
#[track_caller]
fn nth(text: &str, needle: &str, nth: usize) -> usize {
    text.match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of `{needle}`"))
        .0
}

/// The cursor one character into occurrence `occurrence` of `needle`.
fn position(file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    let (line, character) = utf16_at(text, nth(text, needle, occurrence) + 1);
    json!({
        "textDocument": {"uri": file_uri(file)},
        "position": {"line": line, "character": character}
    })
}

fn range(text: &str, needle: &str, occurrence: usize) -> Value {
    let start = nth(text, needle, occurrence);
    let (line, character) = utf16_at(text, start);
    let (end_line, end_character) = utf16_at(text, start + needle.len());
    json!({
        "start": {"line": line, "character": character},
        "end": {"line": end_line, "character": end_character}
    })
}

fn location(file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    json!({"uri": file_uri(file), "range": range(text, needle, occurrence)})
}

fn sorted(mut values: Vec<Value>) -> Vec<Value> {
    values.sort_by_key(Value::to_string);
    values
}

/// What one request produced besides its answer: every `window/showMessage`
/// and every `window/logMessage` sent before it.
struct Answered {
    result: Value,
    shown: Vec<String>,
    logged: Vec<String>,
}

#[track_caller]
fn ask(session: &mut Session, method: &str, params: Value) -> Answered {
    let id = session.next_request_id();
    session.send(json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params}));
    let mut shown = Vec::new();
    let mut logged = Vec::new();
    loop {
        let message = session.wait_for(|_| true);
        let text = message["params"]["message"].as_str().unwrap_or_default();
        if message["method"] == json!("window/showMessage") {
            shown.push(text.to_string());
        }
        if message["method"] == json!("window/logMessage") && text.contains("may be incomplete") {
            logged.push(text.to_string());
        }
        if message["id"] == json!(id) && message.get("method").is_none() {
            assert!(
                message.get("error").is_none(),
                "`{method}` gave an error: {message}"
            );
            return Answered {
                result: message["result"].clone(),
                shown,
                logged,
            };
        }
    }
}

fn locations(result: &Value) -> Vec<Value> {
    match result {
        Value::Null => Vec::new(),
        Value::Array(found) => sorted(found.clone()),
        other => panic!("expected locations, got {other}"),
    }
}

/// The places `textDocument/implementation` gives.
#[track_caller]
fn implementation(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
) -> (Vec<Value>, Vec<String>) {
    let answer = ask(
        session,
        "textDocument/implementation",
        position(file, text, needle, occurrence),
    );
    (locations(&answer.result), answer.shown)
}

#[test]
fn an_interface_is_implemented_by_the_classes_in_other_files() {
    let ws = Workspace::standard();
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&shop, SHOP);

    // From a type name in a program: every class that implements it, directly
    // or through a class that does. An interface that extends it is not a
    // class; an unrelated class is not listed.
    let (found, warnings) = implementation(&mut session, &shop, SHOP, "IPayment", 0);
    let expected = sorted(vec![
        location(&ws.path("app/Card.cls"), CARD, "app.Card", 0),
        location(&ws.path("app/GoldCard.cls"), GOLD_CARD, "app.GoldCard", 0),
        location(&ws.path("app/Cash.cls"), CASH, "app.Cash", 0),
        location(
            &ws.path("app/BasePayment.cls"),
            BASE_PAYMENT,
            "app.BasePayment",
            0,
        ),
    ]);
    assert_eq!(found, expected);
    assert_eq!(warnings, Vec::<String>::new());

    // The same from the interface's own declaration, which is not open.
    let interface = ws.path("app/IPayment.cls");
    session.open(&interface, IPAYMENT);
    let (found, warnings) = implementation(&mut session, &interface, IPAYMENT, "IPayment", 0);
    assert_eq!(found, expected, "from the declaration");
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn a_class_is_implemented_by_its_subclasses() {
    let ws = Workspace::standard();
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&shop, SHOP);

    let (found, warnings) = implementation(&mut session, &shop, SHOP, "Card NO-UNDO", 0);
    assert_eq!(
        found,
        vec![location(
            &ws.path("app/GoldCard.cls"),
            GOLD_CARD,
            "app.GoldCard",
            0
        )]
    );
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn an_interface_method_is_implemented_by_the_methods_with_its_parameters() {
    let ws = Workspace::standard();
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&shop, SHOP);

    // From a call through the interface: Cash's overload with a CHARACTER
    // parameter is another method, so it is not listed.
    let expected = sorted(vec![
        location(&ws.path("app/Card.cls"), CARD, "Charge", 0),
        location(&ws.path("app/GoldCard.cls"), GOLD_CARD, "Charge", 0),
        location(&ws.path("app/Cash.cls"), CASH, "Charge", 0),
        location(&ws.path("app/BasePayment.cls"), BASE_PAYMENT, "Charge", 0),
    ]);
    let (found, warnings) = implementation(&mut session, &shop, SHOP, "Charge", 0);
    assert_eq!(found, expected);
    assert_eq!(warnings, Vec::<String>::new());

    // From the declaration in the interface.
    let interface = ws.path("app/IPayment.cls");
    session.open(&interface, IPAYMENT);
    let (found, _) = implementation(&mut session, &interface, IPAYMENT, "Charge", 0);
    assert_eq!(found, expected, "from the declaration");

    // Another method of the interface has its own implementations.
    let (found, warnings) = implementation(&mut session, &interface, IPAYMENT, "Refund", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&ws.path("app/Card.cls"), CARD, "Refund", 0),
            location(&ws.path("app/Cash.cls"), CASH, "Refund", 0),
        ])
    );
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn an_abstract_method_is_overridden_by_each_subclass() {
    let ws = Workspace::standard();
    let account = ws.path("app/Account.cls");
    let mut session = Session::start(&ws.root);
    session.open(&account, ACCOUNT);

    let (found, warnings) = implementation(&mut session, &account, ACCOUNT, "Fee", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&ws.path("app/Savings.cls"), SAVINGS, "Fee", 0),
            location(&ws.path("app/Checking.cls"), CHECKING, "Fee", 0),
        ])
    );
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn an_override_chain_of_three_levels_is_walked_down_and_up() {
    let ws = Workspace::standard();
    let shape = ws.path("app/Shape.cls");
    let polygon = ws.path("app/Polygon.cls");
    let square = ws.path("app/Square.cls");
    let mut session = Session::start(&ws.root);
    session.open(&shape, SHAPE);
    session.open(&polygon, POLYGON);
    session.open(&square, SQUARE);

    // Down: both levels, though the second does not name the first.
    let (found, warnings) = implementation(&mut session, &shape, SHAPE, "Describe", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&polygon, POLYGON, "Describe", 0),
            location(&square, SQUARE, "Describe", 0),
        ])
    );
    assert_eq!(warnings, Vec::<String>::new());

    // Up: the nearest supertype that declares it.
    let up = |session: &mut Session, file: &Path, text: &str| {
        let answer = ask(
            session,
            "oxabl/superMethod",
            position(file, text, "Describe", 0),
        );
        (
            answer.result["locations"].clone(),
            answer.result["gaps"].clone(),
        )
    };
    let (found, gaps) = up(&mut session, &square, SQUARE);
    assert_eq!(found, json!([location(&polygon, POLYGON, "Describe", 0)]));
    assert_eq!(gaps, json!([]));
    let (found, gaps) = up(&mut session, &polygon, POLYGON);
    assert_eq!(found, json!([location(&shape, SHAPE, "Describe", 0)]));
    assert_eq!(gaps, json!([]));
    // The top of the chain overrides nothing.
    let (found, gaps) = up(&mut session, &shape, SHAPE);
    assert_eq!(found, json!([]));
    assert_eq!(gaps, json!([]));
}

#[test]
fn a_method_that_nothing_overrides_has_an_empty_answer() {
    let ws = Workspace::standard();
    let unrelated = ws.path("app/Unrelated.cls");
    let mut session = Session::start(&ws.root);
    session.open(&unrelated, UNRELATED);

    // A class of its own with a method of the same name as another's.
    let (found, warnings) = implementation(&mut session, &unrelated, UNRELATED, "Describe", 0);
    assert_eq!(found, Vec::<Value>::new());
    assert_eq!(warnings, Vec::<String>::new());

    // A class with no subclass.
    let (found, warnings) = implementation(&mut session, &unrelated, UNRELATED, "app.Unrelated", 0);
    assert_eq!(found, Vec::<Value>::new());
    assert_eq!(warnings, Vec::<String>::new());

    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&unrelated, UNRELATED, "Describe", 0),
    );
    assert_eq!(answer.result, json!({"locations": [], "gaps": []}));
}

const CLASS: u64 = 5;
const INTERFACE: u64 = 11;
const NULL: u64 = 21;

/// One item of a type hierarchy answer.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
struct Node {
    name: String,
    kind: u64,
    detail: String,
    uri: String,
}

fn node(name: &str, kind: u64, detail: &str, file: &Path) -> Node {
    Node {
        name: name.to_string(),
        kind,
        detail: detail.to_string(),
        uri: file_uri(file),
    }
}

fn nodes(result: &Value) -> Vec<Node> {
    let mut found: Vec<Node> = result
        .as_array()
        .unwrap_or_else(|| panic!("expected items, got {result}"))
        .iter()
        .map(|item| Node {
            name: item["name"].as_str().unwrap().to_string(),
            kind: item["kind"].as_u64().unwrap(),
            detail: item["detail"].as_str().unwrap_or_default().to_string(),
            uri: item["uri"].as_str().unwrap().to_string(),
        })
        .collect();
    found.sort();
    found
}

/// The one item prepared at occurrence `occurrence` of `needle`.
#[track_caller]
fn prepared(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
) -> Value {
    let answer = ask(
        session,
        "textDocument/prepareTypeHierarchy",
        position(file, text, needle, occurrence),
    );
    assert_eq!(answer.shown, Vec::<String>::new());
    let items = answer.result.as_array().expect("items");
    assert_eq!(items.len(), 1, "items at `{needle}`: {items:?}");
    items[0].clone()
}

fn supertypes(session: &mut Session, item: &Value) -> Answered {
    ask(session, "typeHierarchy/supertypes", json!({"item": item}))
}

fn subtypes(session: &mut Session, item: &Value) -> Answered {
    ask(session, "typeHierarchy/subtypes", json!({"item": item}))
}

/// The `incomplete` item that opens an answer, and the rest of it.
fn without_marker(result: &Value) -> (Option<String>, Vec<Node>) {
    let mut found = nodes(result);
    match found.iter().position(|n| n.name == "incomplete") {
        Some(at) => {
            let marker = found.remove(at);
            assert_eq!(marker.kind, NULL);
            (Some(marker.detail), found)
        }
        None => (None, found),
    }
}

#[test]
fn a_class_shows_its_supertype_and_its_interfaces() {
    let ws = Workspace::with_extras(&[("app/Premium.cls", PREMIUM)]);
    let premium = ws.path("app/Premium.cls");
    let mut session = Session::start(&ws.root);
    session.open(&premium, PREMIUM);

    // The item is the class, with its name and kind.
    let item = prepared(&mut session, &premium, PREMIUM, "app.Premium", 0);
    assert_eq!(item["name"], json!("app.Premium"));
    assert_eq!(item["kind"], json!(CLASS));
    assert_eq!(item["selectionRange"], range(PREMIUM, "app.Premium", 0));

    let answer = supertypes(&mut session, &item);
    assert_eq!(answer.shown, Vec::<String>::new());
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    assert_eq!(
        found,
        vec![
            node("app.Card", CLASS, "INHERITS", &ws.path("app/Card.cls")),
            node(
                "app.IAudited",
                INTERFACE,
                "IMPLEMENTS",
                &ws.path("app/IAudited.cls")
            ),
            node(
                "app.IRefundable",
                INTERFACE,
                "IMPLEMENTS",
                &ws.path("app/IRefundable.cls")
            ),
        ]
    );

    // An interface that extends another shows it, and the item goes on to its
    // own supertypes.
    let interface = ws.path("app/IRefundable.cls");
    session.open(&interface, IREFUNDABLE);
    let refundable = prepared(&mut session, &interface, IREFUNDABLE, "app.IRefundable", 0);
    assert_eq!(refundable["kind"], json!(INTERFACE));
    let answer = supertypes(&mut session, &refundable);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    assert_eq!(
        found,
        vec![node(
            "app.IPayment",
            INTERFACE,
            "INHERITS",
            &ws.path("app/IPayment.cls")
        )]
    );
    let top = &answer.result[0];
    let answer = supertypes(&mut session, top);
    assert_eq!(
        nodes(&answer.result),
        Vec::<Node>::new(),
        "the top has none"
    );
}

#[test]
fn subtypes_are_found_in_files_that_are_not_open() {
    let ws = Workspace::with_extras(&[("app/Premium.cls", PREMIUM)]);
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&shop, SHOP);

    // The interface, from a type name in a program.
    let item = prepared(&mut session, &shop, SHOP, "IPayment", 0);
    assert_eq!(item["name"], json!("app.IPayment"));
    let answer = subtypes(&mut session, &item);
    assert_eq!(answer.shown, Vec::<String>::new());
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    assert_eq!(
        found,
        vec![
            node(
                "app.BasePayment",
                CLASS,
                "IMPLEMENTS",
                &ws.path("app/BasePayment.cls")
            ),
            node("app.Card", CLASS, "IMPLEMENTS", &ws.path("app/Card.cls")),
            node("app.Cash", CLASS, "IMPLEMENTS", &ws.path("app/Cash.cls")),
            node(
                "app.IRefundable",
                INTERFACE,
                "INHERITS",
                &ws.path("app/IRefundable.cls")
            ),
        ],
        "the direct subtypes: classes and the interface that extends it"
    );

    // One level at a time: the subtypes of a subtype.
    let card = &answer
        .result
        .as_array()
        .unwrap()
        .iter()
        .find(|i| i["name"] == "app.Card")
        .unwrap()
        .clone();
    let answer = subtypes(&mut session, card);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    assert_eq!(
        found,
        vec![
            node(
                "app.GoldCard",
                CLASS,
                "INHERITS",
                &ws.path("app/GoldCard.cls")
            ),
            node(
                "app.Premium",
                CLASS,
                "INHERITS",
                &ws.path("app/Premium.cls")
            ),
        ]
    );

    // A class with no subtype has an empty list.
    let unrelated = ws.path("app/Unrelated.cls");
    session.open(&unrelated, UNRELATED);
    let item = prepared(&mut session, &unrelated, UNRELATED, "app.Unrelated", 0);
    let answer = subtypes(&mut session, &item);
    assert_eq!(answer.result, json!([]));
    assert_eq!(answer.shown, Vec::<String>::new());
}

#[test]
fn a_supertype_that_oxabl_cannot_resolve_is_shown_as_unresolved() {
    let ws = Workspace::with_extras(&[("app/PayError.cls", PAY_ERROR)]);
    let error = ws.path("app/PayError.cls");
    let mut session = Session::start(&ws.root);
    session.open(&error, PAY_ERROR);
    let item = prepared(&mut session, &error, PAY_ERROR, "app.PayError", 0);

    let answer = supertypes(&mut session, &item);
    assert_eq!(answer.shown, Vec::<String>::new());
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    assert_eq!(found.len(), 3, "{found:?}");
    // A supertype of the workspace.
    assert!(found.contains(&node(
        "app.IPayment",
        INTERFACE,
        "IMPLEMENTS",
        &ws.path("app/IPayment.cls")
    )));
    // A name no file declares: an item that says so, at the class that names it.
    let missing = found.iter().find(|n| n.name == "app.IMissing").unwrap();
    assert_eq!(missing.kind, NULL);
    assert!(
        missing.detail.starts_with("unresolved: no file"),
        "{}",
        missing.detail
    );
    assert_eq!(missing.uri, file_uri(&error));
    // A built-in type: by name, with no file.
    let builtin = found
        .iter()
        .find(|n| n.name == "Progress.Lang.AppError")
        .unwrap();
    assert_eq!(builtin.kind, CLASS);
    assert!(builtin.detail.contains("built-in"), "{}", builtin.detail);
    assert_eq!(builtin.uri, file_uri(&error));
}

/// A workspace file with the name of a `Progress.*` built-in class. The compiler binds the
/// built-in class whatever the workspace holds, so the hierarchy must too.
const SHADOW_APP_ERROR: &str = "CLASS Progress.Lang.AppError:\n\
    END CLASS.\n";

#[test]
fn a_workspace_file_named_like_a_progress_class_does_not_replace_the_built_in_supertype() {
    let ws = Workspace::with_extras(&[
        ("app/PayError.cls", PAY_ERROR),
        ("Progress/Lang/AppError.cls", SHADOW_APP_ERROR),
    ]);
    let error = ws.path("app/PayError.cls");
    let mut session = Session::start(&ws.root);
    session.open(&error, PAY_ERROR);
    let item = prepared(&mut session, &error, PAY_ERROR, "app.PayError", 0);

    let answer = supertypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    let parent = found
        .iter()
        .find(|n| n.name == "Progress.Lang.AppError")
        .unwrap_or_else(|| panic!("no parent in {found:?}"));
    assert!(parent.detail.contains("built-in"), "{}", parent.detail);
    assert_eq!(
        parent.uri,
        file_uri(&error),
        "the item is not the file of the workspace"
    );
}

/// A class that overrides a method of a parent no file declares, and one that
/// overrides a method of `Progress.Lang.Object`.
const HEIR: &str = "CLASS app.Heir INHERITS app.Gone:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER Describe():\n\
    \x20       RETURN \"heir\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const NAMED: &str = "CLASS app.Named:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER ToString():\n\
    \x20       RETURN \"named\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_supertype_spelled_like_the_asked_class_that_does_not_resolve_is_a_gap() {
    let ws = Workspace::with_extras(&[("app/Orphan.cls", ORPHAN), ("app/Lost.cls", LOST)]);
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&shop, SHOP);

    // The list of classes that implement the interface is found, and the
    // answer says that `Orphan` can be one more.
    let (found, warnings) = implementation(&mut session, &shop, SHOP, "IPayment", 0);
    assert_eq!(found.len(), 4, "the classes found stay: {found:?}");
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(
        warnings[0].contains("`app.Orphan` names `vendor.IPayment`")
            && warnings[0].contains("it may extend `app.IPayment`"),
        "{}",
        warnings[0]
    );

    // The same in the type hierarchy: a first item `incomplete` and the warning.
    let item = prepared(&mut session, &shop, SHOP, "IPayment", 0);
    let answer = subtypes(&mut session, &item);
    assert_eq!(answer.shown.len(), 1, "{:?}", answer.shown);
    let (marker, found) = without_marker(&answer.result);
    let marker = marker.expect("the answer must be marked incomplete");
    assert!(
        marker.contains("`app.Orphan` names `vendor.IPayment`"),
        "{marker}"
    );
    assert_eq!(found.len(), 4, "the subtypes found stay: {found:?}");
    assert_eq!(answer.result[0]["name"], json!("incomplete"));

    // The marker item takes no part in the hierarchy.
    let answer = ask(
        &mut session,
        "typeHierarchy/subtypes",
        json!({"item": answer.result[0]}),
    );
    assert_eq!(answer.result, json!([]));

    // A class that names a missing parent, spelled like nothing asked about,
    // is a standing gap: it goes to the log, once, and into the marker.
    let item = prepared(&mut session, &shop, SHOP, "Card NO-UNDO", 0);
    let answer = subtypes(&mut session, &item);
    assert_eq!(answer.shown, Vec::<String>::new());
    let (marker, _) = without_marker(&answer.result);
    assert!(
        marker.is_some_and(|reason| reason.contains("`app.Lost` naming `app.Gone`")),
        "the standing gap is in the marker"
    );
}

#[test]
fn a_class_file_that_does_not_parse_is_a_standing_gap() {
    let ws = Workspace::with_extras(&[("app/Broken.cls", BROKEN)]);
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&shop, SHOP);

    let answer = ask(
        &mut session,
        "textDocument/implementation",
        position(&shop, SHOP, "IPayment", 0),
    );
    assert_eq!(locations(&answer.result).len(), 4);
    assert_eq!(answer.shown, Vec::<String>::new());
    assert_eq!(answer.logged.len(), 1, "{:?}", answer.logged);
    assert!(
        answer.logged[0].contains("1 class file(s) could not be read, such as")
            && answer.logged[0].contains("Broken.cls"),
        "{}",
        answer.logged[0]
    );
    // Once per session.
    let answer = ask(
        &mut session,
        "textDocument/implementation",
        position(&shop, SHOP, "IPayment", 0),
    );
    assert_eq!(answer.logged, Vec::<String>::new());
}

#[test]
fn a_workspace_with_no_include_path_does_not_search_its_classes() {
    let ws = Workspace::standard();
    std::fs::remove_file(ws.path("oxabl.toml")).unwrap();
    let interface = ws.path("app/IPayment.cls");
    let mut session = Session::start(&ws.root);
    session.open(&interface, IPAYMENT);

    let item = prepared(&mut session, &interface, IPAYMENT, "app.IPayment", 0);
    let answer = subtypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(found, Vec::<Node>::new(), "nothing was searched");
    assert!(
        marker.is_some_and(|reason| reason.contains("no include path")),
        "an empty list that looks complete is the fault"
    );
    assert_eq!(answer.shown.len(), 1, "{:?}", answer.shown);
}

#[test]
fn an_open_buffer_is_read_over_the_file_on_disk() {
    let ws = Workspace::standard();
    let shape = ws.path("app/Shape.cls");
    let plain = ws.path("app/Plain.cls");
    let polygon = ws.path("app/Polygon.cls");
    let mut session = Session::start(&ws.root);
    session.open(&shape, SHAPE);
    session.open(&polygon, POLYGON);
    let shape_item = prepared(&mut session, &shape, SHAPE, "app.Shape", 0);
    let polygon_item = prepared(&mut session, &polygon, POLYGON, "app.Polygon", 0);

    let names = |answer: &Answered| {
        without_marker(&answer.result)
            .1
            .into_iter()
            .map(|n| n.name)
            .collect::<Vec<_>>()
    };
    assert_eq!(
        names(&subtypes(&mut session, &shape_item)),
        vec!["app.Plain", "app.Polygon"]
    );

    // Unsaved: `Plain` now extends `Polygon`. The disk still says `Shape`.
    let edited = PLAIN.replace("app.Shape", "app.Polygon");
    session.open(&plain, &edited);
    assert_eq!(
        names(&subtypes(&mut session, &shape_item)),
        vec!["app.Polygon"]
    );
    assert_eq!(
        names(&subtypes(&mut session, &polygon_item)),
        vec!["app.Plain", "app.Square"]
    );
}

#[test]
fn a_class_file_that_changes_on_disk_changes_the_answer() {
    let ws = Workspace::standard();
    let shape = ws.path("app/Shape.cls");
    let square = ws.path("app/Square.cls");
    let mut session = Session::start(&ws.root);
    session.open(&shape, SHAPE);
    let item = prepared(&mut session, &shape, SHAPE, "app.Shape", 0);
    let names = |answer: &Answered| {
        without_marker(&answer.result)
            .1
            .into_iter()
            .map(|n| n.name)
            .collect::<Vec<_>>()
    };
    assert_eq!(
        names(&subtypes(&mut session, &item)),
        vec!["app.Plain", "app.Polygon"]
    );

    // A header that changes.
    std::fs::write(&square, SQUARE.replace("app.Polygon", "app.Shape")).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&square), "type": 2}]}
    }));
    // A class file that is new.
    let triangle = ws.path("app/Triangle.cls");
    std::fs::write(
        &triangle,
        "CLASS app.Triangle INHERITS app.Shape:\nEND CLASS.\n",
    )
    .unwrap();
    std::thread::sleep(Duration::from_millis(1_200));
    assert_eq!(
        names(&subtypes(&mut session, &item)),
        vec!["app.Plain", "app.Polygon", "app.Square", "app.Triangle"]
    );
}

#[test]
fn a_super_method_that_may_be_in_an_unread_class_is_a_gap() {
    let ws = Workspace::with_extras(&[("app/Heir.cls", HEIR), ("app/Named.cls", NAMED)]);
    let heir = ws.path("app/Heir.cls");
    let named = ws.path("app/Named.cls");
    let mut session = Session::start(&ws.root);
    session.open(&heir, HEIR);
    session.open(&named, NAMED);

    // The parent is missing: no super method is found, and the answer says why.
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&heir, HEIR, "Describe", 0),
    );
    assert_eq!(answer.result["locations"], json!([]));
    let gaps = answer.result["gaps"].as_array().unwrap();
    assert_eq!(gaps.len(), 1, "{gaps:?}");
    let gap = gaps[0].as_str().unwrap();
    assert!(
        gap.contains("`app.Heir` names `app.Gone`") && gap.contains("the method may be there"),
        "{gap}"
    );

    // A method of `Progress.Lang.Object`, which oxabl does not know.
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&named, NAMED, "ToString", 0),
    );
    assert_eq!(answer.result["locations"], json!([]));
    let gap = answer.result["gaps"][0].as_str().unwrap();
    assert!(gap.contains("`Progress.Lang.Object`"), "{gap}");
}

#[test]
fn a_super_method_of_a_newer_openedge_may_be_in_a_built_in_class() {
    // `Describe` overrides nothing in the 12.8 catalog, and a later OpenEdge
    // can add it to `Progress.Lang.Object`.
    for (proversion, gaps) in [("12.8", 0), ("13.0", 1)] {
        let ws = Workspace::with_extras(&[("app/Named.cls", DESCRIBED)]);
        let config = std::fs::read_to_string(ws.path("oxabl.toml")).unwrap();
        std::fs::write(
            ws.path("oxabl.toml"),
            format!("{config}[workspace.preprocessor]\nproversion = \"{proversion}\"\n"),
        )
        .unwrap();
        let named = ws.path("app/Named.cls");
        let mut session = Session::start(&ws.root);
        session.open(&named, DESCRIBED);

        let answer = ask(
            &mut session,
            "oxabl/superMethod",
            position(&named, DESCRIBED, "Describe", 0),
        );
        assert_eq!(answer.result["locations"], json!([]), "{proversion}");
        let found = answer.result["gaps"].as_array().unwrap();
        assert_eq!(found.len(), gaps, "{proversion}: {found:?}");
        if let Some(gap) = found.first() {
            let gap = gap.as_str().unwrap();
            assert!(
                gap.contains("`Progress.Lang.Object`") && gap.contains("newer OpenEdge"),
                "{gap}"
            );
        }
    }
}

const DESCRIBED: &str = "CLASS app.Named:\n\
    \x20   METHOD PUBLIC CHARACTER Describe():\n\
    \x20       RETURN \"n\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn the_server_advertises_the_requests_it_answers() {
    let ws = Workspace::standard();
    let session = Session::start(&ws.root);
    let capabilities = &session.initialized["result"]["capabilities"];
    assert_eq!(capabilities["implementationProvider"], json!(true));
    assert_eq!(capabilities["typeHierarchyProvider"], json!(true));
}

const IDESCRIBE: &str = "INTERFACE app.IDescribe:\n\
    \x20   METHOD PUBLIC CHARACTER Describe().\n\
    END INTERFACE.\n";

/// Its parent chain reaches `app.Shape.Describe` two levels up, and its
/// interface declares `Describe` one level up.
const HYBRID: &str = "CLASS app.Hybrid INHERITS app.Plain IMPLEMENTS app.IDescribe:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER Describe():\n\
    \x20       RETURN \"hybrid\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_method_overrides_the_nearest_class_method_and_implements_the_interface_method() {
    let ws =
        Workspace::with_extras(&[("app/IDescribe.cls", IDESCRIBE), ("app/Hybrid.cls", HYBRID)]);
    let hybrid = ws.path("app/Hybrid.cls");
    let mut session = Session::start(&ws.root);
    session.open(&hybrid, HYBRID);

    // The interface is one level up. `Shape` is two levels up through `Plain`,
    // which does not declare it, and it is the method that `OVERRIDE`
    // overrides. Both are answers: the compiler accepts this class.
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&hybrid, HYBRID, "Describe():", 0),
    );
    assert_eq!(
        answer.result,
        json!({
            "locations": sorted(vec![
                location(&ws.path("app/IDescribe.cls"), IDESCRIBE, "Describe", 1),
                location(&ws.path("app/Shape.cls"), SHAPE, "Describe", 0),
            ]),
            "gaps": []
        })
    );
}

const VAULT: &str = "CLASS app.Vault:\n\
    \x20   METHOD PRIVATE VOID Seal():\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC STATIC VOID Make():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const SAFE: &str = "CLASS app.Safe INHERITS app.Vault:\n\
    \x20   METHOD PUBLIC VOID Seal():\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC STATIC VOID Make():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_private_or_static_method_has_no_override() {
    let ws = Workspace::with_extras(&[("app/Vault.cls", VAULT), ("app/Safe.cls", SAFE)]);
    let vault = ws.path("app/Vault.cls");
    let mut session = Session::start(&ws.root);
    session.open(&vault, VAULT);

    for method in ["Seal", "Make"] {
        let (found, warnings) = implementation(&mut session, &vault, VAULT, method, 0);
        assert_eq!(found, Vec::<Value>::new(), "{method}");
        assert_eq!(warnings, Vec::<String>::new(), "{method}");
    }
}

#[test]
fn the_item_is_the_class_that_holds_the_cursor_when_the_name_is_no_class() {
    let ws = Workspace::standard();
    let card = ws.path("app/Card.cls");
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&card, CARD);
    session.open(&shop, SHOP);

    // In a method body of a class file.
    let item = prepared(&mut session, &card, CARD, "RETURN pdAmount", 0);
    assert_eq!(item["name"], json!("app.Card"));
    assert_eq!(item["uri"], json!(file_uri(&card)));

    // In a program that is no class: no item, and no error.
    let answer = ask(
        &mut session,
        "textDocument/prepareTypeHierarchy",
        position(&shop, SHOP, "pay = NEW", 0),
    );
    assert!(
        answer.result.is_null() || answer.result == json!([]),
        "{}",
        answer.result
    );
}

#[cfg(unix)]
#[test]
fn a_file_that_can_no_longer_be_read_is_a_standing_gap() {
    let ws = Workspace::standard();
    let shop = ws.path("shop.p");
    let mut session = Session::start(&ws.root);
    session.open(&shop, SHOP);
    let (found, _) = implementation(&mut session, &shop, SHOP, "IPayment", 0);
    assert_eq!(found.len(), 4);

    // A class file that cannot be read after the pass: the pass runs again,
    // and the answer says that a file could not be analysed.
    let cash = ws.path("app/Cash.cls");
    std::fs::set_permissions(&cash, std::os::unix::fs::PermissionsExt::from_mode(0o000)).unwrap();
    let answer = ask(
        &mut session,
        "textDocument/implementation",
        position(&shop, SHOP, "IPayment", 0),
    );
    std::fs::set_permissions(&cash, std::os::unix::fs::PermissionsExt::from_mode(0o644)).unwrap();
    assert!(
        answer
            .logged
            .iter()
            .any(|line| line.contains("1 class file(s) of the workspace could not be analysed")),
        "{:?}",
        answer.logged
    );
}

#[test]
fn an_index_that_stops_at_its_limit_says_so() {
    // One class file more than the index reads.
    let names: Vec<String> = (0..20_001).map(|n| format!("app/B{n:05}.cls")).collect();
    let texts: Vec<String> = (0..20_001)
        .map(|n| format!("CLASS app.B{n:05} INHERITS app.Base:\nEND CLASS.\n"))
        .collect();
    let mut files: Vec<(&str, &str)> = vec![
        ("oxabl.toml", CONFIG),
        ("app/Base.cls", "CLASS app.Base:\nEND CLASS.\n"),
    ];
    files.extend(
        names
            .iter()
            .map(String::as_str)
            .zip(texts.iter().map(String::as_str)),
    );
    let ws = Workspace::new(&files);
    let base = ws.path("app/Base.cls");
    let mut session = Session::start(&ws.root);
    session.open(&base, "CLASS app.Base:\nEND CLASS.\n");

    let item = prepared(
        &mut session,
        &base,
        "CLASS app.Base:\nEND CLASS.\n",
        "app.Base",
        0,
    );
    let answer = subtypes(&mut session, &item);
    assert_eq!(answer.shown.len(), 1, "{:?}", answer.shown);
    assert!(
        answer.shown[0].contains("the index reads the first 20000"),
        "{}",
        answer.shown[0]
    );
    let (marker, found) = without_marker(&answer.result);
    assert!(marker.is_some(), "the answer must be marked incomplete");
    assert!(found.len() < 20_001, "{}", found.len());
}

// ---------------------------------------------------------------------------
// The compiler's rules for an inherited method, an override, and an interface
// ---------------------------------------------------------------------------

/// The location of `name`, inside the first occurrence of `context`.
#[track_caller]
fn name_in(file: &Path, text: &str, context: &str, name: &str) -> Value {
    let start = nth(text, context, 0) + context.find(name).expect("name in context");
    let (line, character) = utf16_at(text, start);
    let (end_line, end_character) = utf16_at(text, start + name.len());
    json!({
        "uri": file_uri(file),
        "range": {
            "start": {"line": line, "character": character},
            "end": {"line": end_line, "character": end_character}
        }
    })
}

/// A workspace of exactly these files.
fn small(files: &[(&str, &str)]) -> Workspace {
    let mut all = vec![("oxabl.toml", CONFIG)];
    all.extend_from_slice(files);
    Workspace::new(&all)
}

const IFACE_I: &str = "INTERFACE app.I:\n\
    \x20   METHOD PUBLIC VOID M().\n\
    END INTERFACE.\n";

const CLASS_BASE: &str = "CLASS app.Base:\n\
    \x20   METHOD PUBLIC VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// Declares nothing: `app.Base` supplies the method of the interface.
const CLASS_C: &str = "CLASS app.C INHERITS app.Base IMPLEMENTS app.I:\n\
    END CLASS.\n";

const CLASS_C_SUB: &str = "CLASS app.CSub INHERITS app.C:\n\
    END CLASS.\n";

#[test]
fn an_interface_method_is_implemented_by_the_method_a_class_inherits() {
    let ws = small(&[
        ("app/I.cls", IFACE_I),
        ("app/Base.cls", CLASS_BASE),
        ("app/C.cls", CLASS_C),
        ("app/CSub.cls", CLASS_C_SUB),
    ]);
    let iface = ws.path("app/I.cls");
    let mut session = Session::start(&ws.root);
    session.open(&iface, IFACE_I);

    // `C` and `CSub` declare nothing; the one implementation is `Base.M`,
    // which is no subtype of the interface.
    let (found, warnings) = implementation(&mut session, &iface, IFACE_I, "M()", 0);
    assert_eq!(
        found,
        vec![name_in(
            &ws.path("app/Base.cls"),
            CLASS_BASE,
            "VOID M(",
            "M"
        )]
    );
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn an_inherited_method_that_cannot_be_read_is_a_gap_of_the_implementations() {
    let ws = small(&[
        ("app/I.cls", IFACE_I),
        (
            "app/Lost.cls",
            "CLASS app.Lost INHERITS app.Gone IMPLEMENTS app.I:\nEND CLASS.\n",
        ),
    ]);
    let iface = ws.path("app/I.cls");
    let mut session = Session::start(&ws.root);
    session.open(&iface, IFACE_I);
    let (found, warnings) = implementation(&mut session, &iface, IFACE_I, "M()", 0);
    assert_eq!(found, Vec::<Value>::new());
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(
        warnings[0].contains("`app.Lost` extends `app.Gone`")
            && warnings[0].contains("may declare `M`"),
        "{}",
        warnings[0]
    );
}

const CLASS_A: &str = "CLASS app.A:\n\
    \x20   METHOD PUBLIC VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const CLASS_B: &str = "CLASS app.B INHERITS app.A:\n\
    END CLASS.\n";

const IFACE_J: &str = "INTERFACE app.J:\n\
    \x20   METHOD PUBLIC VOID M().\n\
    END INTERFACE.\n";

/// The compiler accepts it: `OVERRIDE` overrides `app.A.M`, and the method
/// also implements `app.J.M`.
const CLASS_D: &str = "CLASS app.D INHERITS app.B IMPLEMENTS app.J:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// The compiler refuses it (the method hides `app.A.M` with no `OVERRIDE`).
/// The answer for it is the same.
const CLASS_E: &str = "CLASS app.E INHERITS app.B IMPLEMENTS app.J:\n\
    \x20   METHOD PUBLIC VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn an_override_that_implements_an_interface_has_both_super_methods() {
    let ws = small(&[
        ("app/A.cls", CLASS_A),
        ("app/B.cls", CLASS_B),
        ("app/J.cls", IFACE_J),
        ("app/D.cls", CLASS_D),
        ("app/E.cls", CLASS_E),
    ]);
    let mut session = Session::start(&ws.root);
    let both = json!({
        "locations": sorted(vec![
            name_in(&ws.path("app/A.cls"), CLASS_A, "VOID M(", "M"),
            name_in(&ws.path("app/J.cls"), IFACE_J, "VOID M(", "M"),
        ]),
        "gaps": []
    });
    for (file, text) in [("app/D.cls", CLASS_D), ("app/E.cls", CLASS_E)] {
        let path = ws.path(file);
        session.open(&path, text);
        let answer = ask(
            &mut session,
            "oxabl/superMethod",
            position(&path, text, "M()", 0),
        );
        assert_eq!(answer.result, both, "{file}");
    }

    // From above: both classes declare a method like `app.A.M` and like
    // `app.J.M`, and `app.B` declares none.
    let a = ws.path("app/A.cls");
    session.open(&a, CLASS_A);
    let (found, warnings) = implementation(&mut session, &a, CLASS_A, "M()", 0);
    assert_eq!(
        found,
        sorted(vec![
            name_in(&ws.path("app/D.cls"), CLASS_D, "VOID M(", "M"),
            name_in(&ws.path("app/E.cls"), CLASS_E, "VOID M(", "M"),
        ])
    );
    assert_eq!(warnings, Vec::<String>::new());
    let j = ws.path("app/J.cls");
    session.open(&j, IFACE_J);
    let (found, _) = implementation(&mut session, &j, IFACE_J, "M()", 0);
    assert_eq!(
        found,
        sorted(vec![
            name_in(&ws.path("app/D.cls"), CLASS_D, "VOID M(", "M"),
            name_in(&ws.path("app/E.cls"), CLASS_E, "VOID M(", "M"),
        ])
    );
}

// ---------------------------------------------------------------------------
// A class-typed parameter means the class its own file names
// ---------------------------------------------------------------------------

const PERSON_1: &str = "CLASS p1.Person:\nEND CLASS.\n";
const PERSON_2: &str = "CLASS p2.Person:\nEND CLASS.\n";

const CLASS_K: &str = "USING p1.*.\n\
    CLASS app.K:\n\
    \x20   METHOD PUBLIC VOID M(INPUT x AS Person):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// `Person` here is another class: this is an overload of `app.K.M`.
const CLASS_L: &str = "USING p2.*.\n\
    CLASS app.L INHERITS app.K:\n\
    \x20   METHOD PUBLIC VOID M(INPUT x AS Person):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// The same `Person`: an override.
const CLASS_N: &str = "USING p1.*.\n\
    CLASS app.N INHERITS app.K:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID M(INPUT x AS Person):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn class_typed_parameters_are_compared_by_the_class_not_the_spelling() {
    let ws = small(&[
        ("p1/Person.cls", PERSON_1),
        ("p2/Person.cls", PERSON_2),
        ("app/K.cls", CLASS_K),
        ("app/L.cls", CLASS_L),
        ("app/N.cls", CLASS_N),
    ]);
    let k = ws.path("app/K.cls");
    let l = ws.path("app/L.cls");
    let n = ws.path("app/N.cls");
    let mut session = Session::start(&ws.root);
    session.open(&k, CLASS_K);

    // Only the method with the same `Person` overrides.
    let (found, warnings) = implementation(&mut session, &k, CLASS_K, "M(", 0);
    assert_eq!(found, vec![name_in(&n, CLASS_N, "VOID M(", "M")]);
    assert_eq!(warnings, Vec::<String>::new());

    // The overload has no super method, and says nothing of doubt.
    session.open(&l, CLASS_L);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&l, CLASS_L, "M(", 0),
    );
    assert_eq!(answer.result, json!({"locations": [], "gaps": []}));
    session.open(&n, CLASS_N);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&n, CLASS_N, "M(", 0),
    );
    assert_eq!(
        answer.result,
        json!({"locations": [name_in(&k, CLASS_K, "VOID M(", "M")], "gaps": []})
    );
}

const GONE_PARENT: &str = "CLASS app.GoneParent:\n\
    \x20   METHOD PUBLIC VOID M(INPUT x AS vendor.Missing):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const GONE_CHILD: &str = "CLASS app.GoneChild INHERITS app.GoneParent:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID M(INPUT x AS vendor.Missing):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_class_name_that_resolves_nowhere_is_one_name_when_both_lists_write_it_alike() {
    let ws = small(&[
        ("app/GoneParent.cls", GONE_PARENT),
        ("app/GoneChild.cls", GONE_CHILD),
    ]);
    let parent = ws.path("app/GoneParent.cls");
    let mut session = Session::start(&ws.root);
    session.open(&parent, GONE_PARENT);
    let (found, warnings) = implementation(&mut session, &parent, GONE_PARENT, "M(", 0);
    assert_eq!(
        found,
        vec![name_in(
            &ws.path("app/GoneChild.cls"),
            GONE_CHILD,
            "VOID M(",
            "M"
        )]
    );
    assert_eq!(warnings, Vec::<String>::new());
}

// ---------------------------------------------------------------------------
// An open buffer is read for the supertypes too
// ---------------------------------------------------------------------------

const PARENT_DISK: &str = "CLASS app.Parent:\n\
    \x20   METHOD PUBLIC VOID Other():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const PARENT_BUFFER: &str = "CLASS app.Parent:\n\
    \x20   METHOD PUBLIC VOID Other():\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC VOID Fresh():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const CHILD: &str = "CLASS app.Child INHERITS app.Parent:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Fresh():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_super_method_is_read_from_the_open_buffer_of_the_parent() {
    let ws = small(&[("app/Parent.cls", PARENT_DISK), ("app/Child.cls", CHILD)]);
    let parent = ws.path("app/Parent.cls");
    let child = ws.path("app/Child.cls");
    let mut session = Session::start(&ws.root);
    session.open(&parent, PARENT_BUFFER);
    session.open(&child, CHILD);

    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&child, CHILD, "Fresh", 0),
    );
    assert_eq!(
        answer.result,
        json!({
            "locations": [name_in(&parent, PARENT_BUFFER, "VOID Fresh(", "Fresh")],
            "gaps": []
        })
    );
}

// ---------------------------------------------------------------------------
// Root-relative search paths
// ---------------------------------------------------------------------------

const ROOT_RELATIVE: &str = "[workspace]\nname = \"hierarchy\"\n\
    [workspace.sources]\nroot_relative_include_paths = [\".\"]\n";

const ROOT_BASE: &str = "CLASS app.RootBase:\n\
    \x20   METHOD PUBLIC VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const ROOT_HEIR: &str = "CLASS app.RootHeir INHERITS app.RootBase:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_class_found_through_a_root_relative_path_is_resolved() {
    let ws = Workspace::new(&[
        ("oxabl.toml", ROOT_RELATIVE),
        ("app/RootBase.cls", ROOT_BASE),
        ("app/RootHeir.cls", ROOT_HEIR),
    ]);
    let base = ws.path("app/RootBase.cls");
    let heir = ws.path("app/RootHeir.cls");
    let mut session = Session::start(&ws.root);
    session.open(&base, ROOT_BASE);
    session.open(&heir, ROOT_HEIR);

    let item = prepared(&mut session, &base, ROOT_BASE, "app.RootBase", 0);
    let answer = subtypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    assert_eq!(found, vec![node("app.RootHeir", CLASS, "INHERITS", &heir)]);

    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&heir, ROOT_HEIR, "M()", 0),
    );
    assert_eq!(
        answer.result,
        json!({"locations": [name_in(&base, ROOT_BASE, "VOID M(", "M")], "gaps": []})
    );
}

// ---------------------------------------------------------------------------
// Built-in types, and a cursor on no method
// ---------------------------------------------------------------------------

const MY_ERR: &str = "USING Progress.Lang.*.\n\
    CLASS app.MyErr INHERITS AppError:\n\
    END CLASS.\n";

const SUB_ERR: &str = "CLASS app.SubErr INHERITS app.MyErr:\n\
    END CLASS.\n";

const ERR_USE: &str = "DEFINE VARIABLE e AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\n\
    DEFINE VARIABLE x AS app.Gone NO-UNDO.\n\
    o:ToString().\n\
    x:Foo().\n";

#[test]
fn a_built_in_type_lists_the_workspace_classes_that_extend_it() {
    let ws = small(&[
        ("app/MyErr.cls", MY_ERR),
        ("app/SubErr.cls", SUB_ERR),
        ("use.p", ERR_USE),
    ]);
    let user = ws.path("use.p");
    let mut session = Session::start(&ws.root);
    session.open(&user, ERR_USE);

    let answer = ask(
        &mut session,
        "textDocument/implementation",
        position(&user, ERR_USE, "AppError", 0),
    );
    assert_eq!(
        locations(&answer.result),
        sorted(vec![
            location(&ws.path("app/MyErr.cls"), MY_ERR, "app.MyErr", 0),
            location(&ws.path("app/SubErr.cls"), SUB_ERR, "app.SubErr", 0),
        ])
    );
    assert_eq!(answer.shown.len(), 1, "{:?}", answer.shown);
    assert!(
        answer.shown[0].contains("only the classes of the workspace are listed"),
        "{}",
        answer.shown[0]
    );

    // The item of the built-in type is the name at the cursor, with no file
    // of its own; its subtypes are the workspace classes that name it.
    let item = prepared(&mut session, &user, ERR_USE, "AppError", 0);
    assert_eq!(item["name"], json!("Progress.Lang.AppError"));
    assert_eq!(item["kind"], json!(CLASS));
    assert_eq!(item["uri"], json!(file_uri(&user)));
    let answer = subtypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert!(marker.is_some(), "only workspace classes are listed");
    assert_eq!(
        found,
        vec![node(
            "app.MyErr",
            CLASS,
            "INHERITS",
            &ws.path("app/MyErr.cls")
        )]
    );
}

const LIST_USE: &str = "DEFINE VARIABLE l AS OpenEdge.Core.Collections.IList NO-UNDO.\n\
    l:Size().\n";

/// A built-in interface shows the interfaces that it extends: `IList` extends `ICollection`,
/// which extends `IIterable`.
#[test]
fn a_built_in_interface_shows_the_interfaces_that_it_extends() {
    let ws = small(&[("use.p", LIST_USE)]);
    let user = ws.path("use.p");
    let mut session = Session::start(&ws.root);
    session.open(&user, LIST_USE);

    let item = prepared(&mut session, &user, LIST_USE, "IList", 0);
    assert_eq!(item["name"], json!("OpenEdge.Core.Collections.IList"));
    let answer = supertypes(&mut session, &item);
    let (_, found) = without_marker(&answer.result);
    let shown: Vec<(&str, &str)> = found
        .iter()
        .map(|n| (n.name.as_str(), n.detail.as_str()))
        .collect();
    let built_in = "INHERITS (built-in type, no source file)";
    assert!(
        shown.contains(&("OpenEdge.Core.Collections.ICollection", built_in)),
        "{shown:?}"
    );
    assert!(
        shown.contains(&("OpenEdge.Core.Collections.IIterable", built_in)),
        "{shown:?}"
    );
    assert!(
        found.iter().all(|n| n.name != "Progress.Lang.Object"),
        "an interface has no parent class: {shown:?}"
    );

    // And `ICollection`, one step up, extends `IIterable`.
    let item = answer
        .result
        .as_array()
        .expect("items")
        .iter()
        .find(|item| item["name"] == json!("OpenEdge.Core.Collections.ICollection"))
        .expect("ICollection")
        .clone();
    let answer = supertypes(&mut session, &item);
    let (_, found) = without_marker(&answer.result);
    assert!(
        found
            .iter()
            .any(|n| n.name == "OpenEdge.Core.Collections.IIterable"),
        "{found:?}"
    );
}

#[test]
fn the_name_of_a_built_in_type_in_a_header_is_the_item_asked_about() {
    let ws = small(&[("app/MyErr.cls", MY_ERR)]);
    let my_err = ws.path("app/MyErr.cls");
    let mut session = Session::start(&ws.root);
    session.open(&my_err, MY_ERR);
    let item = prepared(&mut session, &my_err, MY_ERR, "AppError", 0);
    assert_eq!(item["name"], json!("Progress.Lang.AppError"));
    assert_eq!(item["uri"], json!(file_uri(&my_err)));
    assert_eq!(item["selectionRange"], range(MY_ERR, "AppError", 0));
}

#[test]
fn a_method_of_a_built_in_class_has_no_implementations_that_oxabl_lists() {
    let ws = small(&[("use.p", ERR_USE)]);
    let user = ws.path("use.p");
    let mut session = Session::start(&ws.root);
    session.open(&user, ERR_USE);
    let (found, warnings) = implementation(&mut session, &user, ERR_USE, "ToString", 0);
    assert_eq!(found, Vec::<Value>::new());
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(
        warnings[0].contains("no class or method of the workspace at the cursor"),
        "{}",
        warnings[0]
    );
}

#[test]
fn a_cursor_on_no_method_is_not_an_answer_about_overrides() {
    let ws = small(&[("use.p", ERR_USE)]);
    let user = ws.path("use.p");
    let mut session = Session::start(&ws.root);
    session.open(&user, ERR_USE);

    // On a variable, on a call through a type that does not resolve, and on
    // a call of a built-in method.
    for needle in ["e AS", "Foo", "ToString"] {
        let answer = ask(
            &mut session,
            "oxabl/superMethod",
            position(&user, ERR_USE, needle, 0),
        );
        assert_eq!(answer.result["locations"], json!([]), "{needle}");
        assert_eq!(answer.result["gaps"], json!([]), "{needle}");
        let reason = answer.result["notAMethod"].as_str().unwrap_or_else(|| {
            panic!("`{needle}` gave no reason: {}", answer.result);
        });
        assert!(reason.contains("no method at the cursor"), "{reason}");
    }
}

// ---------------------------------------------------------------------------
// Smaller answers
// ---------------------------------------------------------------------------

const CYCLE_X: &str = "CLASS app.X INHERITS app.Y:\n\
    \x20   METHOD PUBLIC VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const CYCLE_Y: &str = "CLASS app.Y INHERITS app.X:\n\
    \x20   METHOD PUBLIC VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_class_in_an_inheritance_cycle_is_not_its_own_implementation() {
    let ws = small(&[("app/X.cls", CYCLE_X), ("app/Y.cls", CYCLE_Y)]);
    let x = ws.path("app/X.cls");
    let mut session = Session::start(&ws.root);
    session.open(&x, CYCLE_X);
    let (found, _) = implementation(&mut session, &x, CYCLE_X, "M()", 0);
    assert_eq!(
        found,
        vec![name_in(&ws.path("app/Y.cls"), CYCLE_Y, "VOID M(", "M")]
    );
}

const FRESH: &str = "CLASS app.Fresh INHERITS app.Shape:\n\
    END CLASS.\n";

#[test]
fn a_class_that_is_not_saved_yet_is_a_subtype() {
    let ws = Workspace::standard();
    let shape = ws.path("app/Shape.cls");
    let fresh = ws.path("app/Fresh.cls");
    assert!(!fresh.exists());
    let mut session = Session::start(&ws.root);
    session.open(&shape, SHAPE);
    session.open(&fresh, FRESH);

    let item = prepared(&mut session, &shape, SHAPE, "app.Shape", 0);
    let answer = subtypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None);
    let names: Vec<&str> = found.iter().map(|n| n.name.as_str()).collect();
    assert_eq!(names, ["app.Fresh", "app.Plain", "app.Polygon"]);
}

#[test]
fn a_class_with_no_parent_shows_progress_lang_object() {
    let ws = Workspace::standard();
    let unrelated = ws.path("app/Unrelated.cls");
    let mut session = Session::start(&ws.root);
    session.open(&unrelated, UNRELATED);

    let item = prepared(&mut session, &unrelated, UNRELATED, "app.Unrelated", 0);
    let answer = supertypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(marker, None, "{}", answer.result);
    assert_eq!(
        found,
        vec![node(
            "Progress.Lang.Object",
            CLASS,
            "INHERITS (built-in type, no source file)",
            &unrelated
        )]
    );

    // And the class is below it.
    let object = answer.result[0].clone();
    let answer = subtypes(&mut session, &object);
    let (marker, found) = without_marker(&answer.result);
    assert!(marker.is_some(), "only workspace classes are listed");
    let names: Vec<&str> = found.iter().map(|n| n.name.as_str()).collect();
    assert!(names.contains(&"app.Unrelated"), "{names:?}");
    assert!(names.contains(&"app.Shape"), "{names:?}");
    assert!(!names.contains(&"app.Polygon"), "has a parent: {names:?}");
}

// ---------------------------------------------------------------------------
// The header resolves as go to definition does
// ---------------------------------------------------------------------------

/// What a supertype name stands for.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Means {
    /// A class of the workspace: go to definition finds its file.
    Class,
    /// A built-in type: no file, and an item with a name and no place of its own.
    Builtin,
    /// A name that does not resolve.
    Nothing,
}

#[test]
fn a_supertype_name_means_what_go_to_definition_says_it_means() {
    // (file, text, the written name at the cursor, what it means)
    let mut cases: Vec<(&str, &str, &str, Means)> = vec![
        (
            "par/A.cls",
            "CLASS par.A INHERITS app.Shape:\nEND CLASS.\n",
            "app.Shape:",
            Means::Class,
        ),
        (
            "par/B.cls",
            "USING app.Shape.\nCLASS par.B INHERITS Shape:\nEND CLASS.\n",
            "Shape:",
            Means::Class,
        ),
        (
            "par/C.cls",
            "USING app.*.\nCLASS par.C INHERITS Shape:\nEND CLASS.\n",
            "Shape:",
            Means::Class,
        ),
        (
            "par/D.cls",
            "CLASS par.D INHERITS Progress.Lang.AppError:\nEND CLASS.\n",
            "AppError:",
            Means::Builtin,
        ),
        (
            "par/E.cls",
            "USING Progress.Lang.*.\nCLASS par.E INHERITS AppError:\nEND CLASS.\n",
            "AppError:",
            Means::Builtin,
        ),
        (
            "par/F.cls",
            "CLASS par.F INHERITS AppError:\nEND CLASS.\n",
            "AppError:",
            Means::Builtin,
        ),
        (
            "par/G.cls",
            "USING app.*.\nCLASS par.G INHERITS Gone:\nEND CLASS.\n",
            "Gone:",
            Means::Nothing,
        ),
    ];
    // The package and the class name are read as the file system reads them: `APP.shape`
    // is `app/Shape.cls` only on a file system that ignores case, as the one of Windows.
    if cfg!(unix) {
        cases.push((
            "par/H.cls",
            "CLASS par.H INHERITS APP.shape:\nEND CLASS.\n",
            "shape:",
            Means::Nothing,
        ));
    }
    let mut files: Vec<(&str, &str)> = vec![("oxabl.toml", CONFIG), ("app/Shape.cls", SHAPE)];
    files.extend(cases.iter().map(|(file, text, ..)| (*file, *text)));
    let ws = Workspace::new(&files);
    let mut session = Session::start(&ws.root);
    for (file, text, needle, means) in cases {
        let path = ws.path(file);
        session.open(&path, text);
        let defined = ask(
            &mut session,
            "textDocument/definition",
            position(&path, text, needle, 0),
        );
        let defined = locations(&defined.result);
        let class_name = text
            .lines()
            .find_map(|line| line.strip_prefix("CLASS "))
            .and_then(|line| line.split_whitespace().next())
            .unwrap();
        let item = prepared(&mut session, &path, text, class_name, 0);
        let answer = supertypes(&mut session, &item);
        let found = nodes(&answer.result);
        assert_eq!(found.len(), 1, "{file}: {:?}", answer.result);
        let found = &found[0];
        match means {
            Means::Class => {
                assert_eq!(defined.len(), 1, "{file}: go to definition: {defined:?}");
                assert_eq!(found.uri, defined[0]["uri"].as_str().unwrap(), "{file}");
                assert_eq!(found.kind, CLASS, "{file}");
            }
            Means::Builtin => {
                assert_eq!(defined, Vec::<Value>::new(), "{file}");
                assert_eq!(found.name, "Progress.Lang.AppError", "{file}");
                assert!(found.detail.contains("built-in type"), "{file}: {found:?}");
            }
            Means::Nothing => {
                assert_eq!(defined, Vec::<Value>::new(), "{file}");
                assert_eq!(found.kind, NULL, "{file}: {found:?}");
                assert!(found.detail.starts_with("unresolved"), "{file}: {found:?}");
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Fail-closed cases: built-in names, cut lists, enums and access
// ---------------------------------------------------------------------------

const BROKEN_APP_ERROR: &str = "CLASS app.AppError INHERITS Progress.Lang.AppError:\n\
    \x20   METHOD PUBLIC VOID (:\n\
    END CLASS.\n";

const OTHER_ERR: &str = "CLASS app.Other INHERITS Progress.Lang.AppError:\n\
    END CLASS.\n";

const SHADOW_USE: &str = "USING app.*.\n\
    DEFINE VARIABLE e AS AppError NO-UNDO.\n";

#[test]
fn a_workspace_class_that_oxabl_cannot_read_is_not_taken_for_the_built_in_type() {
    // `app.AppError` does not parse, so it is not known; the compiler would
    // not pick `Progress.Lang.AppError` for the name either.
    let ws = small(&[
        ("app/AppError.cls", BROKEN_APP_ERROR),
        ("app/Other.cls", OTHER_ERR),
        ("use.p", SHADOW_USE),
    ]);
    let user = ws.path("use.p");
    let mut session = Session::start(&ws.root);
    session.open(&user, SHADOW_USE);

    let answer = ask(
        &mut session,
        "textDocument/prepareTypeHierarchy",
        position(&user, SHADOW_USE, "AppError", 0),
    );
    assert_eq!(
        answer.result.as_array().map_or(0, Vec::len),
        0,
        "no item: {}",
        answer.result
    );
    let (found, _) = implementation(&mut session, &user, SHADOW_USE, "AppError", 0);
    assert_eq!(found, Vec::<Value>::new());
}

const CT_IFACE: &str = "INTERFACE app.IT:\n\
    \x20   METHOD PUBLIC CHARACTER ToString().\n\
    END INTERFACE.\n";

const CT_CLASS: &str = "CLASS app.CT IMPLEMENTS app.IT:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER ToString():\n\
    \x20       RETURN \"ct\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn an_interface_match_does_not_hide_an_override_of_an_object_method() {
    let ws = small(&[("app/IT.cls", CT_IFACE), ("app/CT.cls", CT_CLASS)]);
    let ct = ws.path("app/CT.cls");
    let mut session = Session::start(&ws.root);
    session.open(&ct, CT_CLASS);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&ct, CT_CLASS, "ToString()", 0),
    );
    assert_eq!(
        answer.result["locations"],
        json!([name_in(
            &ws.path("app/IT.cls"),
            CT_IFACE,
            "CHARACTER ToString(",
            "ToString"
        )])
    );
    let gaps = answer.result["gaps"].as_array().expect("gaps");
    assert!(
        gaps.iter().any(|gap| gap
            .as_str()
            .unwrap_or_default()
            .contains("Progress.Lang.Object")),
        "{gaps:?}"
    );
}

const ENUM_COLOR: &str = "ENUM app.Color:\n\
    \x20   DEFINE ENUM Red Green.\n\
    END ENUM.\n";

#[test]
fn an_enum_says_that_its_built_in_parent_is_not_listed() {
    let ws = small(&[("app/Color.cls", ENUM_COLOR)]);
    let color = ws.path("app/Color.cls");
    let mut session = Session::start(&ws.root);
    session.open(&color, ENUM_COLOR);
    let item = prepared(&mut session, &color, ENUM_COLOR, "app.Color", 0);
    let answer = supertypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(found, Vec::new(), "{}", answer.result);
    let marker = marker.expect("an enum with no listed parent must say so");
    assert!(marker.contains("is an enum"), "{marker}");
}

const PROTECTED_BASE: &str = "CLASS app.PBase:\n\
    \x20   METHOD PROTECTED VOID M():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const PROTECTED_HEIR: &str = "CLASS app.PHeir INHERITS app.PBase IMPLEMENTS app.I:\n\
    END CLASS.\n";

#[test]
fn a_method_that_is_not_public_does_not_implement_an_interface_method() {
    let ws = small(&[
        ("app/I.cls", IFACE_I),
        ("app/Base.cls", CLASS_BASE),
        ("app/C.cls", CLASS_C),
        ("app/PBase.cls", PROTECTED_BASE),
        ("app/PHeir.cls", PROTECTED_HEIR),
    ]);
    let i = ws.path("app/I.cls");
    let mut session = Session::start(&ws.root);
    session.open(&i, IFACE_I);
    let (found, _) = implementation(&mut session, &i, IFACE_I, "M()", 0);
    // `app.C` has the public `app.Base.M`; `app.PHeir` has only a protected
    // one.
    assert_eq!(
        found,
        vec![name_in(
            &ws.path("app/Base.cls"),
            CLASS_BASE,
            "VOID M(",
            "M"
        )]
    );
}

#[test]
fn a_list_of_many_classes_is_cut_and_says_so() {
    let base = "CLASS app.Base:\nEND CLASS.\n";
    let names: Vec<String> = (0..1_100).map(|n| format!("app/B{n:04}.cls")).collect();
    let texts: Vec<String> = (0..1_100)
        .map(|n| format!("CLASS app.B{n:04} INHERITS app.Base:\nEND CLASS.\n"))
        .collect();
    let mut files: Vec<(&str, &str)> = vec![("oxabl.toml", CONFIG), ("app/Base.cls", base)];
    files.extend(
        names
            .iter()
            .map(String::as_str)
            .zip(texts.iter().map(String::as_str)),
    );
    let ws = Workspace::new(&files);
    let base_path = ws.path("app/Base.cls");
    let mut session = Session::start(&ws.root);
    session.open(&base_path, base);
    let item = prepared(&mut session, &base_path, base, "app.Base", 0);

    let answer = subtypes(&mut session, &item);
    let (marker, found) = without_marker(&answer.result);
    assert_eq!(found.len(), 1_000);
    let marker = marker.expect("a cut list must be marked");
    assert!(marker.contains("the list is cut"), "{marker}");

    let (found, warnings) = implementation(&mut session, &base_path, base, "app.Base", 0);
    assert_eq!(found.len(), 1_000);
    assert!(
        warnings.iter().any(|w| w.contains("the list is cut")),
        "{warnings:?}"
    );
}

// ---------------------------------------------------------------------------
// Parameter lists that an include writes
// ---------------------------------------------------------------------------

/// Each parameter starts with a preprocessor name that has no value.
const PARAMS_I: &str = "{&IO}INPUT pcA AS CHARACTER,\n\
    {&IO}INPUT piB AS INTEGER\n";

const INC_BASE: &str = "CLASS app.IncBase ABSTRACT:\n\
    \x20   METHOD PUBLIC ABSTRACT VOID Init({params.i}).\n\
    END CLASS.\n";

const INC_DERIVED: &str = "CLASS app.IncDerived INHERITS app.IncBase:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Init({params.i}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn parameter_lists_from_one_include_are_compared_after_preprocessing() {
    let ws = small(&[
        ("params.i", PARAMS_I),
        ("app/IncBase.cls", INC_BASE),
        ("app/IncDerived.cls", INC_DERIVED),
    ]);
    let base = ws.path("app/IncBase.cls");
    let derived = ws.path("app/IncDerived.cls");
    let mut session = Session::start(&ws.root);
    session.open(&derived, INC_DERIVED);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&derived, INC_DERIVED, "Init(", 0),
    );
    assert_eq!(
        answer.result,
        json!({"locations": [name_in(&base, INC_BASE, "VOID Init(", "Init")], "gaps": []})
    );

    session.open(&base, INC_BASE);
    let (found, warnings) = implementation(&mut session, &base, INC_BASE, "Init(", 0);
    assert_eq!(
        found,
        vec![name_in(&derived, INC_DERIVED, "VOID Init(", "Init")]
    );
    assert_eq!(warnings, Vec::<String>::new());
}

const NO_BASE: &str = "CLASS app.NoBase ABSTRACT:\n\
    \x20   METHOD PUBLIC ABSTRACT VOID Init({nope.i}).\n\
    END CLASS.\n";

const NO_DERIVED: &str = "CLASS app.NoDerived INHERITS app.NoBase:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Init(INPUT pcA AS CHARACTER):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// The list is read, but an include that does not resolve comes first and
/// can define `IO`.
const HALF_BASE: &str = "{defs.i}\n\
    CLASS app.HalfBase ABSTRACT:\n\
    \x20   METHOD PUBLIC ABSTRACT VOID Init({params.i}).\n\
    END CLASS.\n";

const HALF_DERIVED: &str = "CLASS app.HalfDerived INHERITS app.HalfBase:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Init({params.i}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const CANNOT_COMPARE: &str = "with parameters oxabl cannot compare: it may be an overload";

#[test]
fn a_parameter_list_whose_expansion_is_not_known_is_not_compared() {
    let ws = small(&[
        ("params.i", PARAMS_I),
        ("app/NoBase.cls", NO_BASE),
        ("app/NoDerived.cls", NO_DERIVED),
        ("app/HalfBase.cls", HALF_BASE),
        ("app/HalfDerived.cls", HALF_DERIVED),
    ]);
    let mut session = Session::start(&ws.root);
    for (base, base_text, derived, derived_text) in [
        ("app/NoBase.cls", NO_BASE, "app/NoDerived.cls", NO_DERIVED),
        (
            "app/HalfBase.cls",
            HALF_BASE,
            "app/HalfDerived.cls",
            HALF_DERIVED,
        ),
    ] {
        let base = ws.path(base);
        let derived = ws.path(derived);
        session.open(&derived, derived_text);
        let answer = ask(
            &mut session,
            "oxabl/superMethod",
            position(&derived, derived_text, "Init(", 0),
        );
        assert_eq!(
            answer.result["locations"],
            json!([name_in(&base, base_text, "VOID Init(", "Init")]),
            "{}",
            derived.display()
        );
        let gaps = answer.result["gaps"].as_array().unwrap();
        assert_eq!(gaps.len(), 1, "{gaps:?}");
        assert!(
            gaps[0].as_str().unwrap().contains(CANNOT_COMPARE),
            "{gaps:?}"
        );

        session.open(&base, base_text);
        let (found, warnings) = implementation(&mut session, &base, base_text, "Init(", 0);
        assert_eq!(
            found,
            vec![name_in(&derived, derived_text, "VOID Init(", "Init")]
        );
        assert!(
            warnings.iter().any(|w| w.contains(CANNOT_COMPARE)),
            "{warnings:?}"
        );
    }
}

/// The mode of the parameter is the value of `MODE` in the file that
/// includes it.
const MODE_I: &str = "{&MODE} pcA AS CHARACTER\n";

const MODE_BASE: &str = "&SCOPED-DEFINE MODE INPUT\n\
    CLASS app.ModeBase:\n\
    \x20   METHOD PUBLIC VOID Init({mode.i}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const MODE_SAME: &str = "&SCOPED-DEFINE MODE INPUT\n\
    CLASS app.ModeSame INHERITS app.ModeBase:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Init({mode.i}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// `OUTPUT`: an overload of `app.ModeBase:Init`.
const MODE_OTHER: &str = "&SCOPED-DEFINE MODE OUTPUT\n\
    CLASS app.ModeOther INHERITS app.ModeBase:\n\
    \x20   METHOD PUBLIC VOID Init({mode.i}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn one_include_with_two_preprocessor_values_gives_two_lists() {
    let ws = small(&[
        ("mode.i", MODE_I),
        ("app/ModeBase.cls", MODE_BASE),
        ("app/ModeSame.cls", MODE_SAME),
        ("app/ModeOther.cls", MODE_OTHER),
    ]);
    let base = ws.path("app/ModeBase.cls");
    let same = ws.path("app/ModeSame.cls");
    let other = ws.path("app/ModeOther.cls");
    let mut session = Session::start(&ws.root);
    session.open(&base, MODE_BASE);
    let (found, warnings) = implementation(&mut session, &base, MODE_BASE, "Init(", 0);
    assert_eq!(found, vec![name_in(&same, MODE_SAME, "VOID Init(", "Init")]);
    assert_eq!(warnings, Vec::<String>::new());

    session.open(&same, MODE_SAME);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&same, MODE_SAME, "Init(", 0),
    );
    assert_eq!(
        answer.result,
        json!({"locations": [name_in(&base, MODE_BASE, "VOID Init(", "Init")], "gaps": []})
    );
    session.open(&other, MODE_OTHER);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&other, MODE_OTHER, "Init(", 0),
    );
    assert_eq!(answer.result, json!({"locations": [], "gaps": []}));
}

// ---------------------------------------------------------------------------
// `LIKE` parameters
// ---------------------------------------------------------------------------

/// No mode (`INPUT`), a prefix with no value, and a field of a database table.
const LIKE_I: &str = "/* the parameters of a form */\n\
    \x20  {&prefix}pcCode LIKE item.code,\n\
    \x20  {&prefix}piQty AS INTEGER\n";

const LIKE_BASE: &str = "CLASS app.LikeBase ABSTRACT:\n\
    \x20   METHOD PUBLIC ABSTRACT VOID Fill(\n\
    \x20   {like.i}).\n\
    END CLASS.\n";

const LIKE_DERIVED: &str = "CLASS app.LikeDerived INHERITS app.LikeBase:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Fill(\n\
    \x20       {like.i}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// A temp-table named like the database table: below it, `LIKE item.code`
/// reads the temp-table.
const LIKE_MID: &str = "CLASS app.LikeMid INHERITS app.LikeBase ABSTRACT:\n\
    \x20   DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code AS INTEGER.\n\
    END CLASS.\n";

const LIKE_LEAF: &str = "CLASS app.LikeLeaf INHERITS app.LikeMid:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Fill({like.i}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn like_parameters_written_alike_name_one_field_unless_a_temp_table_can_hide_it() {
    let ws = small(&[
        ("like.i", LIKE_I),
        ("app/LikeBase.cls", LIKE_BASE),
        ("app/LikeDerived.cls", LIKE_DERIVED),
        ("app/LikeMid.cls", LIKE_MID),
        ("app/LikeLeaf.cls", LIKE_LEAF),
    ]);
    let base = ws.path("app/LikeBase.cls");
    let derived = ws.path("app/LikeDerived.cls");
    let leaf = ws.path("app/LikeLeaf.cls");
    let mut session = Session::start(&ws.root);
    let base_fill = name_in(&base, LIKE_BASE, "VOID Fill(", "Fill");

    session.open(&derived, LIKE_DERIVED);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&derived, LIKE_DERIVED, "Fill(", 0),
    );
    assert_eq!(
        answer.result,
        json!({"locations": [base_fill.clone()], "gaps": []})
    );

    session.open(&leaf, LIKE_LEAF);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&leaf, LIKE_LEAF, "Fill(", 0),
    );
    assert_eq!(answer.result["locations"], json!([base_fill]));
    let gaps = answer.result["gaps"].as_array().unwrap();
    assert_eq!(gaps.len(), 1, "{gaps:?}");
    assert!(
        gaps[0].as_str().unwrap().contains(CANNOT_COMPARE),
        "{gaps:?}"
    );

    session.open(&base, LIKE_BASE);
    let (found, warnings) = implementation(&mut session, &base, LIKE_BASE, "Fill(", 0);
    assert_eq!(
        found,
        sorted(vec![
            name_in(&derived, LIKE_DERIVED, "VOID Fill(", "Fill"),
            name_in(&leaf, LIKE_LEAF, "VOID Fill(", "Fill"),
        ])
    );
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(
        warnings[0].contains("`app.LikeLeaf` declares `Fill`")
            && !warnings[0].contains("app.LikeDerived"),
        "{warnings:?}"
    );
}

const LIKE_M: &str = "M(INPUT p LIKE item.code)";

/// `app.LB` declares `M` with a `LIKE` parameter.
const LIKE_LB: &str = "CLASS app.LB:\n\
    \x20   METHOD PUBLIC VOID M(INPUT p LIKE item.code):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// An interface with the same `M`.
const LIKE_LI: &str = "INTERFACE app.LI:\n\
    \x20   METHOD PUBLIC VOID M(INPUT p LIKE item.code).\n\
    END INTERFACE.\n";

/// A class whose header is `header`, with `body` before an override of `M`
/// written as in `app.LB`.
fn like_class(header: &str, body: &str) -> String {
    format!(
        "CLASS {header}:\n{body}\
         \x20   METHOD PUBLIC OVERRIDE VOID {LIKE_M}:\n\
         \x20   END METHOD.\n\
         END CLASS.\n"
    )
}

/// The super methods of `M` in `file`, and the classes the gaps say oxabl
/// cannot compare.
fn like_super(ws: &Workspace, file: &str, text: &str) -> (Vec<Value>, Vec<String>) {
    let path = ws.path(file);
    let mut session = Session::start(&ws.root);
    session.open(&path, text);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&path, text, LIKE_M, 0),
    );
    let gaps = answer.result["gaps"]
        .as_array()
        .unwrap()
        .iter()
        .map(|gap| gap.as_str().unwrap().to_string())
        .filter(|gap| gap.contains(CANNOT_COMPARE))
        .collect();
    (locations(&answer.result["locations"]), gaps)
}

#[test]
fn a_like_parameter_is_not_compared_when_a_temp_table_or_buffer_can_name_its_table() {
    let tt = "    DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code AS INTEGER.\n";
    let buffer = "    DEFINE PRIVATE BUFFER item FOR customer.\n";
    let compared = |gaps: &[String]| -> Vec<String> {
        gaps.iter()
            .map(|gap| gap.split('`').nth(1).unwrap_or_default().to_string())
            .collect()
    };
    // The control: nothing can name `item`, so both read the database table.
    let derived = like_class("app.LD INHERITS app.LB", "");
    let ws = small(&[("app/LB.cls", LIKE_LB), ("app/LD.cls", &derived)]);
    let (found, gaps) = like_super(&ws, "app/LD.cls", &derived);
    assert_eq!(found.len(), 1);
    assert_eq!(gaps, Vec::<String>::new(), "the control");

    // In the subclass: a buffer, a temp-table, members an include hides.
    for (what, body) in [
        ("a buffer", buffer.to_string()),
        ("a temp-table", tt.to_string()),
        ("an unread include", "    {tt.i}\n".to_string()),
    ] {
        let derived = like_class("app.LD INHERITS app.LB", &body);
        let ws = small(&[("app/LB.cls", LIKE_LB), ("app/LD.cls", &derived)]);
        let (found, gaps) = like_super(&ws, "app/LD.cls", &derived);
        assert_eq!(found.len(), 1, "{what}");
        assert_eq!(compared(&gaps), ["app.LB"], "{what}");
    }

    // In the base itself.
    let base = LIKE_LB.replace("CLASS app.LB:\n", &format!("CLASS app.LB:\n{tt}"));
    let derived = like_class("app.LD INHERITS app.LB", "");
    let ws = small(&[("app/LB.cls", &base), ("app/LD.cls", &derived)]);
    let (_, gaps) = like_super(&ws, "app/LD.cls", &derived);
    assert_eq!(compared(&gaps), ["app.LB"], "in the base");

    // Another `EXTENT`.
    let derived = like_class("app.LD INHERITS app.LB", "")
        .replace("LIKE item.code)", "LIKE item.code EXTENT 2)");
    let ws = small(&[("app/LB.cls", LIKE_LB), ("app/LD.cls", &derived)]);
    let path = ws.path("app/LD.cls");
    let mut session = Session::start(&ws.root);
    session.open(&path, &derived);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&path, &derived, "M(", 0),
    );
    assert_eq!(answer.result["locations"].as_array().unwrap().len(), 1);
    assert!(
        answer.result["gaps"][0]
            .as_str()
            .unwrap()
            .contains(CANNOT_COMPARE),
        "another extent: {}",
        answer.result
    );
}

#[test]
fn an_interface_like_parameter_is_compared_with_every_type_above_the_class() {
    let tt = "    DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code AS INTEGER.\n";
    let compared = |gaps: &[String]| -> Vec<String> {
        let mut names: Vec<String> = gaps
            .iter()
            .map(|gap| gap.split('`').nth(1).unwrap_or_default().to_string())
            .collect();
        names.sort();
        names
    };
    // A temp-table above the matched parent: the class sees it and the
    // interface does not.
    let grand = format!("CLASS app.LG:\n{tt}END CLASS.\n");
    let parent = LIKE_LB.replace("CLASS app.LB:", "CLASS app.LB INHERITS app.LG:");
    let class = like_class("app.LC INHERITS app.LB IMPLEMENTS app.LI", "");
    let ws = small(&[
        ("app/LG.cls", &grand),
        ("app/LB.cls", &parent),
        ("app/LI.cls", LIKE_LI),
        ("app/LC.cls", &class),
    ]);
    let (found, gaps) = like_super(&ws, "app/LC.cls", &class);
    assert_eq!(found.len(), 2);
    assert!(compared(&gaps).contains(&"app.LI".to_string()), "{gaps:?}");
    // The other direction agrees.
    let li = ws.path("app/LI.cls");
    let mut session = Session::start(&ws.root);
    session.open(&li, LIKE_LI);
    let (found, warnings) = implementation(&mut session, &li, LIKE_LI, "M(", 0);
    assert_eq!(found.len(), 1);
    assert!(
        warnings.iter().any(|w| w.contains("`app.LC` declares `M`")),
        "{warnings:?}"
    );

    // A temp-table of an interface that the matched interface extends.
    let top = format!("INTERFACE app.LTop:\n{tt}END INTERFACE.\n");
    let iface = LIKE_LI.replace("INTERFACE app.LI:", "INTERFACE app.LI INHERITS app.LTop:");
    let class = like_class("app.LC IMPLEMENTS app.LI", "").replace("OVERRIDE ", "");
    let ws = small(&[
        ("app/LTop.cls", &top),
        ("app/LI.cls", &iface),
        ("app/LC.cls", &class),
    ]);
    let (found, gaps) = like_super(&ws, "app/LC.cls", &class);
    assert_eq!(found.len(), 1);
    assert_eq!(compared(&gaps), ["app.LI"], "a super-interface");

    // A parent that does not resolve can hold a temp-table.
    let class = like_class("app.LC INHERITS app.Gone IMPLEMENTS app.LI", "");
    let ws = small(&[("app/LI.cls", LIKE_LI), ("app/LC.cls", &class)]);
    let (found, gaps) = like_super(&ws, "app/LC.cls", &class);
    assert_eq!(found.len(), 1);
    assert_eq!(compared(&gaps), ["app.LI"], "an unresolved parent");

    // With nothing that can name `item`, the interface match is certain.
    let class = like_class("app.LC IMPLEMENTS app.LI", "").replace("OVERRIDE ", "");
    let ws = small(&[("app/LI.cls", LIKE_LI), ("app/LC.cls", &class)]);
    let (found, gaps) = like_super(&ws, "app/LC.cls", &class);
    assert_eq!(found.len(), 1);
    assert_eq!(gaps, Vec::<String>::new(), "the control");
}

const PLACE_BASE: &str = "CLASS app.PB:\n\
    \x20   METHOD PUBLIC VOID N(INPUT a AS INTEGER):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// The file names no include, so its facts are read as written, and the
/// outline does not read the method.
const PLACE_DERIVED: &str = "&SCOPED-DEFINE T INTEGER\n\
    CLASS app.PD INHERITS app.PB:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID N(INPUT a AS {&T}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_method_oxabl_cannot_place_shows_its_class() {
    let ws = small(&[("app/PB.cls", PLACE_BASE), ("app/PD.cls", PLACE_DERIVED)]);
    let base = ws.path("app/PB.cls");
    let mut session = Session::start(&ws.root);
    session.open(&base, PLACE_BASE);
    let (found, warnings) = implementation(&mut session, &base, PLACE_BASE, "N(", 0);
    assert_eq!(
        found,
        vec![location(&ws.path("app/PD.cls"), PLACE_DERIVED, "app.PD", 0)]
    );
    assert!(
        warnings
            .iter()
            .any(|w| w.contains("oxabl cannot place `N` in `app.PD`")),
        "{warnings:?}"
    );
    assert!(
        !warnings.iter().any(|w| w.contains("each is shown")),
        "{warnings:?}"
    );
}

#[test]
fn a_record_name_that_a_preprocessor_name_writes_can_name_the_table() {
    // `app.LG` declares a temp-table or a buffer `item` in a way the text as
    // written does not show: the class sees it, the interface does not.
    let variants = [
        (
            "a temp-table name",
            "&SCOPED-DEFINE TT item\n",
            "    DEFINE PROTECTED TEMP-TABLE {&TT} NO-UNDO FIELD code AS INTEGER.\n",
        ),
        (
            "a whole definition",
            "&SCOPED-DEFINE TTDEF DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code AS INTEGER.\n",
            "    {&TTDEF}\n",
        ),
        (
            "a buffer name",
            "&SCOPED-DEFINE B item\n",
            "    DEFINE PROTECTED BUFFER {&B} FOR customer.\n",
        ),
        (
            "part of a name",
            "&SCOPED-DEFINE S m\n",
            "    DEFINE PROTECTED TEMP-TABLE ite{&S} NO-UNDO FIELD code AS INTEGER.\n",
        ),
        (
            "a global name",
            "&GLOBAL-DEFINE TT item\n",
            "    DEFINE PROTECTED TEMP-TABLE {&TT} NO-UNDO FIELD code AS INTEGER.\n",
        ),
        (
            "a definition after a period in a declaration",
            "&SCOPED-DEFINE MORE . DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code AS INTEGER\n",
            "    DEFINE PROTECTED TEMP-TABLE other NO-UNDO FIELD code AS INTEGER {&MORE}.\n",
        ),
        (
            "a definition that ends a method",
            "&SCOPED-DEFINE MORE END METHOD. DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code \
             AS INTEGER. METHOD PRIVATE VOID z():\n",
            "    METHOD PRIVATE VOID y():\n        {&MORE}\n    END METHOD.\n",
        ),
        (
            "a definition in a file whose expanded text does not parse",
            "&SCOPED-DEFINE MORE . DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code AS INTEGER\n",
            "    DEFINE PROTECTED TEMP-TABLE other NO-UNDO FIELD code AS INTEGER {&MORE}.\n\
             \x20   METHOD PRIVATE VOID y():\n        MESSAGE {&OPSYS}.\n    END METHOD.\n",
        ),
        (
            "a value in a string that ends the string",
            "&SCOPED-DEFINE X a\". END METHOD. DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD \
             code AS INTEGER. METHOD PRIVATE VOID z(): MESSAGE \"b\n",
            "    METHOD PRIVATE VOID y():\n        MESSAGE \"{&X}\".\n    END METHOD.\n",
        ),
        (
            "a definition with no period, ended by the text, in a file that does not expand",
            "&SCOPED-DEFINE DEF DEFINE PROTECTED TEMP-TABLE item NO-UNDO FIELD code AS INTEGER\n",
            "    {&DEF}.\n    METHOD PRIVATE VOID y():\n        MESSAGE {&OPSYS}.\n    END METHOD.\n",
        ),
    ];
    let class = like_class("app.LC INHERITS app.LG IMPLEMENTS app.LI", "").replace("OVERRIDE ", "");
    for (what, define, body) in variants {
        let grand = format!("{define}CLASS app.LG:\n{body}END CLASS.\n");
        let ws = small(&[
            ("app/LG.cls", &grand),
            ("app/LI.cls", LIKE_LI),
            ("app/LC.cls", &class),
        ]);
        let (found, gaps) = like_super(&ws, "app/LC.cls", &class);
        assert_eq!(found.len(), 1, "{what}");
        assert_eq!(gaps.len(), 1, "{what}: {gaps:?}");
        assert!(
            gaps[0].contains("`app.LI` declares `M`"),
            "{what}: {gaps:?}"
        );

        let li = ws.path("app/LI.cls");
        let mut session = Session::start(&ws.root);
        session.open(&li, LIKE_LI);
        let (found, warnings) = implementation(&mut session, &li, LIKE_LI, "M(", 0);
        assert_eq!(found.len(), 1, "{what}");
        assert!(
            warnings.iter().any(|w| w.contains("`app.LC` declares `M`")),
            "{what}: {warnings:?}"
        );
    }

    // The control: a preprocessor name in a field type, and a temp-table of
    // another name, leave the records known.
    let grand = "&SCOPED-DEFINE T INTEGER\nCLASS app.LG:\n\
        \x20   DEFINE PROTECTED TEMP-TABLE other NO-UNDO FIELD code AS {&T}.\n\
        END CLASS.\n";
    let ws = small(&[
        ("app/LG.cls", grand),
        ("app/LI.cls", LIKE_LI),
        ("app/LC.cls", &class),
    ]);
    let (found, gaps) = like_super(&ws, "app/LC.cls", &class);
    assert_eq!(found.len(), 1);
    assert_eq!(gaps, Vec::<String>::new(), "the control");
}

const UNPLACED_DERIVED: &str = "&SCOPED-DEFINE T INTEGER\n\
    CLASS app.PD INHERITS app.PB:\n\
    \x20   METHOD PUBLIC VOID N(INPUT a AS CHARACTER, INPUT b AS CHARACTER):\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC OVERRIDE VOID N(INPUT a AS {&T}):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn an_overload_oxabl_cannot_place_adds_its_class() {
    let ws = small(&[("app/PB.cls", PLACE_BASE), ("app/PD.cls", UNPLACED_DERIVED)]);
    let base = ws.path("app/PB.cls");
    let derived = ws.path("app/PD.cls");
    let mut session = Session::start(&ws.root);
    session.open(&base, PLACE_BASE);
    let (found, warnings) = implementation(&mut session, &base, PLACE_BASE, "N(", 0);
    assert!(
        found.contains(&location(&derived, UNPLACED_DERIVED, "app.PD", 0)),
        "{found:?}"
    );
    assert!(
        warnings
            .iter()
            .any(|w| w.contains("oxabl cannot place every `N` in `app.PD`")),
        "{warnings:?}"
    );
    assert!(
        !warnings
            .iter()
            .any(|w| w.contains("each is shown\"") || w.contains("could not be told apart")),
        "{warnings:?}"
    );
}

#[test]
fn a_preprocessor_reference_that_expands_to_nothing_leaves_the_members_whole() {
    // A Prolint suppression at class level, and a name in a method body.
    let grand = "CLASS app.LG:\n\
        \x20   {&_proparse_ prolint-nowarn(varusage)}\n\
        \x20   DEFINE PRIVATE VARIABLE v AS INTEGER NO-UNDO.\n\
        \x20   METHOD PUBLIC VOID Log():\n\
        \x20       MESSAGE \"{&FILE-NAME}\".\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let class = like_class("app.LC INHERITS app.LG IMPLEMENTS app.LI", "").replace("OVERRIDE ", "");
    let ws = small(&[
        ("app/LG.cls", grand),
        ("app/LI.cls", LIKE_LI),
        ("app/LC.cls", &class),
    ]);
    let path = ws.path("app/LC.cls");
    let mut session = Session::start(&ws.root);
    session.open(&path, &class);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&path, &class, LIKE_M, 0),
    );
    assert_eq!(
        answer.result,
        json!({"locations": [name_in(&ws.path("app/LI.cls"), LIKE_LI, "VOID M(", "M")], "gaps": []})
    );
}

// ---------------------------------------------------------------------------
// Super methods in built-in classes
// ---------------------------------------------------------------------------

/// The params of `oxabl/superMethod` from a client that shows built-in methods.
fn with_builtins(mut params: Value) -> Value {
    params["builtins"] = json!(true);
    params
}

/// The (class, member) of each entry of the `builtins` of an answer.
fn builtin_names(result: &Value) -> Vec<(String, String)> {
    result["builtins"]
        .as_array()
        .unwrap_or_else(|| panic!("no builtins in {result}"))
        .iter()
        .map(|entry| {
            (
                entry["class"].as_str().unwrap().to_string(),
                entry["member"].as_str().unwrap().to_string(),
            )
        })
        .collect()
}

const NO_PARENT_TO_STRING: &str = "CLASS app.Plain:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER ToString():\n\
    \x20       RETURN \"plain\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn an_override_of_an_object_method_answers_the_built_in_method() {
    let ws = small(&[("app/Plain.cls", NO_PARENT_TO_STRING)]);
    let plain = ws.path("app/Plain.cls");
    let mut session = Session::start(&ws.root);
    session.open(&plain, NO_PARENT_TO_STRING);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(position(&plain, NO_PARENT_TO_STRING, "ToString", 0)),
    );
    assert_eq!(answer.result["locations"], json!([]));
    assert_eq!(answer.result["gaps"], json!([]), "no gap for the match");
    assert_eq!(
        builtin_names(&answer.result),
        [("Progress.Lang.Object".to_string(), "ToString".to_string())]
    );
    let entry = &answer.result["builtins"][0];
    assert_eq!(entry["kind"], "class");
    assert_eq!(entry["signature"], "METHOD ToString() AS CHARACTER");
    // The same JSON as `oxabl/docEntry`: the page of the declaring class and the member.
    let doc = &entry["docEntry"];
    assert_eq!(doc["kind"], "member");
    assert_eq!(doc["title"], "Progress.Lang.Object:ToString");
    assert_eq!(doc["page"], "Progress.Lang.Object-class.html");
    assert_eq!(doc["member"], json!({"name": "ToString", "kind": "method"}));
}

const APP_ERROR_CHILD: &str = "USING Progress.Lang.*.\n\
    CLASS app.PayError INHERITS AppError:\n\
    \x20   METHOD PUBLIC OVERRIDE CHARACTER GetMessage(INPUT piIndex AS INTEGER):\n\
    \x20       RETURN \"pay\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn an_override_of_an_inherited_built_in_method_names_the_declaring_type() {
    let ws = small(&[("app/PayError.cls", APP_ERROR_CHILD)]);
    let path = ws.path("app/PayError.cls");
    let mut session = Session::start(&ws.root);
    session.open(&path, APP_ERROR_CHILD);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(position(&path, APP_ERROR_CHILD, "GetMessage", 0)),
    );
    let found = builtin_names(&answer.result);
    // The method is declared on `ProError`, and the interface `Error` declares it too.
    assert!(
        found.contains(&(
            "Progress.Lang.ProError".to_string(),
            "GetMessage".to_string()
        )),
        "{found:?}"
    );
    assert!(
        found.iter().all(|(_, member)| member == "GetMessage"),
        "{found:?}"
    );
    assert_eq!(answer.result["gaps"], json!([]), "no gap for the match");
    let declaring = answer.result["builtins"]
        .as_array()
        .unwrap()
        .iter()
        .find(|entry| entry["class"] == "Progress.Lang.ProError")
        .unwrap();
    assert_eq!(
        declaring["docEntry"]["title"],
        "Progress.Lang.ProError:GetMessage"
    );
}

const OTHER_PARAMETERS: &str = "USING Progress.Lang.*.\n\
    CLASS app.Loud INHERITS AppError:\n\
    \x20   METHOD PUBLIC CHARACTER ToString(INPUT pcPrefix AS CHARACTER):\n\
    \x20       RETURN pcPrefix.\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC CHARACTER GetMessage(INPUT pcText AS CHARACTER):\n\
    \x20       RETURN pcText.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_method_with_other_parameters_than_the_built_in_method_is_an_overload() {
    let ws = small(&[("app/Loud.cls", OTHER_PARAMETERS)]);
    let path = ws.path("app/Loud.cls");
    let mut session = Session::start(&ws.root);
    session.open(&path, OTHER_PARAMETERS);
    for needle in ["ToString", "GetMessage"] {
        for flagged in [true, false] {
            let params = position(&path, OTHER_PARAMETERS, needle, 0);
            let params = if flagged {
                with_builtins(params)
            } else {
                params
            };
            let answer = ask(&mut session, "oxabl/superMethod", params);
            assert_eq!(answer.result["locations"], json!([]), "{needle}");
            // `AppError` is a reflected type: no match and no gap.
            assert_eq!(answer.result["gaps"], json!([]), "{needle} {flagged}");
            if flagged {
                assert_eq!(answer.result["builtins"], json!([]), "{needle}");
            }
            assert!(answer.result.get("notAMethod").is_none(), "{needle}");
        }
    }
}

#[test]
fn a_request_that_does_not_ask_for_builtins_gets_the_match_as_a_gap() {
    let ws = small(&[("app/Plain.cls", NO_PARENT_TO_STRING)]);
    let plain = ws.path("app/Plain.cls");
    let mut session = Session::start(&ws.root);
    session.open(&plain, NO_PARENT_TO_STRING);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        position(&plain, NO_PARENT_TO_STRING, "ToString", 0),
    );
    assert_eq!(answer.result["locations"], json!([]));
    assert!(answer.result.get("builtins").is_none(), "{}", answer.result);
    let gaps = answer.result["gaps"].as_array().unwrap();
    assert_eq!(gaps.len(), 1, "{gaps:?}");
    let gap = gaps[0].as_str().unwrap();
    assert!(
        gap.contains("`Progress.Lang.Object`") && gap.contains("ToString"),
        "{gap}"
    );
}

#[test]
fn a_built_in_match_comes_with_the_location_of_a_workspace_match() {
    let ws = small(&[("app/IT.cls", CT_IFACE), ("app/CT.cls", CT_CLASS)]);
    let ct = ws.path("app/CT.cls");
    let mut session = Session::start(&ws.root);
    session.open(&ct, CT_CLASS);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(position(&ct, CT_CLASS, "ToString()", 0)),
    );
    assert_eq!(
        answer.result["locations"],
        json!([name_in(
            &ws.path("app/IT.cls"),
            CT_IFACE,
            "CHARACTER ToString(",
            "ToString"
        )])
    );
    assert_eq!(
        builtin_names(&answer.result),
        [("Progress.Lang.Object".to_string(), "ToString".to_string())]
    );
    assert_eq!(answer.result["gaps"], json!([]));
}

const NOT_COMPLETE_PARENT: &str = "CLASS app.Wrap INHERITS OpenEdge.Core.String:\n\
    \x20   METHOD PUBLIC CHARACTER Frobnicate():\n\
    \x20       RETURN \"\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_built_in_type_that_the_table_does_not_have_whole_is_a_gap() {
    let ws = small(&[("app/Wrap.cls", NOT_COMPLETE_PARENT)]);
    let path = ws.path("app/Wrap.cls");
    let mut session = Session::start(&ws.root);
    session.open(&path, NOT_COMPLETE_PARENT);
    let answer = ask(
        &mut session,
        "oxabl/superMethod",
        with_builtins(position(&path, NOT_COMPLETE_PARENT, "Frobnicate", 0)),
    );
    assert_eq!(answer.result["builtins"], json!([]));
    let gaps = answer.result["gaps"].as_array().unwrap();
    assert_eq!(gaps.len(), 1, "{gaps:?}");
    let gap = gaps[0].as_str().unwrap();
    assert!(
        gap.contains("`OpenEdge.Core.String`") && gap.contains("Frobnicate"),
        "{gap}"
    );
}

// ---------------------------------------------------------------------------
// An event is a member, as a method is
// ---------------------------------------------------------------------------

const EVENT_BASE: &str = "CLASS app.EventBase ABSTRACT:\n\
    \x20   DEFINE PUBLIC ABSTRACT EVENT Changed SIGNATURE VOID (INPUT i AS INTEGER).\n\
    END CLASS.\n";

const EVENT_IFACE: &str = "INTERFACE app.ISaved:\n\
    \x20   DEFINE PUBLIC EVENT Saved VOID ().\n\
    END INTERFACE.\n";

const EVENT_DERIVED: &str = "CLASS app.EventDerived INHERITS app.EventBase IMPLEMENTS app.ISaved:\n\
    \x20   DEFINE PUBLIC OVERRIDE EVENT Changed VOID (INPUT i AS INTEGER).\n\
    \x20   DEFINE PUBLIC EVENT Saved VOID ().\n\
    END CLASS.\n";

#[test]
fn an_override_event_goes_to_its_super_event_and_back() {
    let ws = small(&[
        ("app/EventBase.cls", EVENT_BASE),
        ("app/ISaved.cls", EVENT_IFACE),
        ("app/EventDerived.cls", EVENT_DERIVED),
    ]);
    let mut session = Session::start(&ws.root);
    let derived = ws.path("app/EventDerived.cls");
    session.open(&derived, EVENT_DERIVED);
    for (name, file, text) in [
        ("Changed", "app/EventBase.cls", EVENT_BASE),
        ("Saved", "app/ISaved.cls", EVENT_IFACE),
    ] {
        let needle = format!("{name} VOID");
        let answer = ask(
            &mut session,
            "oxabl/superMethod",
            position(&derived, EVENT_DERIVED, &needle, 0),
        );
        let target = ws.path(file);
        let declared = name_in(&target, text, &format!("EVENT {name}"), name);
        assert_eq!(
            answer.result,
            json!({"locations": [declared], "gaps": []}),
            "{name}"
        );

        session.open(&target, text);
        let (found, warnings) = implementation(&mut session, &target, text, &format!("{name} "), 0);
        let below = name_in(&derived, EVENT_DERIVED, &format!("{name} VOID"), name);
        assert_eq!(found, vec![below], "{name}");
        assert_eq!(warnings, Vec::<String>::new(), "{name}");
    }
}
