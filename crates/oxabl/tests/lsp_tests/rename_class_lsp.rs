//! `textDocument/rename` of a class or an interface through the real `oxabl lsp`
//! (`docs/design/rename.md`, "Classes and interfaces"): every use, the file, and
//! each reason that refuses.

use crate::rename_lsp::{rename_with_messages, run_time_warning};
use crate::session;

use std::collections::BTreeMap;
use std::path::PathBuf;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"rename\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

const CART: &str = "USING Progress.Lang.*.\n\
    CLASS shop.order.Cart:\n\
    \x20   DEFINE PUBLIC STATIC PROPERTY Total AS INTEGER NO-UNDO GET. SET.\n\
    \x20   CONSTRUCTOR PUBLIC Cart():\n\
    \x20   END CONSTRUCTOR.\n\
    \x20   DESTRUCTOR PUBLIC Cart():\n\
    \x20   END DESTRUCTOR.\n\
    \x20   METHOD PUBLIC Cart Copy():\n\
    \x20       DEFINE VARIABLE oNew AS Cart NO-UNDO.\n\
    \x20       oNew = NEW Cart().\n\
    \x20       Cart:Total = 1.\n\
    \x20       RETURN oNew.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const BASKET: &str = "CLASS shop.order.Basket INHERITS shop.order.Cart:\n\
    \x20   CONSTRUCTOR PUBLIC Basket():\n\
    \x20       SUPER().\n\
    \x20   END CONSTRUCTOR.\n\
    END CLASS.\n";

const USE: &str = "USING shop.order.Cart.\n\
    DEFINE VARIABLE oCart AS CLASS Cart NO-UNDO.\n\
    DEFINE VARIABLE oFull AS shop.order.Cart NO-UNDO.\n\
    DEFINE VARIABLE oAny AS Progress.Lang.Object NO-UNDO.\n\
    DEFINE VARIABLE oType AS Progress.Lang.Class NO-UNDO.\n\
    oCart = NEW Cart().\n\
    oFull = NEW shop.order.Cart().\n\
    oCart = CAST(oAny, Cart).\n\
    IF TYPE-OF(oAny, shop.order.Cart) THEN Cart:Total = 2.\n\
    oType = Progress.Lang.Class:GetClass(\"shop.order.Cart\").\n\
    oAny = DYNAMIC-NEW \"shop.order.Cart\" ().\n\
    PROCEDURE take:\n\
    \x20   DEFINE INPUT PARAMETER pCart AS Cart NO-UNDO.\n\
    END PROCEDURE.\n";

const WILD: &str = "USING shop.order.*.\n\
    DEFINE VARIABLE oCart AS Cart NO-UNDO.\n\
    oCart = NEW Cart().\n\
    MESSAGE \"Cart is ready\".\n";

const SHOP: [(&str, &str); 4] = [
    ("shop/order/Cart.cls", CART),
    ("shop/order/Basket.cls", BASKET),
    ("use.p", USE),
    ("wild.p", WILD),
];

pub(crate) struct Workspace {
    _dir: tempfile::TempDir,
    pub(crate) root: PathBuf,
}

impl Workspace {
    pub(crate) fn new(config: &str, files: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        std::fs::write(root.join("oxabl.toml"), config).unwrap();
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace { _dir: dir, root }
    }

    /// A session of a client that can rename files.
    pub(crate) fn session(&self) -> Session {
        Session::start_with(
            &self.root,
            json!({"workspace": {"workspaceEdit": {
                "documentChanges": true,
                "resourceOperations": ["create", "rename", "delete"]
            }}}),
        )
    }

    pub(crate) fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

/// The `(line, character)` one character into occurrence 0 of `needle`. The
/// fixtures are ASCII.
#[track_caller]
pub(crate) fn position(text: &str, needle: &str) -> Value {
    let at = text.find(needle).unwrap_or_else(|| panic!("no `{needle}`")) + 1;
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    json!({"line": text[..at].matches('\n').count(), "character": at - line_start})
}

pub(crate) fn byte_at(text: &str, position: &Value) -> usize {
    let mut start = 0;
    for _ in 0..position["line"].as_u64().unwrap() {
        start += text[start..].find('\n').expect("a line") + 1;
    }
    start + usize::try_from(position["character"].as_u64().unwrap()).unwrap()
}

/// What a rename answer does: the new text of each file it edits, by the name
/// the file had, and the files it moves.
#[derive(Debug, Default)]
pub(crate) struct Applied {
    pub(crate) texts: BTreeMap<PathBuf, String>,
    pub(crate) moves: Vec<(PathBuf, PathBuf)>,
}

#[track_caller]
pub(crate) fn apply(answer: &Value) -> Applied {
    assert!(
        answer.get("error").is_none(),
        "the rename was refused: {}",
        answer["error"]["message"]
    );
    let mut applied = Applied::default();
    let changes = answer["result"]["documentChanges"]
        .as_array()
        .unwrap_or_else(|| panic!("no documentChanges: {answer}"));
    for change in changes {
        if change["kind"] == "rename" {
            assert_ne!(change["options"]["overwrite"], true, "{change}");
            applied.moves.push((
                session::uri_path(change["oldUri"].as_str().unwrap()),
                session::uri_path(change["newUri"].as_str().unwrap()),
            ));
            continue;
        }
        assert!(applied.moves.is_empty(), "an edit after a move: {answer}");
        let path = session::uri_path(change["textDocument"]["uri"].as_str().unwrap());
        let text = std::fs::read_to_string(&path).unwrap();
        let mut edits = change["edits"].as_array().unwrap().clone();
        edits.sort_by_key(|edit| std::cmp::Reverse(byte_at(&text, &edit["range"]["start"])));
        let mut out = text.clone();
        for edit in &edits {
            let start = byte_at(&text, &edit["range"]["start"]);
            let end = byte_at(&text, &edit["range"]["end"]);
            out.replace_range(start..end, edit["newText"].as_str().unwrap());
        }
        applied.texts.insert(path, out);
    }
    applied
}

/// The answer to a rename of the name at `needle` of the file `name`.
pub(crate) fn ask(
    ws: &Workspace,
    session: &mut Session,
    name: &str,
    needle: &str,
    new_name: &str,
) -> Value {
    let file = ws.path(name);
    let text = std::fs::read_to_string(&file).unwrap();
    session.open(&file, &text);
    session.request(
        "textDocument/rename",
        json!({
            "textDocument": {"uri": file_uri(&file)},
            "position": position(&text, needle),
            "newName": new_name,
        }),
    )
}

/// Every file of `SHOP` after `Cart` is renamed to `Trolley`: the strings of
/// `USE` that are the full name change, the message of `WILD` does not.
#[track_caller]
fn assert_shop_renamed(ws: &Workspace, applied: &Applied) {
    let expected = [
        ("shop/order/Cart.cls", CART.replace("Cart", "Trolley")),
        ("shop/order/Basket.cls", BASKET.replace("Cart", "Trolley")),
        (
            "use.p",
            USE.replace("Cart.\n", "Trolley.\n")
                .replace("CLASS Cart", "CLASS Trolley")
                .replace("shop.order.Cart", "shop.order.Trolley")
                .replace("NEW Cart()", "NEW Trolley()")
                .replace("oAny, Cart)", "oAny, Trolley)")
                .replace("Cart:Total", "Trolley:Total")
                .replace("AS Cart NO", "AS Trolley NO"),
        ),
        (
            "wild.p",
            WILD.replace("AS Cart", "AS Trolley")
                .replace("NEW Cart", "NEW Trolley"),
        ),
    ];
    for (name, text) in expected {
        assert_eq!(
            applied.texts.get(&ws.path(name)),
            Some(&text),
            "{name}: {applied:?}"
        );
    }
    assert_eq!(applied.texts.len(), 4, "{applied:?}");
    assert_eq!(
        applied.moves,
        vec![(
            ws.path("shop/order/Cart.cls"),
            ws.path("shop/order/Trolley.cls")
        )]
    );
}

#[test]
fn a_class_is_renamed_with_its_file_and_each_use() {
    let ws = Workspace::new(CONFIG, &SHOP);
    let mut session = ws.session();
    for (name, needle) in [
        ("shop/order/Cart.cls", "Cart:"),
        ("use.p", "Cart()"),
        ("shop/order/Basket.cls", "Cart:"),
        // The name of a constructor is the name of the class.
        ("shop/order/Cart.cls", "Cart()"),
    ] {
        let applied = apply(&ask(&ws, &mut session, name, needle, "Trolley"));
        assert_shop_renamed(&ws, &applied);
    }
}

#[test]
fn prepare_rename_of_a_qualified_name_gives_the_range_of_its_last_part() {
    let ws = Workspace::new(CONFIG, &SHOP);
    let mut session = ws.session();
    let file = ws.path("use.p");
    session.open(&file, USE);
    // The character of the needle is inside `Cart`, after the package.
    let mut at = position(USE, "shop.order.Cart NO-UNDO");
    at["character"] = json!(at["character"].as_u64().unwrap() + 10);
    let answer = session.request(
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": file_uri(&file)}, "position": at}),
    );
    assert_eq!(answer["result"]["placeholder"], "Cart", "{answer}");
    let range = &answer["result"]["range"];
    assert_eq!(
        &USE[byte_at(USE, &range["start"])..byte_at(USE, &range["end"])],
        "Cart"
    );
}

#[test]
fn an_interface_is_renamed_with_its_implementations() {
    let iface = "INTERFACE shop.IPriced:\n\
        \x20   METHOD PUBLIC DECIMAL Price().\n\
        END INTERFACE.\n";
    let item = "USING shop.IPriced.\n\
        CLASS shop.Item IMPLEMENTS IPriced:\n\
        \x20   METHOD PUBLIC DECIMAL Price():\n\
        \x20       RETURN 1.\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let user = "DEFINE VARIABLE o AS shop.IPriced NO-UNDO.\n\
        o = NEW shop.Item().\n\
        MESSAGE CAST(o, shop.IPriced):Price().\n";
    let files = [
        ("shop/IPriced.cls", iface),
        ("shop/Item.cls", item),
        ("use.p", user),
    ];
    let ws = Workspace::new(CONFIG, &files);
    let mut session = ws.session();
    let applied = apply(&ask(
        &ws,
        &mut session,
        "shop/IPriced.cls",
        "IPriced",
        "IValued",
    ));
    for (name, text) in files {
        assert_eq!(
            applied.texts.get(&ws.path(name)),
            Some(&text.replace("IPriced", "IValued")),
            "{name}: {applied:?}"
        );
    }
    assert_eq!(
        applied.moves,
        vec![(ws.path("shop/IPriced.cls"), ws.path("shop/IValued.cls"))]
    );
}

#[test]
fn a_client_that_cannot_rename_a_file_is_refused() {
    let ws = Workspace::new(CONFIG, &SHOP);
    let mut session = Session::start_with(
        &ws.root,
        json!({"workspace": {"workspaceEdit": {"documentChanges": true}}}),
    );
    let answer = ask(&ws, &mut session, "use.p", "Cart()", "Trolley");
    let message = answer["error"]["message"]
        .as_str()
        .unwrap_or_else(|| panic!("not refused: {answer}"));
    assert!(message.contains("cannot rename a file"), "{message}");
}

/// The rename of `Cart` to `Trolley` in `files`, refused for one reason that
/// holds each of `reason`.
#[track_caller]
fn refused_with(config: &str, files: &[(&str, &str)], reason: &[&str]) {
    let ws = Workspace::new(config, files);
    let mut session = ws.session();
    let answer = ask(&ws, &mut session, "shop/order/Cart.cls", "Cart", "Trolley");
    let message = answer["error"]["message"]
        .as_str()
        .unwrap_or_else(|| panic!("not refused: {}", answer["result"]))
        .replace('\\', "/");
    for part in reason {
        assert!(message.contains(part), "{part}: {message}");
    }
    assert!(!message.contains("; "), "more than one reason: {message}");
}

const PLAIN: &str = "CLASS shop.order.Cart:\n\
    \x20   METHOD PUBLIC VOID Add():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// `PLAIN` and one more file.
#[track_caller]
fn refused_by(name: &str, text: &str, reason: &[&str]) {
    refused_with(
        CONFIG,
        &[("shop/order/Cart.cls", PLAIN), (name, text)],
        reason,
    );
}

/// The rename of `Cart` to `Trolley` in `PLAIN` and one more file goes through.
#[track_caller]
fn renamed_beside(name: &str, text: &str) {
    let ws = Workspace::new(CONFIG, &[("shop/order/Cart.cls", PLAIN), (name, text)]);
    let mut session = ws.session();
    let applied = apply(&ask(
        &ws,
        &mut session,
        "shop/order/Cart.cls",
        "Cart:",
        "Trolley",
    ));
    assert_eq!(applied.moves.len(), 1, "{applied:?}");
}

#[test]
fn a_string_that_is_the_name_in_another_place_is_warned_of() {
    for text in [
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = \"shop.order.Cart\".\n",
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = 'cart'.\n",
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = \"Item,Cart\".\n",
        "MESSAGE \"cannot make a shop.order.Cart here\".\n",
        "MESSAGE SEARCH(\"shop/order/Cart.r\").\n",
        "MESSAGE SEARCH(\"shop\\order\\Cart\").\n",
        "&SCOPED-DEFINE pkg shop.order\nMESSAGE \"{&pkg}.Cart\".\n",
        "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\n\
         o = DYNAMIC-INVOKE(\"shop.order.Cart\", \"Add\").\n",
    ] {
        let warning = warning_beside(PLAIN, "other.p", text);
        let warning = warning.unwrap_or_else(|| panic!("no warning: {text}"));
        let place = format!(
            "other.p:{}: a string can mean `shop.order.Cart`",
            text.lines().count()
        );
        assert!(warning.contains("1 string(s)"), "{text}: {warning}");
        assert!(warning.contains(&place), "{text}: {warning}");
    }
    refused_by(
        "other.p",
        "&SCOPED-DEFINE made \"Cart\"\nMESSAGE {&made}.\n",
        &["other.p:1", "preprocessor definition"],
    );
    renamed_beside(
        "other.p",
        "MESSAGE \"Cart is empty\" \"shop.order.Carts\".\n",
    );
}

/// The rename of `Cart` to `Trolley` in `class` and one more file goes through.
/// The warning of what can name the class at run time, if it shows one.
#[track_caller]
fn warning_beside(class: &str, name: &str, text: &str) -> Option<String> {
    let ws = Workspace::new(CONFIG, &[("shop/order/Cart.cls", class), (name, text)]);
    let mut session = ws.session();
    let file = ws.path("shop/order/Cart.cls");
    session.open(&file, class);
    let (answer, _, shown) =
        rename_with_messages(&mut session, &file, class, "Cart:", 0, "Trolley");
    let applied = apply(&answer);
    assert_eq!(applied.moves.len(), 1, "{applied:?}");
    run_time_warning(&shown).cloned()
}

#[test]
fn a_name_that_is_computed_at_run_time_is_warned_of() {
    let vars = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\n";
    for statement in [
        "o = DYNAMIC-NEW c ().\n",
        "o = DYNAMIC-NEW \"shop.\" + c ().\n",
        "o = Progress.Lang.Class:GetClass(c).\n",
    ] {
        let warning = warning_beside(PLAIN, "other.p", &format!("{vars}{statement}"))
            .unwrap_or_else(|| panic!("no warning: {statement}"));
        assert!(
            warning.contains("1 call(s)") && warning.contains("other.p:3"),
            "{statement}: {warning}"
        );
    }
    let text = format!("{vars}MESSAGE o:GetClass():TypeName.\n");
    assert_eq!(warning_beside(PLAIN, "other.p", &text), None);
}

#[test]
fn a_computed_dynamic_invoke_warns_the_rename_of_a_class_with_a_static_member() {
    let user = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        DYNAMIC-INVOKE(c, \"Run\").\n";
    let fixed = "CLASS shop.order.Cart:\n\
        \x20   METHOD PUBLIC STATIC VOID Add():\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let warning = warning_beside(fixed, "other.p", user).expect("a warning");
    assert!(warning.contains("other.p:2"), "{warning}");
    // With no static member, the call names no class.
    assert_eq!(warning_beside(PLAIN, "other.p", user), None);
}

#[test]
fn a_word_that_oxabl_does_not_know_is_refused() {
    refused_by(
        "other.p",
        "USING shop.order.Cart.\nRUN Cart.\nDEFINE VARIABLE o AS Cart NO-UNDO.\n",
        &["writes `Cart`", "other.p:2"],
    );
}

#[test]
fn the_full_name_in_a_file_that_the_search_does_not_read_is_refused() {
    refused_by(
        "other.p",
        "&IF FALSE &THEN\n&ENDIF\n/* shop.order.Cart */\nRUN shop.order.Cart.\n",
        &["shop.order.Cart", "other.p:4"],
    );
}

#[test]
fn the_unqualified_name_that_the_class_writes_for_itself_is_edited() {
    // With no USING the class file does not resolve its own unqualified name.
    let class = "CLASS shop.order.Cart:\n\
        \x20   METHOD PUBLIC STATIC Cart Make():\n\
        \x20       RETURN NEW Cart().\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let user = "DEFINE VARIABLE o AS shop.order.Cart NO-UNDO.\n";
    let ws = Workspace::new(CONFIG, &[("shop/order/Cart.cls", class), ("use.p", user)]);
    let mut session = ws.session();
    let applied = apply(&ask(&ws, &mut session, "use.p", "Cart NO", "Trolley"));
    assert_eq!(
        applied.texts.get(&ws.path("shop/order/Cart.cls")),
        Some(&class.replace("Cart", "Trolley")),
        "{applied:?}"
    );
}

#[test]
fn a_using_in_a_file_with_no_other_use_is_edited() {
    let only = "USING shop.order.Cart FROM PROPATH.\nMESSAGE \"ready\".\n";
    let ws = Workspace::new(CONFIG, &[("shop/order/Cart.cls", PLAIN), ("other.p", only)]);
    let mut session = ws.session();
    let applied = apply(&ask(
        &ws,
        &mut session,
        "shop/order/Cart.cls",
        "Cart",
        "Trolley",
    ));
    assert_eq!(
        applied.texts.get(&ws.path("other.p")),
        Some(&only.replace("Cart", "Trolley")),
        "{applied:?}"
    );
}

#[test]
fn a_using_that_a_preprocessor_name_writes_in_part_is_refused() {
    refused_by(
        "other.p",
        "&SCOPED-DEFINE pkg shop.order\nUSING {&pkg}.Cart.\nMESSAGE \"ready\".\n",
        &["USING", "other.p:2"],
    );
}

#[test]
fn a_new_file_that_exists_is_refused() {
    refused_by(
        "shop/order/Trolley.cls",
        "CLASS shop.order.Trolley:\nEND CLASS.\n",
        &["Trolley.cls", "exists"],
    );
}

#[test]
fn a_second_class_of_the_old_or_the_new_name_on_the_propath_is_refused() {
    let config = "[workspace]\nname = \"rename\"\n\
        [workspace.sources]\ninclude_paths = [\".\", \"lib\"]\n";
    for (name, reason) in [
        ("lib/shop/order/Cart.cls", "lib/shop/order/Cart.cls"),
        ("lib/shop/order/Cart.r", "lib/shop/order/Cart.r"),
        ("lib/shop/order/Trolley.cls", "lib/shop/order/Trolley.cls"),
    ] {
        refused_with(
            config,
            &[("shop/order/Cart.cls", PLAIN), (name, "")],
            &[reason, "include"],
        );
    }
}

#[test]
fn a_new_name_that_a_using_can_give_to_another_type_is_refused() {
    let user = "USING other.*.\nUSING shop.order.*.\n\
        DEFINE VARIABLE o AS Cart NO-UNDO.\n";
    refused_with(
        CONFIG,
        &[
            ("shop/order/Cart.cls", PLAIN),
            ("other/Trolley.cls", "CLASS other.Trolley:\nEND CLASS.\n"),
            ("use.p", user),
        ],
        &["`Trolley`", "another type"],
    );
}

#[test]
fn a_serializable_class_is_refused() {
    let class = "CLASS shop.order.Cart SERIALIZABLE:\nEND CLASS.\n";
    refused_with(CONFIG, &[("shop/order/Cart.cls", class)], &["SERIALIZABLE"]);
}

#[test]
fn a_class_that_the_configuration_names_is_refused() {
    let config = "[workspace]\nname = \"rename\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.unused]\nentry_files = [\"shop/order/Cart.cls\"]\n";
    refused_with(config, &[("shop/order/Cart.cls", PLAIN)], &["oxabl.toml"]);
}

#[test]
fn a_file_with_another_name_than_its_class_is_refused() {
    let class = "CLASS shop.order.Basket:\nEND CLASS.\n";
    let ws = Workspace::new(CONFIG, &[("shop/order/Cart.cls", class)]);
    let mut session = ws.session();
    let answer = ask(
        &ws,
        &mut session,
        "shop/order/Cart.cls",
        "Basket",
        "Trolley",
    );
    let message = answer["error"]["message"]
        .as_str()
        .unwrap_or_else(|| panic!("not refused: {}", answer["result"]));
    assert!(message.contains("different names"), "{message}");
}

#[test]
fn an_enum_is_not_renamed() {
    let ws = Workspace::new(
        CONFIG,
        &[
            (
                "shop/order/Cart.cls",
                "ENUM shop.order.Cart:\n    DEFINE ENUM Full.\nEND ENUM.\n",
            ),
            (
                "use.p",
                "DEFINE VARIABLE e AS shop.order.Cart NO-UNDO.\ne = shop.order.Cart:Full.\n",
            ),
        ],
    );
    let mut session = ws.session();
    let answer = ask(&ws, &mut session, "use.p", "Cart NO", "Trolley");
    let message = answer["error"]["message"]
        .as_str()
        .unwrap_or_else(|| panic!("not refused: {}", answer["result"]));
    assert!(message.contains("is an enum"), "{message}");
}

#[test]
fn a_class_rename_edits_the_text_of_an_open_buffer_and_not_the_saved_one() {
    let cart = "CLASS Cart:\nEND CLASS.\n";
    let saved = "DEFINE VARIABLE a AS CLASS Cart NO-UNDO.\n";
    let unsaved = "/* not saved */\nDEFINE VARIABLE b AS CLASS Cart NO-UNDO.\nb = NEW Cart().\n";
    let ws = Workspace::new(CONFIG, &[("Cart.cls", cart), ("use.p", saved)]);
    let mut session = ws.session();
    session.open(&ws.path("use.p"), unsaved);
    let answer = ask(&ws, &mut session, "Cart.cls", "Cart:", "Trolley");
    let changes = answer["result"]["documentChanges"]
        .as_array()
        .unwrap_or_else(|| panic!("{answer}"));
    let uri = file_uri(&ws.path("use.p"));
    let change = changes
        .iter()
        .find(|change| change["textDocument"]["uri"] == json!(uri))
        .unwrap_or_else(|| panic!("no edit of use.p: {answer}"));
    let mut edits = change["edits"].as_array().unwrap().clone();
    edits.sort_by_key(|edit| std::cmp::Reverse(byte_at(unsaved, &edit["range"]["start"])));
    let mut after = unsaved.to_string();
    for edit in &edits {
        let start = byte_at(unsaved, &edit["range"]["start"]);
        let end = byte_at(unsaved, &edit["range"]["end"]);
        after.replace_range(start..end, edit["newText"].as_str().unwrap());
    }
    assert_eq!(after, unsaved.replace("Cart", "Trolley"), "{answer}");
}

// The search reads the files of the workspace. A buffer that was never saved is
// none of them, so it gets no edit.
#[test]
fn a_rename_refuses_for_a_buffer_that_is_not_on_disk_and_writes_the_name() {
    let cart = "CLASS p.Cart:\n    METHOD PUBLIC VOID Fill():\n    END METHOD.\nEND CLASS.\n";
    let ws = Workspace::new(CONFIG, &[("p/Cart.cls", cart)]);
    let mut session = ws.session();
    let fresh = "USING p.*.\nDEFINE VARIABLE c AS Cart NO-UNDO.\nc:Fill().\n";
    session.open(&ws.path("fresh.p"), fresh);
    for (needle, new_name) in [("Fill(", "Pour"), ("Cart:", "Trolley")] {
        let answer = ask(&ws, &mut session, "p/Cart.cls", needle, new_name);
        let message = answer["error"]["message"]
            .as_str()
            .unwrap_or_else(|| panic!("{new_name} was not refused: {answer}"));
        assert!(
            message.contains("fresh.p is open in the editor and is not on disk"),
            "{message}"
        );
    }
    // A buffer that does not write the name is no reason.
    let ws = Workspace::new(CONFIG, &[("p/Cart.cls", cart)]);
    let mut session = ws.session();
    session.open(&ws.path("other.p"), "MESSAGE \"Filled\".\n");
    apply(&ask(&ws, &mut session, "p/Cart.cls", "Fill(", "Pour"));
}

#[cfg(unix)]
#[test]
fn a_buffer_opened_through_a_link_is_edited_under_the_uri_the_editor_gave() {
    let cart = "CLASS Cart:\n    METHOD PUBLIC VOID Fill():\n    END METHOD.\nEND CLASS.\n";
    let text = "DEFINE VARIABLE c AS Cart NO-UNDO.\nc:Fill().\n";
    let unsaved = "\nDEFINE VARIABLE c AS Cart NO-UNDO.\nc:Fill().\n";
    let ws = Workspace::new(CONFIG, &[("Cart.cls", cart), ("sub/use.p", text)]);
    std::os::unix::fs::symlink("sub", ws.path("alias")).unwrap();
    let mut session = ws.session();
    session.open(&ws.path("alias/use.p"), unsaved);
    for (needle, new_name) in [("Fill(", "Pour"), ("Cart:", "Trolley")] {
        let answer = ask(&ws, &mut session, "Cart.cls", needle, new_name);
        let edited: Vec<&Value> = answer["result"]["documentChanges"]
            .as_array()
            .unwrap_or_else(|| panic!("{answer}"))
            .iter()
            .filter(|change| {
                let uri = change["textDocument"]["uri"].as_str();
                uri.is_some_and(|uri| uri.ends_with("use.p"))
            })
            .map(|change| &change["textDocument"])
            .collect();
        let uri = file_uri(&ws.path("alias/use.p"));
        assert_eq!(edited, [&json!({"uri": uri, "version": 1})], "{answer}");
    }
    // Two buffers of one file: an editor can show them as one and edit it twice.
    session.open(&ws.path("sub/use.p"), text);
    let answer = ask(&ws, &mut session, "Cart.cls", "Fill(", "Pour");
    let message = answer["error"]["message"].as_str().unwrap_or_default();
    assert!(message.contains("open under two paths"), "{answer}");
}
