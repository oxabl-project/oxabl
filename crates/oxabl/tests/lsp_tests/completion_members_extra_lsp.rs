//! `textDocument/completion` of the members after `receiver:`: the cases that
//! `completion_members_lsp.rs` does not state. A receiver of the class of the
//! open file, the inherited names of a class body, the detail of a method, the
//! enum members, the receivers that give `null`, a chain that stops, and the
//! class facts a base keeps until a file changes.
//!
//! All fixtures are synthetic ABL.

use crate::session;

use crate::completion;

use completion::{Case, Files, METHOD, PROPERTY, Ws, label};
use serde_json::json;
use session::file_uri;
use std::thread::sleep;
use std::time::{Duration, Instant};

const ENUM_MEMBER: u64 = 20;
const INTERFACE: &str = "INTERFACE app.IPart:
    METHOD PUBLIC VOID Attach().
END INTERFACE.
";

const WIDGET: &str = "CLASS app.Widget:
    DEFINE PUBLIC PROPERTY Tag AS CHARACTER NO-UNDO GET. SET.
    DEFINE PRIVATE VARIABLE cSecret AS CHARACTER NO-UNDO.
    DEFINE PRIVATE STATIC VARIABLE iSecretCount AS INTEGER NO-UNDO.
    DEFINE PUBLIC STATIC VARIABLE iBuilt AS INTEGER NO-UNDO.
    DEFINE PUBLIC PROPERTY Slot AS app.IPart NO-UNDO GET. SET.
    METHOD PUBLIC INTEGER Add(INPUT a AS INTEGER, OUTPUT b AS CHARACTER):
        RETURN 0.
    END METHOD.
    METHOD PUBLIC app.Widget Pick(INPUT i AS INTEGER):
        RETURN THIS-OBJECT.
    END METHOD.
    METHOD PUBLIC app.IPart Pick(INPUT c AS CHARACTER):
        RETURN ?.
    END METHOD.
    METHOD PUBLIC VOID Describe():
    END METHOD.
    METHOD PROTECTED VOID Refill():
    END METHOD.
    METHOD PRIVATE VOID Wipe():
    END METHOD.
    METHOD PUBLIC STATIC app.Widget Build():
        RETURN ?.
    END METHOD.
END CLASS.
";

const COLOR: &str = "ENUM app.Color:
    DEFINE ENUM Red Green.
END ENUM.
";

fn files() -> Files {
    Files::config_a(Case::Upper)
        .file("lib/app/Widget.cls", WIDGET)
        .file("lib/app/IPart.cls", INTERFACE)
        .file("lib/app/Color.cls", COLOR)
}

/// A class `app.Gadget` that inherits `app.Widget`, with the cursor in a
/// method (or a static method) that holds `body`.
fn gadget(header: &str, body: &str) -> String {
    format!(
        "CLASS app.Gadget INHERITS app.Widget:
    DEFINE PRIVATE VARIABLE cOwn AS CHARACTER NO-UNDO.
    {header} VOID Run():
        {body}
    END METHOD.
END CLASS.
"
    )
}

/// A class `app.Gadget` that inherits `app.Widget`, with the cursor in a
/// constructor that holds `body`.
fn constructor(modifier: &str, body: &str) -> String {
    format!(
        "CLASS app.Gadget INHERITS app.Widget:
    CONSTRUCTOR {modifier} Gadget():
        {body}
    END CONSTRUCTOR.
END CLASS.
"
    )
}

/// X1.
#[test]
fn a_value_of_the_class_of_the_file_reaches_its_private_members() {
    let mut ws = files().start();
    let source = "CLASS app.Self:
    DEFINE PRIVATE VARIABLE cHidden AS CHARACTER NO-UNDO.
    DEFINE PUBLIC PROPERTY Open AS CHARACTER NO-UNDO GET. SET.
    DEFINE PRIVATE STATIC VARIABLE iHidden AS INTEGER NO-UNDO.
    METHOD PUBLIC VOID Run():
        DEFINE VARIABLE oOther AS app.Self NO-UNDO.
        oOther:|
    END METHOD.
END CLASS.
";
    let answer = ws.complete("lib/app/Self.cls", source);
    let list = answer.list();
    list.contains(PROPERTY, &["cHidden", "Open"]);
    list.lacks(&["iHidden"]);
    // The type name of the class of the file reaches its static members.
    let source = source.replace("oOther:|", "app.Self:|");
    let answer = ws.complete("lib/app/Self.cls", &source);
    let list = answer.list();
    list.contains(PROPERTY, &["iHidden"]);
    list.lacks(&["cHidden", "Open"]);
}

/// X2.
#[test]
fn another_class_gives_only_its_public_members_also_inside_a_subclass() {
    let mut ws = files().start();
    let source = gadget(
        "METHOD PUBLIC",
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\n        oW:|",
    );
    let answer = ws.complete("lib/app/Gadget.cls", &source);
    let list = answer.list();
    list.contains(METHOD, &["Describe", "Add"]);
    list.lacks(&["Refill", "Wipe", "cSecret", "cOwn"]);
}

/// X3.
#[test]
fn a_class_body_offers_the_names_its_parent_passes_on() {
    let mut ws = files().start();
    let source = gadget("METHOD PUBLIC", "|");
    let answer = ws.complete("lib/app/Gadget.cls", &source);
    let list = answer.list();
    list.contains(METHOD, &["Describe", "Refill", "Add", "Pick"]);
    list.contains(PROPERTY, &["Tag", "cOwn"]);
    // A private member of the parent is not passed on, and a static one is
    // reached by the type name and by its own name.
    list.lacks(&["Wipe", "cSecret", "iSecretCount"]);
    list.contains(METHOD, &["Build"]);
    // The members of `Progress.Lang.Object` come from the built-in catalog: the list is whole.
    list.contains(METHOD, &["Clone", "Equals", "GetClass", "ToString"]);
    assert!(!list.incomplete, "{}", list.summary());
}

/// X4.
#[test]
fn a_static_routine_offers_only_the_static_names_of_the_parent() {
    let mut ws = files().start();
    let source = gadget("METHOD PUBLIC STATIC", "|");
    let answer = ws.complete("lib/app/Gadget.cls", &source);
    let list = answer.list();
    list.contains(METHOD, &["Build"]);
    list.contains(PROPERTY, &["iBuilt"]);
    list.lacks(&["Describe", "Add", "Tag", "Refill"]);
}

/// X5.
#[test]
fn a_method_detail_gives_the_return_type_and_the_modes_and_types_of_the_parameters() {
    let mut ws = files().start();
    let answer = ws.complete("main.p", "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\noW:|");
    let list = answer.list();
    let detail = |kind, name: &str| {
        list.item(kind, name)["detail"]
            .as_str()
            .unwrap_or_else(|| panic!("`{name}` has no detail"))
            .to_string()
    };
    assert_eq!(
        detail(METHOD, "Add"),
        "METHOD INTEGER (INPUT INTEGER, OUTPUT CHARACTER)"
    );
    assert_eq!(
        detail(METHOD, "Pick"),
        "METHOD app.Widget (INPUT INTEGER) (+1 overload)"
    );
    assert_eq!(detail(PROPERTY, "Tag"), "CHARACTER");
    assert_eq!(detail(PROPERTY, "Slot"), "app.IPart");
    let answer = ws.complete("main.p", "app.Widget:|");
    assert_eq!(
        detail_of(answer.list(), METHOD, "Build"),
        "METHOD STATIC app.Widget ()"
    );
}

fn detail_of(list: &completion::List, kind: u64, name: &str) -> String {
    list.item(kind, name)["detail"]
        .as_str()
        .expect("a detail")
        .to_string()
}

/// X6.
#[test]
fn enum_members_are_enum_members_of_the_enum() {
    let mut ws = files().start();
    let answer = ws.complete("main.p", "app.Color:|");
    let list = answer.list();
    list.contains(ENUM_MEMBER, &["Red", "Green"]);
    assert_eq!(detail_of(list, ENUM_MEMBER, "Red"), "app.Color");
}

/// X7.
#[test]
fn a_receiver_oxabl_cannot_type_gives_null() {
    let cases = [
        // A member that is not a class, and a method with no single class.
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\noW:Tag:|",
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\noW:Pick(1):|",
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\noW:Add(1, \"\"):|",
        // A name declared after the cursor, and a class that does not exist.
        // A built-in class has its members (`completion_handles_lsp.rs`).
        "oW:|\nDEFINE VARIABLE oW AS app.Widget NO-UNDO.",
        "DEFINE VARIABLE oN AS app.NoSuchClass NO-UNDO.\noN:|",
        // `THIS-OBJECT` and `SUPER` outside a class body.
        "THIS-OBJECT:|",
        "SUPER:|",
        // A `CAST` to a type that is no class, and a parenthesized value.
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\nCAST(oW, CHARACTER):|",
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\n(oW):|",
    ];
    for source in cases {
        for trigger in [Some(":"), None] {
            let mut ws = files().start();
            let cursor = ws.open_marked("main.p", source);
            let answer = ws.complete_at("main.p", cursor, trigger);
            assert!(
                matches!(answer, completion::Answer::Null),
                "{source:?}: {}",
                answer.summary()
            );
        }
    }
}

/// X8.
#[test]
fn an_interface_value_gives_the_methods_of_the_interface() {
    let mut ws = files().start();
    let answer = ws.complete("main.p", "DEFINE VARIABLE oP AS app.IPart NO-UNDO.\noP:|");
    let list = answer.list();
    list.contains(METHOD, &["Attach"]);
    list.lacks(&["Describe", "Tag"]);
}

/// X9.
#[test]
fn a_chain_through_a_property_of_an_interface_type_reaches_the_interface() {
    let mut ws = files().start();
    let answer = ws.complete(
        "main.p",
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\noW:Slot:|",
    );
    answer.list().contains(METHOD, &["Attach"]);
}

/// X10.
#[test]
fn the_members_come_in_one_list_with_the_matching_ones_first() {
    let mut ws = files().start();
    let answer = ws.complete(
        "main.p",
        "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\noW:De|",
    );
    let list = answer.list();
    list.contains(METHOD, &["Describe", "Add"]);
    list.assert_before("Describe", "Add");
    let names: Vec<&str> = list.items.iter().map(label).collect();
    assert_eq!(names.iter().filter(|name| **name == "Describe").count(), 1);
}

/// A log line of the daemon's prewarm job for `main.p`, made when the source
/// holds this marker.
const PREWARM_COUNT: &str = "/* OXABL-TEST-COUNT:completion.prewarm */\n";
const PREWARM_ENDED: [&str; 2] = [
    "oxabl-test: completion base prewarm made",
    "oxabl-test: completion base prewarm not needed",
];

/// Open `main.p` and wait until the job that makes its first base in the
/// background has ended. A job that ends after a request may keep a newer base
/// of its own, with nothing read yet, and then the request after it reads the
/// class files again.
fn open_and_wait_for_the_job(ws: &mut Ws, marked: &str) -> completion::Cursor {
    let cursor = ws.open_marked("main.p", &format!("{PREWARM_COUNT}{marked}"));
    let deadline = Instant::now() + Duration::from_secs(60);
    while !ws
        .session
        .stderr()
        .lines()
        .any(|line| PREWARM_ENDED.iter().any(|ended| line.contains(ended)))
    {
        assert!(
            Instant::now() < deadline,
            "the prewarm job did not end: {}",
            ws.session.stderr()
        );
        sleep(Duration::from_millis(20));
    }
    cursor
}

/// X11.
#[test]
fn a_class_file_that_changed_shows_after_its_watched_change_and_not_before() {
    let mut ws = files().start();
    let cursor =
        open_and_wait_for_the_job(&mut ws, "DEFINE VARIABLE oW AS app.Widget NO-UNDO.\noW:|");
    // No job is left to make a base, so the base of this request is the one
    // the next requests read.
    ws.complete_at("main.p", cursor, None)
        .list()
        .lacks(&["Polish"]);
    let changed = WIDGET.replace(
        "    METHOD PUBLIC VOID Describe():",
        "    METHOD PUBLIC VOID Polish():\n    END METHOD.\n    METHOD PUBLIC VOID Describe():",
    );
    std::fs::write(ws.path("lib/app/Widget.cls"), changed).unwrap();
    // The base keeps what it read of the class until a file event says it
    // changed: a request reads no class file again.
    ws.complete_at("main.p", cursor, None)
        .list()
        .lacks(&["Polish"]);
    ws.session.send(json!({
        "jsonrpc": "2.0",
        "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&ws.path("lib/app/Widget.cls")), "type": 2}]}
    }));
    ws.complete_at("main.p", cursor, None)
        .list()
        .contains(METHOD, &["Polish"]);
}

/// X12.
#[test]
fn this_object_and_super_in_a_static_routine_give_null() {
    for receiver in ["THIS-OBJECT:|", "SUPER:|", "THIS-OBJECT:Tag:|"] {
        for trigger in [Some(":"), None] {
            let mut ws = files().start();
            let source = gadget("METHOD PUBLIC STATIC", receiver);
            let cursor = ws.open_marked("lib/app/Gadget.cls", &source);
            let answer = ws.complete_at("lib/app/Gadget.cls", cursor, trigger);
            assert!(
                matches!(answer, completion::Answer::Null),
                "{receiver:?}: {}",
                answer.summary()
            );
        }
    }
    // A static constructor refuses them too, an instance constructor does not.
    for receiver in ["THIS-OBJECT:|", "SUPER:|"] {
        let mut ws = files().start();
        let answer = ws.complete("lib/app/Gadget.cls", &constructor("STATIC", receiver));
        assert!(
            matches!(answer, completion::Answer::Null),
            "static constructor {receiver:?}: {}",
            answer.summary()
        );
    }
    let mut ws = files().start();
    let answer = ws.complete(
        "lib/app/Gadget.cls",
        &constructor("PUBLIC", "THIS-OBJECT:|"),
    );
    answer.list().contains(METHOD, &["Describe"]);
    // The same receivers in an instance method still give the members.
    let mut ws = files().start();
    let answer = ws.complete(
        "lib/app/Gadget.cls",
        &gadget("METHOD PUBLIC", "THIS-OBJECT:|"),
    );
    answer.list().contains(METHOD, &["Describe", "Run"]);
    let answer = ws.complete("lib/app/Gadget.cls", &gadget("METHOD PUBLIC", "SUPER:|"));
    answer.list().contains(METHOD, &["Describe"]);
}

/// X13.
#[test]
fn an_inheritance_cycle_still_answers_with_the_members_of_both_classes() {
    let mut ws = files()
        .file(
            "lib/app/LoopA.cls",
            "CLASS app.LoopA INHERITS app.LoopB:
    METHOD PUBLIC VOID FromA():
    END METHOD.
END CLASS.
",
        )
        .file(
            "lib/app/LoopB.cls",
            "CLASS app.LoopB INHERITS app.LoopA:
    METHOD PUBLIC VOID FromB():
    END METHOD.
END CLASS.
",
        )
        .start();
    let answer = ws.complete("main.p", "DEFINE VARIABLE oA AS app.LoopA NO-UNDO.\noA:|");
    let list = answer.list();
    list.contains(METHOD, &["FromA", "FromB"]);
    // Cannot fail before #154: no source answers for `Progress.Lang.Object`,
    // so every list is incomplete.
    assert!(list.incomplete, "{}", list.summary());
}

/// X14.
#[test]
fn a_chain_longer_than_the_bound_gives_the_near_members_and_an_incomplete_list() {
    const LENGTH: usize = 80;
    let mut files = files();
    for level in 0..LENGTH {
        let parent = if level + 1 < LENGTH {
            format!(" INHERITS app.Deep{}", level + 1)
        } else {
            String::new()
        };
        files = files.file(
            &format!("lib/app/Deep{level}.cls"),
            &format!(
                "CLASS app.Deep{level}{parent}:
    METHOD PUBLIC VOID Level{level}():
    END METHOD.
END CLASS.
"
            ),
        );
    }
    let mut ws = files.start();
    let answer = ws.complete("main.p", "DEFINE VARIABLE oD AS app.Deep0 NO-UNDO.\noD:|");
    let list = answer.list();
    list.contains(METHOD, &["Level0", "Level1", "Level40"]);
    list.lacks(&[&format!("Level{}", LENGTH - 1)]);
    // Cannot fail before #154: no source answers for `Progress.Lang.Object`,
    // so every list is incomplete.
    assert!(list.incomplete, "{}", list.summary());
}

const BASE: &str = "CLASS app.Base:
    DEFINE PUBLIC STATIC VARIABLE sPub AS INTEGER NO-UNDO.
    DEFINE PROTECTED STATIC VARIABLE sProt AS INTEGER NO-UNDO.
    DEFINE PRIVATE STATIC VARIABLE sPriv AS INTEGER NO-UNDO.
    DEFINE PROTECTED VARIABLE vProt AS INTEGER NO-UNDO.
    DEFINE PACKAGE-PROTECTED VARIABLE vPkgProt AS INTEGER NO-UNDO.
    DEFINE PACKAGE-PRIVATE VARIABLE vPkgPriv AS INTEGER NO-UNDO.
    METHOD PUBLIC VOID mObj(INPUT p AS Progress.Lang.Object):
    END METHOD.
    METHOD PUBLIC VOID mPart(INPUT p AS app.Part):
    END METHOD.
    METHOD PUBLIC VOID mMore(INPUT p AS CHARACTER):
    END METHOD.
    METHOD PUBLIC VOID mNet(INPUT p AS System.Object):
    END METHOD.
    METHOD PUBLIC VOID mNowhere(INPUT p AS nowhere.Thing):
    END METHOD.
END CLASS.
";

const PART: &str = "CLASS app.Part:
END CLASS.
";

const KID: &str = "USING Progress.Lang.*.
USING app.*.
CLASS app.Kid INHERITS app.Base:
    METHOD OVERRIDE PUBLIC VOID mObj(INPUT p AS Object):
    END METHOD.
    METHOD OVERRIDE PUBLIC VOID mPart(INPUT p AS Part):
    END METHOD.
    METHOD PUBLIC VOID mMore(INPUT p AS INTEGER):
    END METHOD.
    METHOD OVERRIDE PUBLIC VOID mNet(INPUT p AS System.Object):
    END METHOD.
    METHOD OVERRIDE PUBLIC VOID mNowhere(INPUT p AS nowhere.Thing):
    END METHOD.
    METHOD PUBLIC VOID Run():
        THIS-OBJECT:|
    END METHOD.
END CLASS.
";

fn hierarchy_files() -> Files {
    files()
        .file("lib/app/Base.cls", BASE)
        .file("lib/app/Part.cls", PART)
        .file(
            "lib/app/Kid.cls",
            KID.replace("THIS-OBJECT:|", "RETURN.").as_str(),
        )
}

/// X15.
#[test]
fn an_override_that_spells_a_parameter_type_another_way_is_one_method() {
    let mut ws = hierarchy_files().start();
    // Through a value, and through `THIS-OBJECT` in the class of the file.
    let answer = ws.complete("main.p", "DEFINE VARIABLE oK AS app.Kid NO-UNDO.\noK:|");
    let outside = answer.list();
    let answer = ws.complete("lib/app/Kid.cls", KID);
    let inside = answer.list();
    for list in [outside, inside] {
        assert_eq!(
            detail_of(list, METHOD, "mObj"),
            "METHOD VOID (INPUT Object)"
        );
        assert_eq!(detail_of(list, METHOD, "mPart"), "METHOD VOID (INPUT Part)");
        // A name that does not resolve is compared as written.
        assert_eq!(
            detail_of(list, METHOD, "mNet"),
            "METHOD VOID (INPUT System.Object)"
        );
        assert_eq!(
            detail_of(list, METHOD, "mNowhere"),
            "METHOD VOID (INPUT nowhere.Thing)"
        );
        // A real overload is still one.
        assert_eq!(
            detail_of(list, METHOD, "mMore"),
            "METHOD VOID (INPUT INTEGER) (+1 overload)"
        );
    }
}

/// X16.
#[test]
fn a_package_protected_member_of_a_parent_is_not_offered() {
    let mut ws = hierarchy_files().start();
    let source = "CLASS far.Far INHERITS app.Base:
    METHOD PUBLIC VOID Run():
        THIS-OBJECT:|
    END METHOD.
END CLASS.
";
    let answer = ws.complete("lib/far/Far.cls", source);
    let list = answer.list();
    list.contains(PROPERTY, &["vProt"]);
    list.lacks(&["vPkgProt", "vPkgPriv"]);
}

/// X17.
#[test]
fn the_type_name_of_a_parent_in_a_subclass_gives_its_protected_static_members() {
    let mut ws = hierarchy_files().start();
    let source = KID.replace("THIS-OBJECT:|", "app.Base:|");
    let answer = ws.complete("lib/app/Kid.cls", &source);
    let list = answer.list();
    list.contains(PROPERTY, &["sPub", "sProt"]);
    list.lacks(&["sPriv", "vProt"]);
    // A class that is no subclass gets the public ones only.
    let answer = ws.complete("main.p", "app.Base:|");
    let list = answer.list();
    list.contains(PROPERTY, &["sPub"]);
    list.lacks(&["sProt", "sPriv"]);
}

/// X18.
#[test]
fn a_chain_of_classes_that_repeat_their_interfaces_keeps_its_deepest_member() {
    const LENGTH: usize = 25;
    let mut files = files()
        .file(
            "lib/app/IA.cls",
            "INTERFACE app.IA:\n    METHOD PUBLIC VOID FromIA().\nEND INTERFACE.\n",
        )
        .file(
            "lib/app/IB.cls",
            "INTERFACE app.IB:\n    METHOD PUBLIC VOID FromIB().\nEND INTERFACE.\n",
        );
    for level in 0..LENGTH {
        let parent = if level + 1 < LENGTH {
            format!(" INHERITS app.Lvl{}", level + 1)
        } else {
            String::new()
        };
        files = files.file(
            &format!("lib/app/Lvl{level}.cls"),
            &format!(
                "CLASS app.Lvl{level}{parent} IMPLEMENTS app.IA, app.IB:
    METHOD PUBLIC VOID Lvl{level}():
    END METHOD.
END CLASS.
"
            ),
        );
    }
    let mut ws = files.start();
    let answer = ws.complete("main.p", "DEFINE VARIABLE oL AS app.Lvl0 NO-UNDO.\noL:|");
    answer
        .list()
        .contains(METHOD, &["Lvl0", "Lvl12", "Lvl24", "FromIA", "FromIB"]);
}

/// X19.
#[test]
fn a_diamond_of_interfaces_ten_levels_deep_gives_every_member_once() {
    const DEPTH: usize = 10;
    let mut files = files();
    for level in 0..DEPTH {
        let names: &[&str] = if level == 0 { &[""] } else { &["a", "b"] };
        for side in names {
            let parents = if level + 1 < DEPTH {
                format!(" INHERITS app.I{}a, app.I{}b", level + 1, level + 1)
            } else {
                String::new()
            };
            files = files.file(
                &format!("lib/app/I{level}{side}.cls"),
                &format!(
                    "INTERFACE app.I{level}{side}{parents}:
    METHOD PUBLIC VOID M{level}{side}().
END INTERFACE.
"
                ),
            );
        }
    }
    let mut ws = files.start();
    let answer = ws.complete("main.p", "DEFINE VARIABLE oI AS app.I0 NO-UNDO.\noI:|");
    let list = answer.list();
    list.contains(METHOD, &["M0", "M5a", "M9a", "M9b"]);
    // One interface at the top and two for each of the nine levels below, and the four methods
    // of `Progress.Lang.Object`, which every interface has too.
    let methods = list
        .items
        .iter()
        .filter(|item| item["kind"] == METHOD)
        .count();
    assert_eq!(methods, 1 + 2 * (DEPTH - 1) + 4, "{}", list.summary());
}
