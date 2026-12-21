//! `textDocument/completion` of the members after `receiver:` through the real
//! `oxabl lsp`: the receiver forms, the access and static rules, the cases
//! that give `null`, overloads, resolve and the keyword case.
//!
//! All fixtures are synthetic ABL.

use crate::completion;

use completion::{Answer, Case, Files, List, METHOD, PROPERTY, documentation, label};
use serde_json::Value;

const EVENT: u64 = 23;

const UTIL: &str = "CLASS app.Util:
    DEFINE PUBLIC PROPERTY Title AS CHARACTER NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Child AS app.Part NO-UNDO GET. SET.
    DEFINE PRIVATE VARIABLE cHidden AS CHARACTER NO-UNDO.
    DEFINE PROTECTED VARIABLE iGuarded AS INTEGER NO-UNDO.
    DEFINE PUBLIC STATIC VARIABLE iCount AS INTEGER NO-UNDO.
    DEFINE PUBLIC EVENT Changed SIGNATURE VOID (INPUT n AS INTEGER).
    METHOD PUBLIC VOID Greet():
    END METHOD.
    METHOD PUBLIC VOID Greet(INPUT pcName AS CHARACTER):
    END METHOD.
    METHOD PUBLIC VOID Greet(INPUT piTimes AS INTEGER):
    END METHOD.
    METHOD PUBLIC app.Part Make():
        RETURN ?.
    END METHOD.
    METHOD PRIVATE VOID Secret():
    END METHOD.
    METHOD PROTECTED VOID Guard():
    END METHOD.
    METHOD PUBLIC STATIC app.Util Shared():
        RETURN ?.
    END METHOD.
END CLASS.
";

const PART: &str = "CLASS app.Part:
    DEFINE PUBLIC PROPERTY Size AS INTEGER NO-UNDO GET. SET.
    METHOD PUBLIC INTEGER Measure():
        RETURN 1.
    END METHOD.
END CLASS.
";

const COLOR: &str = "ENUM app.Color:
    DEFINE ENUM Red Green Blue.
END ENUM.
";

const SPECIAL_HEAD: &str = "CLASS app.Special INHERITS app.Util:
    DEFINE PRIVATE VARIABLE cOwn AS CHARACTER NO-UNDO.
    DEFINE PROTECTED VARIABLE iOwnGuarded AS INTEGER NO-UNDO.
    METHOD PUBLIC VOID Extra():
    END METHOD.
";

/// The members of `Progress.Lang.Object`, which every class has.
const OBJECT_METHODS: &[&str] = &["Clone", "Equals", "GetClass", "ToString"];

fn files(case: Case) -> Files {
    Files::config_a(case)
        .file("lib/app/Util.cls", UTIL)
        .file("lib/app/Part.cls", PART)
        .file("lib/app/Color.cls", COLOR)
}

/// A `.p` that declares `oUtil`, with `tail` after it.
fn main_p(tail: &str) -> String {
    format!("DEFINE VARIABLE oUtil AS app.Util NO-UNDO.\n{tail}")
}

/// Run `marked` with the `:` trigger and again invoked: both must answer
/// as `check` says.
#[track_caller]
fn both(case: Case, file: &str, marked: &str, check: impl Fn(&Answer)) {
    check(&files(case).start().complete_trigger(file, marked, ":"));
    check(&files(case).start().complete(file, marked));
}

fn has(list: &List, label_: &str) -> bool {
    list.items.iter().any(|i| label(i) == label_)
}

#[track_caller]
fn must_have(list: &List, labels: &[&str]) {
    for l in labels {
        assert!(has(list, l), "`{l}` is missing in {}", list.summary());
    }
}

#[track_caller]
fn instance_members(list: &List) {
    list.contains(PROPERTY, &["Title", "Child"]);
    list.contains(METHOD, &["Greet", "Make"]);
    list.contains(EVENT, &["Changed"]);
}

fn start_of_replace(item: &Value) -> u64 {
    let edit = &item["textEdit"];
    let range = if edit.get("replace").is_some() {
        &edit["replace"]
    } else {
        &edit["range"]
    };
    range["start"]["character"].as_u64().expect("a range start")
}

/// M1.
#[test]
fn a_variable_of_a_class_gives_its_public_instance_members() {
    both(Case::Upper, "main.p", &main_p("oUtil:|"), |answer| {
        let list = answer.list();
        instance_members(list);
        list.lacks(&["cHidden", "Secret", "iGuarded", "Guard", "iCount", "Shared"]);
        // The members of `Progress.Lang.Object` are read from the built-in catalog, so the list
        // is whole.
        must_have(list, OBJECT_METHODS);
        assert!(!list.incomplete, "{}", list.summary());
    });
}

/// M2.
#[test]
fn a_partly_typed_member_still_gives_the_members_and_replaces_the_word() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete("main.p", &main_p("oUtil:Gr|"));
    let list = answer.list();
    instance_members(list);
    // The line is `oUtil:Gr`: the word `Gr` starts at character 6.
    assert_eq!(start_of_replace(list.item(METHOD, "Greet")), 6);
}

/// M3.
#[test]
fn this_object_gives_the_private_and_protected_members_and_the_inherited_ones() {
    let source = format!(
        "{SPECIAL_HEAD}    METHOD PUBLIC VOID Run():
        THIS-OBJECT:|
    END METHOD.
END CLASS.
"
    );
    both(Case::Upper, "lib/app/Special.cls", &source, |answer| {
        let list = answer.list();
        list.contains(
            PROPERTY,
            &["cOwn", "iOwnGuarded", "Title", "Child", "iGuarded"],
        );
        list.contains(METHOD, &["Extra", "Run", "Greet", "Guard", "Make"]);
        list.contains(EVENT, &["Changed"]);
        // A private member of the parent is not reached, and no static one.
        list.lacks(&["cHidden", "Secret", "iCount", "Shared"]);
        must_have(list, OBJECT_METHODS);
        assert!(!list.incomplete, "{}", list.summary());
    });
}

/// M4.
#[test]
fn super_gives_only_what_the_parent_gives() {
    let source = format!(
        "{SPECIAL_HEAD}    METHOD PUBLIC VOID Run():
        SUPER:|
    END METHOD.
END CLASS.
"
    );
    both(Case::Upper, "lib/app/Special.cls", &source, |answer| {
        let list = answer.list();
        list.contains(PROPERTY, &["Title", "iGuarded"]);
        list.contains(METHOD, &["Greet", "Guard"]);
        list.lacks(&["cOwn", "iOwnGuarded", "Extra", "Run", "cHidden", "Secret"]);
    });
}

/// M5.
#[test]
fn a_type_name_gives_only_static_members() {
    both(Case::Upper, "main.p", "app.Util:|", |answer| {
        let list = answer.list();
        list.contains(METHOD, &["Shared"]);
        list.contains(PROPERTY, &["iCount"]);
        list.lacks(&[
            "Greet", "Title", "Child", "Changed", "Make", "cHidden", "Guard",
        ]);
    });
    // A simple name that a `USING` gives.
    both(Case::Upper, "main.p", "USING app.*.\nUtil:|", |answer| {
        let list = answer.list();
        list.contains(METHOD, &["Shared"]);
        list.lacks(&["Greet", "Title"]);
    });
}

/// M6.
#[test]
fn new_and_cast_give_the_instance_members() {
    both(
        Case::Upper,
        "main.p",
        "DEFINE VARIABLE iX AS INTEGER NO-UNDO.\niX = NEW app.Util():|",
        |answer| {
            let list = answer.list();
            instance_members(list);
            list.lacks(&["cHidden", "iCount"]);
        },
    );
    both(
        Case::Upper,
        "main.p",
        "DEFINE VARIABLE oAny AS Progress.Lang.Object NO-UNDO.\nCAST(oAny, app.Util):|",
        |answer| {
            let list = answer.list();
            instance_members(list);
            list.lacks(&["cHidden", "iCount"]);
        },
    );
}

/// M7.
#[test]
fn a_chain_follows_the_type_of_a_property_or_a_method() {
    both(Case::Upper, "main.p", &main_p("oUtil:Child:|"), |answer| {
        let list = answer.list();
        list.contains(PROPERTY, &["Size"]);
        list.contains(METHOD, &["Measure"]);
        list.lacks(&["Greet", "Title"]);
    });
    both(Case::Upper, "main.p", &main_p("oUtil:Make():|"), |answer| {
        let list = answer.list();
        list.contains(METHOD, &["Measure"]);
        list.lacks(&["Greet", "Title"]);
    });
}

/// M8.
#[test]
fn an_overloaded_method_is_one_item_with_the_count_of_the_others() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete("main.p", &main_p("oUtil:|"));
    let list = answer.list();
    let greets = list.items.iter().filter(|i| label(i) == "Greet").count();
    assert_eq!(greets, 1, "{}", list.summary());
    let detail = list.item(METHOD, "Greet")["detail"]
        .as_str()
        .expect("a detail")
        .to_string();
    assert!(detail.starts_with("METHOD VOID"), "{detail}");
    assert!(detail.contains("(+2 overloads)"), "{detail}");
    let single = list.item(METHOD, "Make")["detail"]
        .as_str()
        .expect("a detail");
    assert!(!single.contains("overload"), "{single}");
}

/// M9.
#[test]
fn an_enum_type_name_gives_its_members() {
    both(Case::Upper, "main.p", "app.Color:|", |answer| {
        must_have(answer.list(), &["Red", "Green", "Blue"]);
    });
}

/// M10.
#[test]
fn a_receiver_that_is_not_a_class_gives_null() {
    // A handle and a system handle list their attributes and methods
    // (`completion_handles_lsp.rs`).
    // A frame, a browse or a stream after `WITH` or `DOWN` ends a block header:
    // the colon starts no member.
    let cases = [
        "FOR EACH Customer:|",
        "oMissing:|",
        "DEFINE FRAME f WITH SIDE-LABELS.\nDO WITH FRAME f:|",
        "DEFINE FRAME f WITH SIDE-LABELS.\nREPEAT WITH FRAME f:|",
        "DEFINE FRAME f WITH SIDE-LABELS.\nFOR EACH Customer NO-LOCK WITH FRAME f:|",
        "FOR EACH Customer WITH 5 DOWN FRAME f:|",
        "DO WITH FRAME fMain:|",
        "IF TRUE THEN DO WITH FRAME f:|",
        "DO FOR Customer WITH FRAME f:|",
        "lbl: DO ON ERROR UNDO, LEAVE WITH FRAME f:|",
    ];
    for source in cases {
        for trigger in [Some(":"), None] {
            let mut ws = files(Case::Upper).start();
            let cursor = ws.open_marked("main.p", source);
            ws.complete_at("main.p", cursor, trigger).assert_null();
        }
    }
}

/// M11.
#[test]
fn resolve_gives_each_overload_and_the_declaring_class() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete("main.p", &main_p("oUtil:|"));
    let item = answer.list().item(METHOD, "Greet").clone();
    let resolved = ws.resolve(&item);
    assert_eq!(resolved["label"], item["label"]);
    let text = documentation(&resolved);
    assert!(text.matches("Greet").count() >= 3, "{text}");
    assert!(text.contains("pcName AS CHARACTER"), "{text}");
    assert!(text.contains("piTimes AS INTEGER"), "{text}");
    assert!(text.contains("app.Util"), "{text}");
}

/// M12.
#[test]
fn lower_case_and_abbreviated_keywords_find_the_same_members() {
    let source = "class app.Special inherits app.Util:
    define private variable cOwn as character no-undo.
    method public void run():
        this-object:|
    end method.
end class.
";
    both(Case::Lower, "lib/app/Special.cls", source, |answer| {
        let list = answer.list();
        list.contains(PROPERTY, &["cOwn", "Title"]);
        list.contains(METHOD, &["Greet", "run"]);
    });
    let source = "def var oUtil as app.Util no-undo.\noUtil:|";
    both(Case::Lower, "main.p", source, |answer| {
        instance_members(answer.list());
    });
}

/// M13.
#[test]
fn this_object_without_a_colon_is_one_item() {
    for (case, word) in [(Case::Upper, "THIS-OBJ"), (Case::Lower, "this-obj")] {
        let source = format!(
            "{SPECIAL_HEAD}    METHOD PUBLIC VOID Run():\n        {word}|\n    END METHOD.\nEND CLASS.\n"
        );
        let answer = files(case).start().complete("lib/app/Special.cls", &source);
        let list = answer.list();
        let count = list
            .items
            .iter()
            .filter(|i| label(i).eq_ignore_ascii_case("this-object"))
            .count();
        assert_eq!(count, 1, "{}", list.summary());
    }
}

/// M14.
#[test]
fn a_member_access_inside_an_expression_finds_the_receiver() {
    let answer = files(Case::Upper)
        .start()
        .complete("main.p", &main_p("IF oUtil:|"));
    instance_members(answer.list());
}

/// A `PROTECTED` member of a built-in class is listed in a subclass of the class that declares
/// it (`THIS-OBJECT`, `SUPER` and the names of the body), through a class of the workspace too,
/// and never through a value, as the resolve pass reads a built-in receiver from outside.
#[test]
fn a_protected_member_of_a_built_in_class_is_listed_in_a_subclass_only() {
    const ENTITY: &str = "OpenEdge.BusinessLogic.BusinessEntity";
    let class = |name: &str, parent: &str, receiver: &str| {
        format!(
            "CLASS app.{name} INHERITS {parent}:\n    METHOD PUBLIC VOID Run():\n        \
             DEFINE VARIABLE be AS {ENTITY} NO-UNDO.\n        {receiver}\n    END METHOD.\nEND CLASS.\n"
        )
    };
    let mut ws = files(Case::Upper)
        .file(
            "lib/app/Mid.cls",
            &format!("CLASS app.Mid INHERITS {ENTITY}:\nEND CLASS.\n"),
        )
        .start();
    let protected = ["DoFill", "ReadData", "CommitData", "Submit"];
    let guarded = ["ProDataSet", "SkipList"];
    let mut ask = |file: &str, marked: &str| ws.complete(file, marked);

    // In a subclass of the class that declares the members, and through a class of the
    // workspace that inherits it.
    for (file, name, parent) in [
        ("lib/app/Orders.cls", "Orders", ENTITY),
        ("lib/app/Deep.cls", "Deep", "app.Mid"),
    ] {
        for receiver in ["THIS-OBJECT:|", "SUPER:|", "|"] {
            let answer = ask(file, &class(name, parent, receiver));
            let list = answer.list();
            list.contains(METHOD, &protected);
            list.contains(PROPERTY, &guarded);
            must_have(list, &["Clone", "ToString"]);
        }
        // Through a value of the class: the public members only.
        let answer = ask(file, &class(name, parent, "be:|"));
        let list = answer.list();
        list.lacks(&protected);
        list.lacks(&guarded);
        must_have(list, &["Clone", "ToString"]);
    }

    // In a class that inherits another class, in a class that inherits nothing and in a
    // procedure: the public members only.
    for (file, source) in [
        (
            "lib/app/Other.cls",
            class("Other", "Progress.Lang.Object", "THIS-OBJECT:|"),
        ),
        ("lib/app/Apart.cls", class("Apart", "app.Util", "be:|")),
        (
            "plain.p",
            format!("DEFINE VARIABLE be AS {ENTITY} NO-UNDO.\nbe:|\n"),
        ),
    ] {
        let answer = ask(file, &source);
        let list = answer.list();
        list.lacks(&protected);
        list.lacks(&guarded);
        must_have(list, &["Clone", "ToString"]);
    }
}

/// A class of the workspace that inherits a built-in class lists the members of the built-in
/// class after its own, and its list is whole when the built-in class is.
#[test]
fn a_class_that_inherits_a_built_in_class_lists_its_built_in_members() {
    const ERR: &str = "CLASS app.MyErr INHERITS Progress.Lang.AppError:
    DEFINE PUBLIC PROPERTY Code AS INTEGER NO-UNDO GET. SET.
    METHOD PUBLIC VOID Go():
        THIS-OBJECT:|
    END METHOD.
END CLASS.
";
    // A new session for each request: a request after an edit reads a stale base, which is
    // never whole.
    let ask = |file: &str, source: &str| {
        files(Case::Upper)
            .file(
                "lib/app/MyErr.cls",
                &ERR.replace("THIS-OBJECT:|", "RETURN."),
            )
            .start()
            .complete(file, source)
    };
    // Through its own body, with and without the colon: the names of the class body.
    for marked in [ERR, &ERR.replace("THIS-OBJECT:|", "|")] {
        let answer = ask("lib/app/MyErr.cls", marked);
        let list = answer.list();
        list.contains(PROPERTY, &["Code", "NumMessages"]);
        list.contains(
            METHOD,
            &["Go", "GetMessage", "AddMessage", "ToString", "Clone"],
        );
        assert!(!list.incomplete, "{}", list.summary());
    }
    // Through a value of the class and through `SUPER`.
    let answer = ask(
        "main.p",
        "DEFINE VARIABLE oErr AS app.MyErr NO-UNDO.\noErr:|\n",
    );
    let list = answer.list();
    list.contains(PROPERTY, &["Code", "NumMessages"]);
    list.contains(METHOD, &["GetMessage", "ToString"]);
    assert!(!list.incomplete, "{}", list.summary());
    let answer = ask(
        "lib/app/MyErr.cls",
        &ERR.replace("THIS-OBJECT:|", "SUPER:|"),
    );
    let list = answer.list();
    list.contains(METHOD, &["GetMessage", "ToString"]);
    list.lacks(&["Code", "Go"]);
    assert!(!list.incomplete, "{}", list.summary());
}

/// A method of a built-in class is one more overload of a method of the workspace that has its
/// name, unless it has the parameter types of that method: then the method is the one that it
/// overrides. A name of the workspace reads no tail: the methods of `Progress.Lang.Object` are
/// for a name that no class gave.
#[test]
fn a_method_of_the_workspace_hides_the_built_in_method_it_overrides() {
    const OVER: &str = "CLASS app.Over INHERITS Progress.Lang.AppError:
    METHOD PUBLIC OVERRIDE CHARACTER GetMessage(INPUT piNum AS INTEGER):
        RETURN \"\".
    END METHOD.
    METHOD PUBLIC CHARACTER AddMessage(INPUT pcText AS CHARACTER):
        RETURN \"\".
    END METHOD.
END CLASS.
";
    let mut ws = files(Case::Upper).file("lib/app/Over.cls", OVER).start();
    let answer = ws.complete(
        "main.p",
        "DEFINE VARIABLE oOver AS app.Over NO-UNDO.\noOver:|\n",
    );
    let list = answer.list();
    let detail = |name: &str| {
        list.item(METHOD, name)["detail"]
            .as_str()
            .expect("a detail")
            .to_string()
    };
    // The same parameters: the method of the class, with no other overload.
    assert!(
        !detail("GetMessage").contains("overload"),
        "{}",
        detail("GetMessage")
    );
    // Other parameters: the overloads of the catalog come after it.
    assert!(
        detail("AddMessage").contains("overload"),
        "{}",
        detail("AddMessage")
    );
    // A name of the catalog only: its own item, and the tail.
    list.contains(METHOD, &["RemoveMessage", "ToString", "Clone"]);
}

/// An `ENUM` of the workspace has the implicit methods of an enum, and the members of
/// `Progress.Lang.Enum`.
#[test]
fn an_enum_of_the_workspace_lists_the_methods_of_progress_lang_enum() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete(
        "main.p",
        "DEFINE VARIABLE oColor AS app.Color NO-UNDO.\noColor:|\n",
    );
    let list = answer.list();
    list.contains(METHOD, &["GetValue", "ToString", "Equals"]);
    list.lacks(&["Red", "Green", "Blue"]);
    assert!(!list.incomplete, "{}", list.summary());
}

/// A chain goes on through a property of the workspace whose type is a built-in class, and the
/// list after it is the one of the built-in class.
#[test]
fn a_chain_follows_a_property_of_a_built_in_type() {
    const HOLDER: &str = "CLASS app.Holder:
    DEFINE PUBLIC PROPERTY Err AS Progress.Lang.AppError NO-UNDO GET. SET.
    METHOD PUBLIC Progress.Lang.AppError Last():
        RETURN ?.
    END METHOD.
END CLASS.
";
    for chain in ["oH:Err:|", "oH:Last():|"] {
        let source = format!("DEFINE VARIABLE oH AS app.Holder NO-UNDO.\n{chain}\n");
        let answer = files(Case::Upper)
            .file("lib/app/Holder.cls", HOLDER)
            .start()
            .complete("main.p", &source);
        let list = answer.list();
        list.contains(METHOD, &["GetMessage", "ToString"]);
        list.contains(PROPERTY, &["NumMessages"]);
        list.lacks(&["Err", "Last"]);
        assert!(!list.incomplete, "{}", list.summary());
    }
}

/// A built-in class that the catalog does not hold whole leaves the list of its subclass open.
#[test]
fn a_class_that_inherits_an_incomplete_built_in_class_gives_an_incomplete_list() {
    // `OpenEdge.Core.String` is in the catalog with members that the runtime has and it lacks.
    let source = "CLASS app.Text INHERITS OpenEdge.Core.String:
    METHOD PUBLIC VOID Go():
        THIS-OBJECT:|
    END METHOD.
END CLASS.
";
    let answer = files(Case::Upper)
        .file("lib/app/Text.cls", source)
        .start()
        .complete("lib/app/Text.cls", source);
    let list = answer.list();
    list.contains(METHOD, &["Go", "ToString"]);
    assert!(list.incomplete, "{}", list.summary());
}
