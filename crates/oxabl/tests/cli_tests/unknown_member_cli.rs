//! `CL007` on the classes of the workspace through `oxabl check`: a member that
//! no class of the chain has, and silence where a level is not read whole.

use crate::common::builtin_classes_ws::{CONFIG_STRICT, Finding, Workspace, check, finding};

const BASE: &str = "CLASS app.Base:\n\
    \x20   DEFINE PUBLIC PROPERTY Total AS INTEGER NO-UNDO GET. SET.\n\
    \x20   DEFINE PRIVATE VARIABLE iHidden AS INTEGER NO-UNDO.\n\
    \x20   DEFINE PRIVATE QUERY qHidden FOR ttRow.\n\
    \x20   DEFINE PRIVATE STREAM sHidden.\n\
    \x20   DEFINE PUBLIC EVENT Saved SIGNATURE VOID ().\n\
    \x20   METHOD PUBLIC VOID Save():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";
const SHAPE: &str = "INTERFACE app.IShape:\n\
    \x20   METHOD PUBLIC DECIMAL Area().\n\
    END INTERFACE.\n";
const ORDER: &str = "CLASS app.Order INHERITS app.Base IMPLEMENTS app.IShape:\n\
    \x20   METHOD PUBLIC DECIMAL Area():\n\
    \x20       RETURN 1.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";
const COLOR: &str = "ENUM app.Color:\n    DEFINE ENUM Red Green.\nEND ENUM.\n";

const USES: &str = "DEFINE VARIABLE oOrder AS app.Order NO-UNDO.\n\
    DEFINE VARIABLE oShape AS app.IShape NO-UNDO.\n\
    MESSAGE oOrder:Total oOrder:iHidden oOrder:Area() oOrder:ToString().\n\
    MESSAGE oShape:Area() oShape:ToString() app.Color:Red app.Color:GetEnum(\"Red\").\n\
    MESSAGE oOrder:qHidden oOrder:sHidden.\n\
    oOrder:Saved:Publish().\n\
    MESSAGE oOrder:Totl.\n\
    oOrder:Sve().\n\
    MESSAGE oShape:Perimeter().\n\
    MESSAGE app.Color:Gren.\n";

fn workspace() -> Workspace {
    let ws = Workspace::new(Some(CONFIG_STRICT));
    ws.write("app/Base.cls", BASE);
    ws.write("app/IShape.cls", SHAPE);
    ws.write("app/Order.cls", ORDER);
    ws.write("app/Color.cls", COLOR);
    ws
}

fn unknown(line: &str, class: &str, name: &str) -> Finding {
    finding(
        line,
        format!("class `{class}` has no member `{name}`"),
        name,
    )
}

fn found(ws: &Workspace, file: &str) -> Vec<Finding> {
    check(ws, file).findings("CL007")
}

#[test]
fn a_member_that_no_class_of_the_chain_has_is_reported() {
    let ws = workspace();
    ws.write("uses.p", USES);
    assert_eq!(
        found(&ws, "uses.p"),
        vec![
            unknown("MESSAGE oOrder:Totl.", "app.Order", "Totl"),
            unknown("oOrder:Sve().", "app.Order", "Sve"),
            unknown("MESSAGE oShape:Perimeter().", "app.IShape", "Perimeter"),
            unknown("MESSAGE app.Color:Gren.", "app.Color", "Gren"),
        ]
    );
}

#[test]
fn the_class_of_the_file_is_judged_through_this_object() {
    let ws = workspace();
    ws.write(
        "app/Invoice.cls",
        "CLASS app.Invoice INHERITS app.Base:\n\
         \x20   METHOD PUBLIC VOID Run():\n\
         \x20       THIS-OBJECT:Save().\n\
         \x20       MESSAGE THIS-OBJECT:Total.\n\
         \x20       THIS-OBJECT:Sav().\n\
         \x20   END METHOD.\n\
         END CLASS.\n",
    );
    assert_eq!(
        found(&ws, "app/Invoice.cls"),
        vec![unknown("THIS-OBJECT:Sav().", "app.Invoice", "Sav")]
    );
}

#[test]
fn a_level_that_is_not_read_whole_gives_no_finding() {
    let use_of = "DEFINE VARIABLE o AS app.Sub NO-UNDO.\nMESSAGE o:Missing.\n";
    let sub = "CLASS app.Sub INHERITS app.Top:\nEND CLASS.\n";
    let whole = "CLASS app.Top:\nEND CLASS.\n";
    let ws = workspace();
    ws.write("app/Sub.cls", sub);
    ws.write("uses.p", use_of);
    ws.write("app/Top.cls", whole);
    // The run is alive: the whole chain gives the finding.
    let control = vec![unknown("MESSAGE o:Missing.", "app.Sub", "Missing")];
    assert_eq!(found(&ws, "uses.p"), control);
    for broken in [
        // An include that does not resolve, among the members and in a body.
        "CLASS app.Top:\n    {nothere.i}\nEND CLASS.\n",
        "CLASS app.Top:\n    METHOD PUBLIC VOID M():\n        {nothere.i}\n    END METHOD.\nEND CLASS.\n",
        // A parse error, and text that is not ABL, as of an encrypted file.
        "CLASS app.Top:\n    METHOD PUBLIC VOID M(:\nEND CLASS.\n",
        "\u{1}\u{2}xcode\u{3}\n",
        // A supertype that no file declares, and one of .NET.
        "CLASS app.Top INHERITS app.Gone:\nEND CLASS.\n",
        "CLASS app.Top INHERITS System.Windows.Forms.Form:\nEND CLASS.\n",
        "CLASS app.Top IMPLEMENTS app.IGone:\nEND CLASS.\n",
        // A cycle.
        "CLASS app.Top INHERITS app.Sub:\nEND CLASS.\n",
    ] {
        ws.write("app/Top.cls", broken);
        assert_eq!(found(&ws, "uses.p"), vec![], "{broken}");
    }
}

#[test]
fn a_file_that_cannot_hold_the_whole_class_gives_no_finding() {
    let ws = workspace();
    ws.write(
        "app/Part.cls",
        "CLASS app.Part:\n\
         \x20   {nothere.i}\n\
         \x20   METHOD PUBLIC VOID Run():\n\
         \x20       THIS-OBJECT:Missing().\n\
         \x20   END METHOD.\n\
         END CLASS.\n",
    );
    assert_eq!(found(&ws, "app/Part.cls"), vec![]);
}
