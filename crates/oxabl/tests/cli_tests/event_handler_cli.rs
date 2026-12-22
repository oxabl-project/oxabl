//! The handler that `Subscribe` and `Unsubscribe` of a class event name by
//! its method name, with no quotes: it is a use of the method.

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use serde_json::Value;
use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"w\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";

const PUBLISHER: &str =
    "CLASS Publisher:\n    DEFINE PUBLIC EVENT Saved SIGNATURE VOID ().\nEND CLASS.\n";

const BASE: &str =
    "CLASS Base:\n    METHOD PUBLIC VOID onInherited():\n    END METHOD.\nEND CLASS.\n";

const OTHER: &str =
    "CLASS Other:\n    METHOD PUBLIC VOID onOther():\n    END METHOD.\nEND CLASS.\n";

const LISTENER: &str = "CLASS Listener INHERITS Base:\n\
    \x20   DEFINE VARIABLE oPublisher AS Publisher NO-UNDO.\n\
    \x20   DEFINE VARIABLE oOther AS Other NO-UNDO.\n\
    \x20   CONSTRUCTOR PUBLIC Listener():\n\
    \x20       oPublisher = NEW Publisher().\n\
    \x20       oOther = NEW Other().\n\
    \x20       oPublisher:Saved:SUBSCRIBE(onBare).\n\
    \x20       oPublisher:Saved:SUBSCRIBE(THIS-OBJECT:onQualified).\n\
    \x20       oPublisher:Saved:SUBSCRIBE(oOther:onOther).\n\
    \x20       oPublisher:Saved:SUBSCRIBE(onInherited).\n\
    \x20       oPublisher:Saved:UNSUBSCRIBE(onGone).\n\
    \x20   END CONSTRUCTOR.\n\
    \x20   METHOD PUBLIC VOID onBare():\n    END METHOD.\n\
    \x20   METHOD PUBLIC VOID onQualified():\n    END METHOD.\n\
    \x20   METHOD PUBLIC VOID onGone():\n    END METHOD.\n\
    END CLASS.\n";

fn workspace(listener: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    for (name, text) in [
        ("oxabl.toml", CONFIG),
        ("Publisher.cls", PUBLISHER),
        ("Base.cls", BASE),
        ("Other.cls", OTHER),
        ("Listener.cls", listener),
    ] {
        fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

fn oxabl(root: &Path, arguments: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(arguments)
        .env_remove("OXABL_DLC_SOURCES")
        .current_dir(root)
        .output()
        .unwrap()
}

fn json(output: &Output) -> Value {
    serde_json::from_slice(&output.stdout)
        .unwrap_or_else(|_| panic!("{}", String::from_utf8_lossy(&output.stderr)))
}

/// The findings of `check`, as `line CODE`.
fn findings(root: &Path) -> Vec<String> {
    let report = json(&oxabl(root, &["check", "--json", "--no-format", "."]));
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| format!("{} {}", row["start"]["line"], row["code"].as_str().unwrap()))
        .collect()
}

#[test]
fn a_handler_named_by_its_method_is_a_use_of_the_method() {
    let dir = workspace(LISTENER);
    assert_eq!(findings(dir.path()), [""; 0]);
    let report = json(&oxabl(dir.path(), &["unused", "--json"]));
    let names: Vec<&str> = report["members"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| row["name"].as_str().unwrap())
        .collect();
    assert_eq!(names, [""; 0], "{report:#}");
}

#[test]
fn a_rename_of_a_handler_writes_the_name_in_the_subscription() {
    for (place, old, new) in [
        ("Listener.cls:13:24", "onBare", "onStored"),
        ("Listener.cls:15:24", "onQualified", "onStored"),
        ("Other.cls:2:24", "onOther", "onStored"),
    ] {
        let dir = workspace(LISTENER);
        let output = oxabl(dir.path(), &["rename", place, new]);
        assert_eq!(
            output.status.code(),
            Some(0),
            "{old}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        let listener = fs::read_to_string(dir.path().join("Listener.cls")).unwrap();
        let renamed = LISTENER.replace(old, new);
        assert_eq!(listener, renamed, "{old}");
        assert_eq!(findings(dir.path()), [""; 0], "{old}");
    }
}

/// A name that no method has stays a finding, and a `Subscribe` of a class of
/// the workspace takes the value that its argument names.
#[test]
fn a_name_of_no_method_and_an_argument_of_an_own_subscribe_keep_their_meaning() {
    let dir = workspace(
        "CLASS Listener:\n\
         \x20   DEFINE VARIABLE oPublisher AS Publisher NO-UNDO.\n\
         \x20   METHOD PUBLIC VOID Subscribe(cTopic AS CHARACTER):\n        MESSAGE cTopic.\n    END METHOD.\n\
         \x20   METHOD PUBLIC VOID run():\n\
         \x20       DEFINE VARIABLE onBare AS CHARACTER NO-UNDO.\n\
         \x20       onBare = \"t\".\n\
         \x20       THIS-OBJECT:Subscribe(onBare).\n\
         \x20       oPublisher:Saved:SUBSCRIBE(onNowhere).\n\
         \x20   END METHOD.\n\
         \x20   METHOD PUBLIC VOID onBare():\n    END METHOD.\n\
         END CLASS.\n",
    );
    assert_eq!(findings(dir.path()), ["10 LINT0001"]);
    let report = json(&oxabl(dir.path(), &["unused", "--json"]));
    let listed = report["members"]
        .as_array()
        .unwrap()
        .iter()
        .any(|row| row["name"] == "onBare");
    assert!(listed, "{report:#}");
}
