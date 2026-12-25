//! `oxabl check` with the rule `deprecated-use` (DP001): a use of a declaration
//! whose doc comment or annotation says that it is deprecated.
//!
//! All fixtures are synthetic ABL.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"dep\"\n\
     [workspace.sources]\ninclude_paths = [\".\"]\n";
const ON: &str = "[workspace.lint]\nenable = [\"deprecation\"]\n";

const GONE: &str = "/** @deprecated Use app.Tool. */
CLASS app.Gone:
    METHOD PUBLIC VOID Work(oTool AS app.Tool):
        oTool:Stale().
    END METHOD.
END CLASS.
";

const TOOL: &str = "CLASS app.Tool:
    @Deprecated(since=\"2.0\", message=\"Use Fresh.\").
    METHOD PUBLIC VOID Stale():
    END METHOD.

    /** @deprecated */
    DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO GET. SET.

    METHOD PUBLIC VOID Fresh():
        THIS-OBJECT:Stale().
        Count = 1.
    END METHOD.
END CLASS.
";

const SUB: &str = "CLASS app.Sub INHERITS app.Tool:
    METHOD PUBLIC VOID Work():
        Stale().
    END METHOD.
END CLASS.
";

/// The program says it of itself, so what it uses is no finding.
const STALE: &str = "/** @deprecated Use util/fresh.p. */

DEFINE VARIABLE oTool AS app.Tool NO-UNDO.
oTool:Stale().
";

/// An include that declares what it uses.
const OWN: &str = "DEFINE VARIABLE oOwn AS app.Tool NO-UNDO.
oOwn:Stale().
";

const MAIN: &str = "DEFINE VARIABLE oTool AS app.Tool NO-UNDO.
DEFINE VARIABLE oGone AS app.Gone NO-UNDO.
/** @deprecated Use iNew. */
DEFINE VARIABLE iOld AS INTEGER NO-UNDO.
DEFINE VARIABLE iNew AS INTEGER NO-UNDO.
/** @deprecated */
PROCEDURE oldWork:
END PROCEDURE.
oTool:Stale().
iNew = iOld + oTool:Count.
RUN oldWork.
RUN util/stale.p.
{use.i}
{own.i}
/** @deprecated */
PROCEDURE alsoOld:
    RUN oldWork.
    oTool:Stale().
END PROCEDURE.
oTool:Fresh().
";

fn project(lint: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    for (name, text) in [
        ("oxabl.toml", &format!("{CONFIG}{lint}") as &str),
        ("main.p", MAIN),
        ("use.i", "oTool:Stale().\n"),
        ("own.i", OWN),
        ("app/Gone.cls", GONE),
        ("app/Tool.cls", TOOL),
        ("app/Sub.cls", SUB),
        ("util/stale.p", STALE),
    ] {
        let path = dir.path().join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    dir
}

/// The `file:line message` of each DP001 finding of `check`, sorted.
fn findings(dir: &Path) -> Vec<String> {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .args(["check", "--no-format", "--json", "."])
        .output()
        .unwrap();
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let mut found: Vec<String> = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == "DP001")
        .map(|d| {
            let file = d["path"].as_str().unwrap().replace('\\', "/");
            let file = file.trim_start_matches("./");
            format!(
                "{file}:{} {}",
                d["start"]["line"],
                d["message"].as_str().unwrap()
            )
        })
        .collect();
    found.sort();
    found
}

#[test]
fn a_use_of_a_deprecated_declaration_is_a_finding_when_the_group_is_on() {
    let dir = project(ON);
    assert_eq!(
        findings(dir.path()),
        [
            "app/Sub.cls:3 `Stale` is deprecated since 2.0: Use Fresh.",
            "main.p:10 `Count` is deprecated",
            "main.p:10 `iOld` is deprecated: Use iNew.",
            "main.p:11 `oldWork` is deprecated",
            "main.p:12 `util/stale.p` is deprecated: Use util/fresh.p.",
            "main.p:13 `Stale` is deprecated since 2.0: Use Fresh. \
             (in use.i:1, reached through this include)",
            "main.p:2 `app.Gone` is deprecated: Use app.Tool.",
            "main.p:9 `Stale` is deprecated since 2.0: Use Fresh.",
            "own.i:2 `Stale` is deprecated since 2.0: Use Fresh.",
        ]
    );
}

#[test]
fn the_rule_is_off_when_the_configuration_does_not_name_it() {
    for lint in ["", "[workspace.lint]\nenable = [\"strict\"]\n"] {
        let dir = project(lint);
        assert_eq!(findings(dir.path()), [] as [&str; 0], "{lint:?}");
    }
}
