//! The `security` group through the real `oxabl lsp`: a finding in an include
//! is shown by the include and not by the includer, and
//! `[workspace.lint.security]` judges the file that holds the statement. All
//! fixtures are synthetic.

use crate::session;

use std::path::Path;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"p\"\n\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n\n\
    [workspace.schema.classes]\npii = [\"t.f\"]\n\n\
    [workspace.lint]\nenable = [\"security\"]\n\n\
    [workspace.lint.security]\ndisable-triggers = [\"allowed\"]\n\n\
    [workspace.lint.security.writers]\nt = [\"allowed\"]\n";

const SCHEMA: &str = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  \
    TABLE-TRIGGER \"WRITE\" NO-OVERRIDE PROCEDURE \"wr.p\" CRC \"?\"\n\n\
    ADD FIELD \"f\" OF \"t\" AS character\n  FORMAT \"x(8)\"\n  INITIAL \"\"\n  \
    POSITION 2\n  ORDER 10\n\n.\n";

/// An unused variable: its finding shows that the lint rules ran.
const MARKER: &str = "DEFINE VARIABLE unused AS INTEGER NO-UNDO.\n";
const OFF: &str = "DISABLE TRIGGERS FOR LOAD OF t.\n";

fn tree(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("schema.df", SCHEMA)]
        .iter()
        .chain(files)
    {
        let path = dir.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    dir
}

/// The 0-based lines of the findings `code` of `path` once a publish holds
/// `marker`, or `code` itself when `marker` is `None`.
#[track_caller]
fn found(session: &Session, path: &Path, code: &str, marker: Option<&str>) -> Vec<u64> {
    let uri = json!(file_uri(path));
    let wanted = json!(marker.unwrap_or(code));
    let published = session.wait_for(|m| {
        m["method"] == json!("textDocument/publishDiagnostics")
            && m["params"]["uri"] == uri
            && m["params"]["diagnostics"]
                .as_array()
                .is_some_and(|d| d.iter().any(|d| d["code"] == wanted))
    });
    published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == json!(code))
        .map(|d: &Value| d["range"]["start"]["line"].as_u64().unwrap())
        .collect()
}

#[test]
fn an_include_shows_its_own_finding_and_the_includer_does_not() {
    let includer = format!("{MARKER}{{inc/off.i}}\n");
    let include = format!("/* off */\n{OFF}");
    let dir = tree(&[("inc/off.i", &include), ("a.p", &includer)]);
    let mut session = Session::start(dir.path());

    let root = dir.path().join("a.p");
    session.open(&root, &includer);
    assert_eq!(
        found(&session, &root, "ABLSEC017", Some("LINT0002")),
        [0u64; 0]
    );

    let path = dir.path().join("inc/off.i");
    session.open(&path, &include);
    assert_eq!(found(&session, &path, "ABLSEC017", None), [1]);
}

#[test]
fn an_include_shows_its_metaschema_write_and_the_includer_does_not() {
    let includer = format!("{MARKER}{{inc/add.i}}\n");
    let include = "/* add */\nCREATE _User.\n";
    let dir = tree(&[("inc/add.i", include), ("a.p", &includer)]);
    let mut session = Session::start(dir.path());

    let root = dir.path().join("a.p");
    session.open(&root, &includer);
    assert_eq!(
        found(&session, &root, "ABLSEC018", Some("LINT0002")),
        [0u64; 0]
    );

    let path = dir.path().join("inc/add.i");
    session.open(&path, include);
    assert_eq!(found(&session, &path, "ABLSEC018", None), [1]);
}

#[test]
fn an_include_shows_a_write_that_the_policy_does_not_allow() {
    let includer = format!("{MARKER}{{inc/add.i}}\n");
    let include = "/* add */\nCREATE t.\n";
    let dir = tree(&[
        ("inc/add.i", include),
        ("allowed/add.i", include),
        ("a.p", &includer),
    ]);
    let mut session = Session::start(dir.path());

    let root = dir.path().join("a.p");
    session.open(&root, &includer);
    assert_eq!(
        found(&session, &root, "ABLSEC019", Some("LINT0002")),
        [0u64; 0]
    );

    let path = dir.path().join("inc/add.i");
    session.open(&path, include);
    assert_eq!(found(&session, &path, "ABLSEC019", None), [1]);

    // The metaschema write shows that the security rules ran on the file.
    let allowed = dir.path().join("allowed/add.i");
    let marked = format!("{include}CREATE _User.\n");
    session.open(&allowed, &marked);
    assert_eq!(
        found(&session, &allowed, "ABLSEC019", Some("ABLSEC018")),
        [0u64; 0]
    );
}

#[test]
fn an_include_shows_a_classified_field_that_it_writes_out() {
    let includer = format!("{MARKER}{{inc/show.i}}\n");
    let include = "/* show */\nFIND FIRST t NO-LOCK.\nMESSAGE t.f.\n";
    let dir = tree(&[("inc/show.i", include), ("a.p", &includer)]);
    let mut session = Session::start(dir.path());

    let root = dir.path().join("a.p");
    session.open(&root, &includer);
    assert_eq!(
        found(&session, &root, "ABLSEC020", Some("LINT0002")),
        [0u64; 0]
    );

    let path = dir.path().join("inc/show.i");
    session.open(&path, include);
    assert_eq!(found(&session, &path, "ABLSEC020", None), [2]);
}

#[test]
fn an_allowed_file_is_silent() {
    let allowed = format!("{MARKER}{OFF}");
    let dir = tree(&[("allowed/a.p", &allowed), ("b.p", &allowed)]);
    let mut session = Session::start(dir.path());

    let path = dir.path().join("b.p");
    session.open(&path, &allowed);
    assert_eq!(found(&session, &path, "ABLSEC017", None), [1]);

    let path = dir.path().join("allowed/a.p");
    session.open(&path, &allowed);
    assert_eq!(
        found(&session, &path, "ABLSEC017", Some("LINT0002")),
        [0u64; 0]
    );
}
