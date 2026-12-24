//! `oxabl doc --json`: the API model of a workspace on standard output or in a
//! file.
//!
//! All fixtures are synthetic ABL.

use std::fs;
use std::path::Path;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

fn write(path: &Path, contents: &str) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).unwrap();
    }
    fs::write(path, contents).unwrap();
}

/// A workspace with a class, the interface it implements and an include.
fn workspace() -> TempDir {
    let dir = TempDir::new().unwrap();
    write(
        &dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"doc\"\n[workspace.sources]\ninclude_paths = [\"src\"]\n",
    );
    write(
        &dir.path().join("src/acme/Greeter.cls"),
        "CLASS acme.Greeter IMPLEMENTS acme.IGreets:\n  {acme/state.i mName}\nEND CLASS.\n",
    );
    write(
        &dir.path().join("src/acme/IGreets.cls"),
        "INTERFACE acme.IGreets:\nEND INTERFACE.\n",
    );
    write(
        &dir.path().join("src/acme/state.i"),
        "DEFINE VARIABLE {1} AS CHARACTER NO-UNDO.\n",
    );
    dir
}

/// Run `oxabl doc <args>` in `dir`; `(exit, stdout, stderr)`.
fn doc(dir: &Path, args: &[&str]) -> (Option<i32>, String, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .arg("doc")
        .args(args)
        .output()
        .unwrap();
    (
        output.status.code(),
        String::from_utf8(output.stdout).expect("stdout is UTF-8"),
        String::from_utf8_lossy(&output.stderr).to_string(),
    )
}

/// The `key` of each entry of `list` of the model in `json`.
fn keys(json: &str, list: &str, key: &str) -> Vec<String> {
    let model: Value = serde_json::from_str(json).unwrap_or_else(|e| panic!("{e}: {json}"));
    model[list]
        .as_array()
        .unwrap()
        .iter()
        .map(|item| item[key].as_str().unwrap().to_string())
        .collect()
}

#[test]
fn the_model_of_the_workspace_is_on_standard_output() {
    let dir = workspace();
    let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
    assert_eq!(exit, Some(0), "{stderr}");
    assert_eq!(
        keys(&stdout, "units", "path"),
        [
            "src/acme/Greeter.cls",
            "src/acme/IGreets.cls",
            "src/acme/state.i"
        ]
    );
    assert_eq!(keys(&stdout, "includes", "path"), ["src/acme/state.i"]);
    assert_eq!(
        keys(&stdout, "types", "name"),
        ["acme.Greeter", "acme.IGreets"]
    );
}

#[test]
fn paths_are_relative_to_the_workspace_from_any_directory() {
    let dir = workspace();
    let (exit, stdout, stderr) = doc(&dir.path().join("src/acme"), &["--json", "Greeter.cls"]);
    assert_eq!(exit, Some(0), "{stderr}");
    assert_eq!(keys(&stdout, "units", "path"), ["src/acme/Greeter.cls"]);
}

#[test]
fn out_writes_the_same_bytes_to_a_new_and_to_an_old_file() {
    let dir = workspace();
    let (_, expected, _) = doc(dir.path(), &["--json"]);
    for run in 0..2 {
        let (exit, stdout, stderr) = doc(dir.path(), &["--json", "--out", "model.json"]);
        assert_eq!(exit, Some(0), "run {run}: {stderr}");
        assert_eq!(stdout, "", "run {run}");
        let written = fs::read_to_string(dir.path().join("model.json")).unwrap();
        assert_eq!(written, expected, "run {run}");
    }
}

#[test]
fn a_directory_with_no_abl_file_is_a_usage_error() {
    let dir = TempDir::new().unwrap();
    let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
    assert_eq!(exit, Some(2), "{stderr}");
    assert_eq!(stdout, "");
    assert!(stderr.contains("no ABL files found"), "{stderr}");
}

#[test]
fn a_configuration_that_does_not_parse_is_a_configuration_error() {
    let dir = workspace();
    write(&dir.path().join("oxabl.toml"), "[workspace\n");
    let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
    assert_eq!(exit, Some(2), "{stderr}");
    assert_eq!(stdout, "");
}

#[test]
fn json_is_required() {
    let dir = workspace();
    let (exit, _, stderr) = doc(dir.path(), &[]);
    assert_eq!(exit, Some(2), "{stderr}");
    assert!(stderr.contains("--json"), "{stderr}");
}

#[test]
fn like_takes_the_fields_of_the_schema_that_the_configuration_names() {
    let dir = TempDir::new().unwrap();
    write(
        &dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"doc\"\n[workspace.schema]\nfiles = [\"db.df\"]\n",
    );
    write(
        &dir.path().join("db.df"),
        "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n",
    );
    write(
        &dir.path().join("a.p"),
        "DEFINE TEMP-TABLE ttCust LIKE Customer.\n",
    );
    let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
    assert_eq!(exit, Some(0), "{stderr}");
    let model: Value = serde_json::from_str(&stdout).unwrap();
    let item = &model["programs"][0]["data"][0];
    assert_eq!(item["table"]["fields"][0]["name"], "CustNum", "{stdout}");
    assert_eq!(item["complete"], true);
}

#[test]
fn the_schema_flag_names_the_schema() {
    let dir = TempDir::new().unwrap();
    write(
        &dir.path().join("db.df"),
        "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n",
    );
    write(
        &dir.path().join("a.p"),
        "DEFINE TEMP-TABLE ttCust LIKE Customer.\n",
    );
    let (exit, stdout, stderr) = doc(dir.path(), &["--json", "--schema", "db.df"]);
    assert_eq!(exit, Some(0), "{stderr}");
    let model: Value = serde_json::from_str(&stdout).unwrap();
    let fields = &model["programs"][0]["data"][0]["table"]["fields"];
    assert_eq!(fields[0]["name"], "CustNum", "{stdout}");
}

const HANDLER: &str = "CLASS acme.Hello INHERITS OpenEdge.Web.WebHandler:\n  \
                       METHOD OVERRIDE PROTECTED INTEGER HandleGet(INPUT r AS OpenEdge.Web.IWebRequest):\n    \
                       RETURN 0.\n  END METHOD.\nEND CLASS.\n";

fn handlers(uri: &str) -> String {
    format!(
        r#"{{"version": "2.0", "handlers": [{{"uri": "{uri}", "class": "acme.Hello", "enabled": true}}]}}"#
    )
}

/// The URI and web application of each route of the model in `json`.
fn routes(json: &str) -> Vec<(String, String)> {
    let model: Value = serde_json::from_str(json).unwrap_or_else(|e| panic!("{e}: {json}"));
    let text = |value: &Value| value.as_str().unwrap_or_default().to_string();
    let routes = model["routes"].as_array().cloned().unwrap_or_default();
    routes
        .iter()
        .map(|route| (text(&route["uri"]), text(&route["web_app"])))
        .collect()
}

/// A workspace with a WebHandler, three `.handlers` files and a PASOE instance.
fn web_workspace(table: &str) -> TempDir {
    let dir = workspace();
    let root = dir.path();
    write(
        &root.join("oxabl.toml"),
        &format!(
            "[workspace]\nname = \"doc\"\n[workspace.sources]\ninclude_paths = [\"src\"]\n\
             exclude = [\"old/**\"]\n{table}"
        ),
    );
    write(&root.join("src/acme/Hello.cls"), HANDLER);
    write(&root.join("src/web/a.handlers"), &handlers("/walked"));
    write(&root.join("old/b.handlers"), &handlers("/excluded"));
    write(&root.join("named/c.handlers"), &handlers("/named"));
    write(
        &root.join("pas/webapps/shop/WEB-INF/adapters/web/api/api.handlers"),
        &handlers("/deployed"),
    );
    write(
        &root.join("conf/openedge.properties"),
        "[pas.shop.WEB]\ntoken=do-not-copy\nhandler1=acme.Hello: /from-properties\n",
    );
    dir
}

#[test]
fn with_no_routes_table_the_walk_finds_the_handlers_files() {
    let dir = web_workspace("");
    let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
    assert_eq!(exit, Some(0), "{stderr}");
    // By path: `/web/a/walked`, `/web/api/deployed`, `/web/c/named`.
    assert_eq!(
        routes(&stdout),
        [
            ("/walked".to_string(), String::new()),
            ("/deployed".to_string(), "shop".to_string()),
            ("/named".to_string(), String::new()),
        ]
    );
}

#[test]
fn the_routes_table_names_the_files_that_are_read() {
    let dir = web_workspace(
        "[routes]\nhandlers = [\"named\"]\ninstances = [\"pas\"]\n\
         properties = [\"conf/openedge.properties\"]\n",
    );
    let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
    assert_eq!(exit, Some(0), "{stderr}");
    assert!(!stdout.contains("do-not-copy"), "{stdout}");
    assert!(!stderr.contains("do-not-copy"), "{stderr}");
    assert_eq!(
        routes(&stdout),
        [
            ("/deployed".to_string(), "shop".to_string()),
            ("/named".to_string(), String::new()),
            ("/from-properties".to_string(), "shop".to_string()),
        ]
    );
}

#[test]
fn a_named_file_that_cannot_be_read_fails_the_run() {
    for table in [
        "[routes]\nhandlers = [\"gone\"]\n",
        "[routes]\ninstances = [\"gone\"]\n",
        "[routes]\nproperties = [\"gone.properties\"]\n",
    ] {
        let dir = web_workspace(table);
        let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
        assert_eq!(exit, Some(1), "{table}: {stderr}");
        assert!(
            stderr.contains("its routes are not in the model"),
            "{stderr}"
        );
        assert!(stdout.contains("unreadable"), "{stdout}");
    }
}

#[cfg(unix)]
#[test]
fn an_instance_with_a_directory_that_cannot_be_listed_fails_the_run() {
    use std::os::unix::fs::PermissionsExt;
    for locked in ["pas/webapps", "pas/webapps/shop"] {
        let dir = web_workspace("[routes]\ninstances = [\"pas\"]\n");
        let path = dir.path().join(locked);
        let mode = |mode| {
            fs::set_permissions(&path, fs::Permissions::from_mode(mode))
                .unwrap_or_else(|e| panic!("{e}"));
        };
        mode(0o000);
        let is_locked = fs::read_dir(&path).is_err();
        let (exit, stdout, stderr) = doc(dir.path(), &["--json"]);
        mode(0o755);
        assert!(
            is_locked,
            "a directory of mode 000 is listed, so this proves nothing"
        );
        assert_eq!(exit, Some(1), "{locked}: {stderr}");
        assert!(stdout.contains("unreadable"), "{locked}: {stdout}");
    }
}

#[test]
fn a_route_file_that_is_too_large_or_not_utf8_fails_the_run() {
    let dir = web_workspace("[routes]\nhandlers = [\"bad\"]\n");
    let root = dir.path();
    let large = handlers("/large") + &" ".repeat(1 << 20);
    write(&root.join("bad/large.handlers"), &large);
    fs::write(root.join("bad/latin.handlers"), b"{\"note\": \"\xe9\"}")
        .unwrap_or_else(|e| panic!("{e}"));
    let (exit, stdout, stderr) = doc(root, &["--json"]);
    assert_eq!(exit, Some(1), "{stderr}");
    assert!(routes(&stdout).is_empty(), "{stdout}");
    for kind in ["unreadable", "not_utf8"] {
        assert!(stdout.contains(kind), "{kind}: {stdout}");
    }
}
