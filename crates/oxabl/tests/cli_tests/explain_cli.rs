use std::path::Path;
use std::process::Command;

fn fixture() -> tempfile::TempDir {
    let tmp = tempfile::tempdir().unwrap();
    let fixtures = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/explain");
    for name in ["main.p", "read.p", "defs.i", "schema.df"] {
        std::fs::copy(fixtures.join(name), tmp.path().join(name)).unwrap();
    }
    std::fs::write(tmp.path().join("oxabl.toml"), "[workspace]\nname = \"fixture\"\n[workspace.sources]\ninclude_paths = [\".\"]\n[workspace.schema]\nfiles = [\"schema.df\"]\n").unwrap();
    tmp
}

fn snapshot(name: &str, args: &[&str]) {
    let tmp = fixture();
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .arg("explain")
        .args(args)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let actual = String::from_utf8(output.stdout)
        .unwrap()
        .replace(tmp.path().to_str().unwrap(), "<root>");
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/explain")
        .join(name);
    if std::env::var_os("OXABL_UPDATE_SNAPSHOTS").is_some() {
        std::fs::write(&path, &actual).unwrap();
    }
    assert_eq!(actual, std::fs::read_to_string(path).unwrap());
}

#[test]
fn text_and_json_snapshots() {
    snapshot("main.txt", &["main.p"]);
    snapshot("main.json", &["main.p", "--json"]);
    snapshot("scan.txt", &["main.p:5"]);
    snapshot("root.txt", &["main.p:2"]);
}

#[test]
fn bad_line_and_unreadable_file_fail() {
    let tmp = fixture();
    for file in ["main.p:0", "main.p:99999", "absent.p"] {
        let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(tmp.path())
            .args(["explain", file])
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(2));
    }
}

#[test]
fn recovered_parse_has_a_partial_summary() {
    let tmp = fixture();
    std::fs::write(tmp.path().join("broken.p"), "DEFINE VARIABLE broken AS .").unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["explain", "broken.p", "--json"])
        .output()
        .unwrap();
    assert!(output.status.success());
    let value: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(value["version"], 1);
    assert_eq!(value["units"][0]["summary"]["complete"], false);
    assert!(
        value["units"][0]["summary"]["partial"]
            .as_array()
            .unwrap()
            .iter()
            .any(|r| r == "unit:recovered-parse")
    );
}

#[test]
fn line_selector_accepts_indented_unit_headers() {
    let tmp = fixture();
    std::fs::write(
        tmp.path().join("indented.p"),
        "MESSAGE \"hi\".\n    PROCEDURE inner:\n    END PROCEDURE.\n",
    )
    .unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["explain", "indented.p:2", "--json"])
        .output()
        .unwrap();
    assert!(output.status.success());
    let value: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(value["units"].as_array().unwrap().len(), 1);
    assert_eq!(value["units"][0]["name"], "inner");
}

#[test]
fn an_include_file_read_alone_does_not_name_an_index_for_a_bare_word() {
    let tmp = fixture();
    let text = "FOR EACH lobt WHERE c = \"x\" NO-LOCK: END.\n";
    std::fs::write(
        tmp.path().join("lobt.df"),
        "ADD TABLE \"lobt\"\nADD FIELD \"c\" OF \"lobt\" AS character\nADD INDEX \"k\" ON \"lobt\"\n  UNIQUE\n  PRIMARY\n  INDEX-FIELD \"c\" ASCENDING\n",
    )
    .unwrap();
    std::fs::write(
        tmp.path().join("oxabl.toml"),
        "[workspace]\nname = \"fixture\"\n[workspace.schema]\nfiles = [\"lobt.df\"]\n",
    )
    .unwrap();
    let explain = |file: &str| {
        std::fs::write(tmp.path().join(file), text).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(tmp.path())
            .args(["explain", file])
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8(output.stdout).unwrap()
    };
    // A bare word may be a name that the including file declares.
    let fragment = explain("f.i");
    assert!(fragment.contains("unknown:unresolved-name"), "{fragment}");
    assert!(!fragment.contains("index=k"), "{fragment}");
    // The same text as a program names the index.
    let unit = explain("f.p");
    assert!(unit.contains("index=k"), "{unit}");
}

#[test]
fn one_assign_is_one_update_per_buffer() {
    let tmp = fixture();
    std::fs::write(
        tmp.path().join("schema.df"),
        "ADD TABLE \"Customer\"
ADD FIELD \"CustNum\" OF \"Customer\" AS integer
ADD FIELD \"Name\" OF \"Customer\" AS character
",
    )
    .unwrap();
    std::fs::write(
        tmp.path().join("assign.p"),
        "DEFINE BUFFER bOne FOR Customer.
DEFINE BUFFER bTwo FOR Customer.
DO TRANSACTION:
    CREATE bOne.
    ASSIGN bOne.CustNum = 1
           bOne.Name    = \"a\"
           bTwo.Name    = \"b\"
           bOne.CustNum = 2.
    IF bOne.CustNum = 1 THEN ASSIGN bOne.Name = \"c\". ELSE ASSIGN bOne.CustNum = 3.
    bOne.Name = \"d\".
END.
",
    )
    .unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["explain", "assign.p", "--json"])
        .output()
        .unwrap();
    assert!(output.status.success());
    let value: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let updates: Vec<(u64, Vec<&str>)> = value["units"][0]["effects"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|effect| effect["operation"] == "update")
        .map(|effect| {
            let written = effect["fields"]["written"].as_array().unwrap();
            (
                effect["line"].as_u64().unwrap(),
                written.iter().map(|f| f.as_str().unwrap()).collect(),
            )
        })
        .collect();
    assert_eq!(
        updates,
        [
            (5, vec!["CustNum", "Name"]),
            (7, vec!["Name"]),
            (9, vec!["Name"]),
            (9, vec!["CustNum"]),
            (10, vec!["Name"]),
        ]
    );
}

#[test]
fn a_search_in_a_loop_says_what_its_key_depends_on() {
    let tmp = fixture();
    std::fs::write(
        tmp.path().join("schema.df"),
        "ADD TABLE \"Customer\"
ADD FIELD \"CustNum\" OF \"Customer\" AS integer

ADD TABLE \"Order\"
ADD FIELD \"CustNum\" OF \"Order\" AS integer
",
    )
    .unwrap();
    std::fs::write(
        tmp.path().join("loop.p"),
        "DEFINE BUFFER bCust FOR Customer.
FOR EACH Order NO-LOCK:
    FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
    FIND bCust WHERE bCust.CustNum = 1 NO-LOCK NO-ERROR.
END.
",
    )
    .unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["explain", "loop.p", "--json"])
        .output()
        .unwrap();
    assert!(output.status.success());
    let value: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let keys: Vec<serde_json::Value> = value["units"][0]["effects"]
        .as_array()
        .unwrap()
        .iter()
        .map(|effect| effect["loop_key"].clone())
        .collect();
    assert_eq!(
        keys,
        [
            serde_json::Value::Null,
            serde_json::json!({"kind": "row", "on": ["Order.CustNum"]}),
            serde_json::json!({"kind": "invariant"}),
        ]
    );
}
