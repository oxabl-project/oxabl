//! `oxabl explain` shows the fields each effect reads and writes and the
//! joins of each search, in the JSON (version 1, additive keys) and in the
//! text.

use std::process::Command;

use serde_json::Value;

const SCHEMA: &str = "\
ADD TABLE \"customer\"
ADD FIELD \"CustNum\" OF \"customer\" AS integer
ADD FIELD \"CustName\" OF \"customer\" AS character
ADD FIELD \"Region\" OF \"customer\" AS character
ADD INDEX \"CustNum\" ON \"customer\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING

ADD TABLE \"ordhead\"
ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer
ADD FIELD \"CustNum\" OF \"ordhead\" AS integer
ADD FIELD \"Status\" OF \"ordhead\" AS character
ADD INDEX \"OrdNum\" ON \"ordhead\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"OrdNum\" ASCENDING
ADD INDEX \"CustNum\" ON \"ordhead\"
  INDEX-FIELD \"CustNum\" ASCENDING
";

const CONFIG: &str =
    "[workspace]\nname = \"fields\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n";

const SOURCE: &str = "\
DEFINE TEMP-TABLE src LIKE customer.
FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum AND ordhead.Status = \"a\": END.
FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.
FIND FIRST customer EXCLUSIVE-LOCK.
ASSIGN customer.Region = \"n\".
BUFFER-COPY src EXCEPT CustNum TO customer.
";

fn explain(args: &[&str]) -> String {
    let tmp = tempfile::tempdir().unwrap();
    std::fs::write(tmp.path().join("schema.df"), SCHEMA).unwrap();
    std::fs::write(tmp.path().join("oxabl.toml"), CONFIG).unwrap();
    std::fs::write(tmp.path().join("main.p"), SOURCE).unwrap();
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
    String::from_utf8(output.stdout).unwrap()
}

fn strings(v: &Value) -> Vec<&str> {
    v.as_array()
        .unwrap()
        .iter()
        .map(|s| s.as_str().unwrap())
        .collect()
}

/// The direct effects of the main block.
fn effects(doc: &Value) -> &Vec<Value> {
    doc["units"][0]["effects"].as_array().unwrap()
}

#[test]
fn json_has_the_fields_and_joins_of_each_direct_effect() {
    let doc: Value = serde_json::from_str(&explain(&["main.p", "--json"])).unwrap();
    assert_eq!(doc["version"], 1);
    let e = effects(&doc);
    // The reads, in source order: customer, ordhead (WHERE), customer,
    // ordhead (OF), the FIND; then the assignment and the copy.
    assert_eq!(e[1]["operation"], "read");
    assert_eq!(strings(&e[1]["fields"]["read"]), ["CustNum", "Status"]);
    let joins = e[1]["joins"].as_array().unwrap();
    assert_eq!(joins.len(), 1);
    let j = &joins[0];
    assert_eq!(j["field"], "CustNum");
    assert_eq!(j["other_buffer"], "customer");
    assert_eq!(j["other_table"], "customer");
    assert_eq!(j["other_field"], "CustNum");
    assert_eq!(j["op"], "eq");
    assert_eq!(j["kind"], "where");
    assert_eq!(j["line"], 2);
    assert_eq!(j["conjunct"], true);
    let of = e[3]["joins"].as_array().unwrap();
    assert_eq!(of.len(), 1);
    assert_eq!(of[0]["kind"], "of");
    let assign = e.iter().find(|x| x["operation"] == "update").unwrap();
    assert_eq!(strings(&assign["fields"]["written"]), ["Region"]);
    let copy = e.iter().rfind(|x| x["operation"] == "update").unwrap();
    assert_eq!(copy["fields"]["all_written"], true);
    assert_eq!(strings(&copy["fields"]["written"]).len(), 0);
}

#[test]
fn a_transitive_effect_has_no_field_keys() {
    let doc: Value = serde_json::from_str(&explain(&["main.p", "--json"])).unwrap();
    let t = doc["units"][0]["summary"]["effects"][0]
        .as_object()
        .unwrap();
    assert!(
        !t.contains_key("fields") && !t.contains_key("joins"),
        "{t:?}"
    );
}

#[test]
fn text_has_a_fields_line_and_a_join_line_under_the_effect() {
    let text = explain(&["main.p"]);
    assert!(
        text.contains("    fields: read CustNum, Status\n"),
        "{text}"
    );
    assert!(
        text.contains("    join: CustNum eq customer.CustNum (where)\n"),
        "{text}"
    );
    assert!(
        text.contains("    join: CustNum eq customer.CustNum (of)\n"),
        "{text}"
    );
    assert!(text.contains("    fields: written Region\n"), "{text}");
    assert!(
        text.contains("    fields: written all except CustNum\n"),
        "{text}"
    );
}

#[test]
fn json_has_the_relations_of_the_file_with_the_scope_file() {
    let doc: Value = serde_json::from_str(&explain(&["main.p", "--json"])).unwrap();
    assert_eq!(doc["version"], 1);
    let relations = &doc["relations"];
    assert_eq!(relations["scope"], "file");
    assert!(relations["warnings"].as_array().unwrap().is_empty());
    let rows = relations["relations"].as_array().unwrap();
    assert_eq!(rows.len(), 1, "{rows:#?}");
    let relation = &rows[0];
    assert_eq!(
        (relation["from"].as_str(), relation["to"].as_str()),
        (Some("ordhead"), Some("customer"))
    );
    assert_eq!(relation["key"], "CustNum");
    assert_eq!(relation["state"], "inferred");
    // One unit holds an `OF` and an equality of a `WHERE` for the same fields:
    // that is one code evidence, the stronger one, and the name match.
    assert_eq!(relation["confidence"], 800);
    assert_eq!(relation["evidenceCount"], 2);
    let kinds: Vec<&str> = relation["evidence"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| e["kind"].as_str().unwrap())
        .collect();
    assert_eq!(kinds, ["of", "name-match"]);
    assert!(
        relation["evidence"][0]["path"]
            .as_str()
            .unwrap()
            .ends_with("main.p")
    );
}

#[test]
fn text_lists_the_relations_after_the_units() {
    let text = explain(&["main.p"]);
    let at = text.find("relations:\n").expect(&text);
    assert!(
        text[at..].contains(
            "  ordhead -> customer 80% inferred (CustNum = CustNum; key CustNum): of, name-match\n"
        ),
        "{text}"
    );
}

/// `oxabl explain --json` over a workspace with the given files and an include
/// path at the root.
fn explain_files(files: &[(&str, &str)], file: &str) -> Value {
    explain_schema(SCHEMA, files, file)
}

/// [`explain_files`] over the schema text `schema`.
fn explain_schema(schema: &str, files: &[(&str, &str)], file: &str) -> Value {
    let tmp = tempfile::tempdir().unwrap();
    std::fs::write(tmp.path().join("schema.df"), schema).unwrap();
    std::fs::write(
        tmp.path().join("oxabl.toml"),
        "[workspace]\nname = \"fields\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
         [workspace.schema]\nfiles = [\"schema.df\"]\n",
    )
    .unwrap();
    for (name, text) in files {
        std::fs::write(tmp.path().join(name), text).unwrap();
    }
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["explain", file, "--json"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    serde_json::from_slice(&output.stdout).unwrap()
}

#[test]
fn a_record_statement_with_an_except_list_is_one_update_effect_with_every_field_but_the_list() {
    for head in ["UPDATE", "SET", "IMPORT"] {
        let source = format!(
            "FIND FIRST customer EXCLUSIVE-LOCK.\n{head} customer EXCEPT CustNum Region.\n"
        );
        let doc = explain_files(&[("main.p", &source)], "main.p");
        let updates: Vec<&Value> = effects(&doc)
            .iter()
            .filter(|e| e["operation"] == "update")
            .collect();
        assert_eq!(updates.len(), 1, "{head}: {updates:#?}");
        assert_eq!(updates[0]["fields"]["all_written"], true, "{head}");
        assert!(
            strings(&updates[0]["fields"]["written"]).is_empty(),
            "{head}"
        );
        assert_eq!(
            strings(&updates[0]["fields"]["except"]),
            ["CustNum", "Region"],
            "{head}"
        );
    }
}

#[test]
fn a_class_with_a_base_that_is_not_read_reads_the_schema_table_and_is_unknown() {
    // NB1: the read keeps its table and its fields, and the unit says that a
    // temp-table of the unread class may stand in for it.
    let class = "CLASS C INHERITS Missing.Base:\n  METHOD PUBLIC VOID Run():\n    \
                 FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK NO-ERROR.\n  \
                 END METHOD.\nEND CLASS.\n";
    let doc = explain_files(&[("c.cls", class)], "c.cls");
    let unit = doc["units"]
        .as_array()
        .unwrap()
        .iter()
        .find(|u| u["name"] == "Run")
        .expect("Run");
    let read = &unit["effects"][0];
    assert_eq!(read["table"], "customer", "{read}");
    assert_eq!(strings(&read["fields"]["read"]), ["CustName"]);
    assert_eq!(
        strings(&unit["summary"]["partial"]),
        ["unit:unplaced-table"]
    );
}

/// The relations of `explain` are those of the file: a relation of two tables
/// that the file does not touch, and a name match of the schema, are not.
#[test]
fn the_relations_of_a_file_are_those_of_the_tables_it_touches() {
    let schema = format!(
        "{SCHEMA}\
ADD TABLE \"item\"
ADD FIELD \"ItemNum\" OF \"item\" AS integer
ADD INDEX \"ItemNum\" ON \"item\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"ItemNum\" ASCENDING

ADD TABLE \"bin\"
ADD FIELD \"BinNum\" OF \"bin\" AS integer
ADD FIELD \"ItemNum\" OF \"bin\" AS integer
ADD INDEX \"BinNum\" ON \"bin\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"BinNum\" ASCENDING
"
    );
    let pairs = |source: &str| -> Vec<(String, String)> {
        let doc = explain_schema(&schema, &[("a.p", source)], "a.p");
        doc["relations"]["relations"]
            .as_array()
            .unwrap()
            .iter()
            .map(|r| {
                (
                    r["from"].as_str().unwrap().to_string(),
                    r["to"].as_str().unwrap().to_string(),
                )
            })
            .collect()
    };
    let pair = |from: &str, to: &str| (from.to_string(), to.to_string());
    // No table: no relation.
    assert_eq!(pairs("DISPLAY \"hi\".\n"), []);
    // The relation of a table that the file reads, from either side.
    assert_eq!(
        pairs("FIND FIRST customer NO-LOCK.\n"),
        [pair("ordhead", "customer")]
    );
    assert_eq!(
        pairs("FIND FIRST ordhead NO-LOCK.\n"),
        [pair("ordhead", "customer")]
    );
    assert_eq!(pairs("FIND FIRST bin NO-LOCK.\n"), [pair("bin", "item")]);
    // The text has no `relations:` block for a file that touches no table.
    let tmp = tempfile::tempdir().unwrap();
    std::fs::write(tmp.path().join("schema.df"), &schema).unwrap();
    std::fs::write(tmp.path().join("oxabl.toml"), CONFIG).unwrap();
    std::fs::write(tmp.path().join("a.p"), "DISPLAY \"hi\".\n").unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["explain", "a.p"])
        .output()
        .unwrap();
    let text = String::from_utf8(output.stdout).unwrap();
    assert!(!text.contains("relations:"), "{text}");
}
