//! A compile key holds only the schema its unit can name, so a change of another
//! table compiles nothing of the unit. Every doubt holds the whole schema. The
//! worker is the fake AVM.

use std::collections::BTreeMap;

use crate::common;

use common::built::{Built, unit};
use serde_json::{Value, json};

/// A unit that names no table and no sequence.
const PLAIN: &str = "src/plain.p";
const CUSTOMER: &str = "src/customer.p";
const ORDER: &str = "src/order.p";
const DF: &str = "[workspace.schema]\nfiles = [\"schema/ledger.df\"]";

/// The schema of the database `ledger`, as the worker reports it and as the
/// `.df` file describes it.
#[derive(Default)]
struct Schema {
    /// The fields of each table, with a label for each.
    tables: BTreeMap<&'static str, BTreeMap<&'static str, &'static str>>,
    /// The increment of each sequence.
    sequences: BTreeMap<&'static str, u32>,
    /// Attributes of each field of a table that the worker reports and no
    /// `.df` file holds.
    reported: BTreeMap<&'static str, &'static str>,
    /// Not empty: the r-code is binary and holds this text, which no key does.
    salt: &'static str,
}

impl Schema {
    fn start() -> Schema {
        let mut schema = Schema::default();
        schema.field("customer", "custname");
        schema.field("orders", "total");
        schema.sequences.insert("nextcust", 1);
        schema
    }

    fn field(&mut self, table: &'static str, field: &'static str) {
        self.tables.entry(table).or_default().insert(field, "one");
    }

    fn label(&mut self, table: &str, label: &'static str) {
        let fields = self.tables.get_mut(table).expect("a table");
        fields.values_mut().for_each(|old| *old = label);
    }

    fn df(&self) -> String {
        let mut df = String::new();
        for (table, fields) in &self.tables {
            df.push_str(&format!("ADD TABLE \"{table}\"\n\n"));
            for (field, label) in fields {
                df.push_str(&format!(
                    "ADD FIELD \"{field}\" OF \"{table}\" AS character\n  LABEL \"{label}\"\n\n"
                ));
            }
        }
        for (sequence, increment) in &self.sequences {
            df.push_str(&format!(
                "ADD SEQUENCE \"{sequence}\"\n  INITIAL 1\n  INCREMENT {increment}\n\n"
            ));
        }
        df
    }

    fn records(&self) -> Vec<Vec<String>> {
        let mut records = vec![vec!["db".to_string(), "_db-type=PROGRESS".to_string()]];
        for (table, fields) in &self.tables {
            records.push(vec!["table".into(), table.to_string(), "_crc=1".into()]);
            for (field, label) in fields {
                let mut record = vec![
                    "field".into(),
                    table.to_string(),
                    field.to_string(),
                    "_data-type=character".into(),
                    format!("_label={label}"),
                ];
                record.extend(self.reported.get(table).map(|text| text.to_string()));
                records.push(record);
            }
        }
        for (sequence, increment) in &self.sequences {
            records.push(vec![
                "sequence".into(),
                sequence.to_string(),
                format!("_seq-incr={increment}"),
            ]);
        }
        records
    }

    fn database(&self) -> Value {
        json!({ "ldb": "ledger", "schema": self.records() })
    }

    /// Writes the `.df` file and what the worker reports.
    fn apply(&self, workspace: &Built) {
        self.apply_with(workspace, json!({}), &[]);
    }

    /// Like [`Schema::apply`], with other facts of the session and further
    /// databases.
    fn apply_with(&self, workspace: &Built, facts: Value, others: &[Value]) {
        workspace.write("schema/ledger.df", &self.df());
        let mut databases = vec![self.database()];
        databases.extend_from_slice(others);
        let mut environment = json!({ "env": facts, "databases": databases });
        if !self.salt.is_empty() {
            environment["rcode"] = json!("binary");
            environment["rcode_salt"] = json!(self.salt);
        }
        workspace.set_environment(&environment);
    }
}

/// A workspace with `schema` and `units`, not built yet. No cache serves a
/// unit and no sample compiles one, so each compile is one of a key.
fn workspace(extra: &str, units: &[(&str, &str)]) -> Built {
    let workspace = Built::with(
        "include_paths = [\"src\"]",
        &format!("[build.cache]\nenabled = false\n\n[build.verify]\nsample = 0\n\n{extra}"),
    );
    workspace.env("OXABL_CACHE_MODE", Some("developer"));
    workspace.write(PLAIN, "MESSAGE \"plain\".\n");
    for (path, text) in units {
        workspace.write(path, text);
    }
    workspace
}

const UNITS: [(&str, &str); 2] = [
    (
        CUSTOMER,
        "FOR EACH customer NO-LOCK:\n    DISPLAY customer.custname CURRENT-VALUE(nextcust).\nEND.\n",
    ),
    (
        ORDER,
        "FOR EACH orders NO-LOCK:\n    DISPLAY orders.total.\nEND.\n",
    ),
];

/// The units the next build compiles, sorted, as the paths below `src/`.
fn compiled(workspace: &Built) -> Vec<String> {
    workspace.clear_log();
    workspace.build().succeeded();
    let mut compiled = workspace.compiled();
    compiled.sort();
    compiled
}

fn built() -> (Built, Schema) {
    let workspace = workspace(DF, &UNITS);
    let schema = Schema::start();
    schema.apply(&workspace);
    workspace.build().succeeded();
    let plan = workspace.plan();
    assert_eq!(plan.get("schema_key_reason"), None, "{plan}");
    (workspace, schema)
}

const NOTHING: [&str; 0] = [];

#[test]
fn a_new_table_compiles_nothing_and_a_changed_table_compiles_its_users() {
    let (workspace, mut schema) = built();

    schema.field("history", "stamp");
    schema.apply(&workspace);
    let plan = workspace.plan();
    for path in [PLAIN, CUSTOMER, ORDER] {
        assert_eq!(unit(&plan, path)["action"], "up-to-date", "{plan}");
    }
    assert_eq!(compiled(&workspace), NOTHING);

    schema.label("customer", "two");
    schema.apply(&workspace);
    let plan = workspace.plan();
    assert_eq!(
        Built::reasons(&plan, CUSTOMER),
        ["environment-changed"],
        "{plan}"
    );
    assert!(plan.to_string().contains("schema: ledger"), "{plan}");
    assert_eq!(compiled(&workspace), ["customer.p"]);

    // A second generation, from results that two builds made.
    schema.label("orders", "two");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["order.p"]);
    assert_eq!(compiled(&workspace), NOTHING);
}

#[test]
fn a_unit_whose_part_did_not_change_names_no_schema() {
    let (workspace, mut schema) = built();

    schema.field("history", "stamp");
    schema.apply(&workspace);
    workspace.write(PLAIN, "MESSAGE \"edited\".\n");
    let plan = workspace.plan();

    assert_eq!(Built::reasons(&plan, PLAIN), ["source-changed"], "{plan}");
}

#[test]
fn a_dropped_table_compiles_its_users_alone() {
    let (workspace, mut schema) = built();
    schema.field("history", "stamp");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), NOTHING);

    schema.tables.remove("history");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), NOTHING);

    schema.tables.remove("orders");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["order.p"]);
}

#[test]
fn a_sequence_compiles_the_units_that_name_it() {
    let (workspace, mut schema) = built();

    schema.sequences.insert("nextorder", 1);
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), NOTHING);

    schema.sequences.insert("nextcust", 2);
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["customer.p"]);
}

#[test]
fn a_new_name_that_a_word_abbreviates_or_shares_compiles_the_unit() {
    let workspace = workspace(
        DF,
        &[
            ("src/short.p", "FOR EACH cust NO-LOCK:\nEND.\n"),
            ("src/field.p", "DISPLAY total.\n"),
        ],
    );
    let mut schema = Schema::start();
    schema.apply(&workspace);
    workspace.build().succeeded();

    // `cust` was `customer` alone.
    schema.field("custody", "stamp");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["short.p"]);

    // `total` was a field of `orders` alone.
    schema.field("history", "total");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["field.p"]);
}

#[test]
fn a_name_that_a_reference_completes_compiles_for_each_name_that_holds_it() {
    let workspace = workspace(
        DF,
        &[(
            "src/joined.p",
            "&SCOPED-DEFINE x omer\nFOR EACH cust{&x}:\nEND.\n",
        )],
    );
    let mut schema = Schema::start();
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.field("history", "stamp");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), NOTHING);

    schema.field("oldcustomer", "stamp");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["joined.p"]);
}

#[test]
fn an_include_counts_with_the_unit_that_includes_it() {
    let workspace = workspace(
        DF,
        &[
            ("src/read.i", "FIND FIRST orders NO-LOCK NO-ERROR.\n"),
            ("src/reader.p", "{read.i}\n"),
        ],
    );
    let mut schema = Schema::start();
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.label("orders", "two");
    schema.apply(&workspace);

    assert_eq!(compiled(&workspace), ["reader.p"]);
}

#[test]
fn a_user_of_a_class_by_signature_takes_the_tables_of_the_signature() {
    let class = "CLASS pkg.Foo:\n    DEFINE PUBLIC TEMP-TABLE tt LIKE orders.\n    \
                 METHOD PUBLIC VOID Say():\n        FIND FIRST customer NO-ERROR.\n    \
                 END METHOD.\nEND CLASS.\n";
    let workspace = workspace(
        DF,
        &[
            ("src/pkg/Foo.cls", class),
            (
                "src/use.p",
                "DEFINE VARIABLE hdl AS pkg.Foo NO-UNDO.\nhdl = NEW pkg.Foo().\n",
            ),
        ],
    );
    let mut schema = Schema::start();
    schema.apply(&workspace);
    workspace.build().succeeded();

    // The body alone names `customer`.
    schema.label("customer", "two");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["pkg/Foo.cls"]);

    schema.label("orders", "two");
    schema.apply(&workspace);
    assert_eq!(compiled(&workspace), ["pkg/Foo.cls", "use.p"]);
}

#[test]
fn a_signature_brings_its_tables_when_the_signature_text_stays() {
    let class = "CLASS pkg.Foo:\n    DEFINE PUBLIC TEMP-TABLE tt LIKE orders.\nEND CLASS.\n";
    let user = "DEFINE VARIABLE hdl AS pkg.Foo NO-UNDO.\nhdl = NEW pkg.Foo().\n";
    let workspace = workspace(DF, &[("src/pkg/Foo.cls", class), ("src/use.p", user)]);
    let mut schema = Schema::start();
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.reported.insert("orders", "_help=two");
    schema.apply(&workspace);

    assert_eq!(compiled(&workspace), ["pkg/Foo.cls", "use.p"]);
}

#[test]
fn an_expression_brings_the_tables_that_it_names() {
    let workspace = workspace(DF, &UNITS);
    let mut schema = Schema::start();
    schema
        .reported
        .insert("orders", "_valexp=CAN-FIND(FIRST customer)");
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.label("customer", "two");
    schema.apply(&workspace);

    assert_eq!(compiled(&workspace), ["customer.p", "order.p"]);
}

#[test]
fn a_table_whose_expression_has_a_reference_holds_the_whole_schema() {
    let workspace = workspace(DF, &UNITS);
    let mut schema = Schema::start();
    schema.reported.insert("orders", "_valexp=total <> {&x}");
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.field("history", "stamp");
    schema.apply(&workspace);

    assert_eq!(compiled(&workspace), ["order.p"]);
}

/// Builds, adds a table that no unit names, and gives the units that the next
/// build compiles with the reason the plan shows for the whole schema.
fn after_an_unused_table(
    workspace: &Built,
    facts: Value,
    others: &[Value],
) -> (Vec<String>, Option<String>) {
    let mut schema = Schema::start();
    schema.apply_with(workspace, facts.clone(), others);
    workspace.build().succeeded();
    schema.field("history", "stamp");
    schema.apply_with(workspace, facts, others);
    let plan = workspace.plan();
    let reason = plan["schema_key_reason"].as_str().map(str::to_string);
    (compiled(workspace), reason)
}

const ALL: [&str; 3] = ["customer.p", "order.p", "plain.p"];

#[test]
fn the_setting_whole_holds_the_whole_schema() {
    let workspace = workspace(DF, &UNITS);
    workspace.build_keys("schema_key = \"whole\"");

    let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &[]);

    assert_eq!(compiled, ALL);
    assert_eq!(reason, None, "the project chose this");
}

#[test]
fn an_environment_with_no_proof_holds_the_whole_schema_and_says_why() {
    let version = "OpenEdge Release 12.8.8 as of Mon Jan  1 00:00:00 EST 2026";
    for (facts, line, why) in [
        (json!({ "dlc_version": version }), None, "proven only on"),
        (json!({ "binary_format": "" }), None, "proven only on"),
        (
            json!({ "opsys": "WIN32" }),
            Some("opsys = \"WIN32\""),
            "proven only on",
        ),
        (json!({ "cpinternal": "1251" }), None, "-cpinternal is 1251"),
        (json!({ "cpstream": "1251" }), None, "-cpstream is 1251"),
    ] {
        let workspace = workspace(DF, &UNITS);
        if let Some(line) = line {
            workspace.preprocessor(line);
        }

        let (compiled, reason) = after_an_unused_table(&workspace, facts.clone(), &[]);

        assert_eq!(compiled, ALL, "{facts}");
        let reason = reason.unwrap_or_default();
        assert!(reason.contains(why), "{facts}: {reason}");
    }
}

#[test]
fn a_database_that_no_file_describes_holds_the_whole_schema() {
    let other = json!({ "ldb": "stock", "schema": [["db", "_db-type=PROGRESS"]] });
    let both = "databases = [\"ledger\", \"stock\"]";
    for (extra, lines, others) in [
        ("", "databases = [\"ledger\"]", vec![]),
        (DF, both, vec![other]),
    ] {
        let workspace = workspace(extra, &UNITS);
        workspace.preprocessor(lines);

        let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &others);

        assert_eq!(compiled, ALL, "{extra}");
        let reason = reason.unwrap_or_default();
        assert!(reason.contains("describes the database"), "{reason}");
    }
}

#[test]
fn a_database_of_another_type_holds_the_whole_schema() {
    let other = json!({
        "ldb": "stock", "dbtype": "ORACLE", "schema": [["db", "_db-type=ORACLE"]],
    });
    let files = "[workspace.schema]\nfiles = [\"schema/ledger.df\", \"schema/stock.df\"]";
    let workspace = workspace(files, &UNITS);
    workspace.write("schema/stock.df", "ADD TABLE \"bin\"\n\n");
    workspace.preprocessor("database-types = { stock = \"ORACLE\" }");

    let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &[other]);

    assert_eq!(compiled, ALL);
    let reason = reason.unwrap_or_default();
    assert!(reason.contains("is ORACLE"), "{reason}");
}

#[test]
fn a_schema_file_that_does_not_load_whole_holds_the_whole_schema() {
    let files = "[workspace.schema]\nfiles = [\"schema/ledger.df\", \"schema/more.df\"]";
    let workspace = workspace(files, &UNITS);
    workspace.databases(&["ledger"]);
    workspace.write("schema/more.df", "DROP FIELD \"x\" OF \"nosuch\"\n");

    let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &[]);

    assert_eq!(compiled, ALL);
    let reason = reason.unwrap_or_default();
    assert!(reason.contains("SCHEMA0020"), "{reason}");
}

#[test]
fn a_database_with_no_file_beside_two_with_one_holds_the_whole_schema() {
    let others = ["stock", "audit"]
        .map(|ldb| json!({ "ldb": ldb, "schema": [["db", "_db-type=PROGRESS"]] }));
    let files = "[workspace.schema]\nfiles = [\"schema/ledger.df\", \"schema/stock.df\"]";
    let workspace = workspace(files, &UNITS);
    workspace.write("schema/stock.df", "ADD TABLE \"bin\"\n\n");
    workspace.preprocessor("databases = [\"ledger\", \"stock\", \"audit\"]");

    let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &others);

    assert_eq!(compiled, ALL);
    let reason = reason.unwrap_or_default();
    assert!(reason.contains("the database audit"), "{reason}");
}

#[test]
fn a_schema_file_that_is_not_there_holds_the_whole_schema() {
    let files = "[workspace.schema]\nfiles = [\"schema/ledger.df\", \"schema/gone.df\"]";
    let workspace = workspace(files, &UNITS);
    workspace.databases(&["ledger"]);

    let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &[]);

    assert_eq!(compiled, ALL);
    let reason = reason.unwrap_or_default();
    assert!(reason.contains("gone.df"), "{reason}");
}

/// The files of the only database can have any name, and one can declare a table
/// again.
#[test]
fn files_of_other_names_and_a_second_declaration_keep_the_part() {
    let files = "[workspace.schema]\nfiles = [\"schema/one.df\", \"schema/two.df\"]";
    let workspace = workspace(files, &UNITS);
    workspace.databases(&["ledger"]);
    let mut schema = Schema::start();
    let apply = |schema: &Schema| {
        workspace.write("schema/one.df", &schema.df());
        workspace.write("schema/two.df", &schema.df());
        schema.apply(&workspace);
    };
    apply(&schema);
    workspace.build().succeeded();
    schema.field("history", "stamp");
    apply(&schema);

    assert_eq!(workspace.plan().get("schema_key_reason"), None);
    assert_eq!(compiled(&workspace), NOTHING);
}

#[test]
fn a_name_that_is_not_ascii_holds_the_whole_schema() {
    let workspace = workspace(DF, &UNITS);
    let mut schema = Schema::start();
    schema.field("k\u{fc}nde", "stamp");
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.field("history", "stamp");
    schema.apply(&workspace);

    let plan = workspace.plan();
    let reason = plan["schema_key_reason"].as_str().unwrap_or_default();
    assert!(reason.contains("not ASCII"), "{plan}");
    assert_eq!(compiled(&workspace), ALL);
}

#[test]
fn a_unit_whose_text_bounds_no_name_holds_the_whole_schema() {
    let joined = "&SCOPED-DEFINE a cust\n&SCOPED-DEFINE b omer\nFOR EACH {&a}{&b}:\nEND.\n";
    let workspace = workspace(DF, &[("src/joined.p", joined)]);

    let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &[]);

    assert_eq!(compiled, ["joined.p"], "the other unit has a part");
    assert_eq!(reason, None);
}

#[test]
fn a_unit_with_an_observed_closure_holds_the_whole_schema() {
    // Text that oxabl cannot parse: the key is of what the compiler read.
    let workspace = workspace(DF, &[("src/odd.p", "§ ¤ 0x9f ((( %%% .\n")]);
    let mut schema = Schema::start();
    schema.apply(&workspace);
    std::thread::sleep(std::time::Duration::from_millis(2_200));
    workspace.build().succeeded();
    workspace.build().succeeded();
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/odd.p")["closure"], "observed", "{plan}");

    schema.field("history", "stamp");
    schema.apply(&workspace);

    assert_eq!(compiled(&workspace), ["odd.p"]);
}

#[test]
fn a_user_of_a_class_of_an_external_package_holds_the_whole_schema() {
    let extra = format!(
        "[build.libraries]\nacme = \"libs/acme.pl\"\n[build.external_packages]\n\
         \"Acme.Util.\" = [\"$LIB:acme\"]\n\n{DF}"
    );
    let workspace = workspace(
        &extra,
        &[(
            "src/external.p",
            "DEFINE VARIABLE o AS acme.util.x NO-UNDO.\no = NEW acme.util.x().\n",
        )],
    );
    workspace.reconfigure(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        &format!("[build.cache]\nenabled = false\n\n[build.verify]\nsample = 0\n\n{extra}"),
    );
    workspace.write("libs/acme.pl", "acme bytes");

    let (compiled, reason) = after_an_unused_table(&workspace, json!({}), &[]);

    assert_eq!(compiled, ["external.p"]);
    assert_eq!(reason, None);
}

/// Turns the sample check on, at the rate of `sample`.
fn sampled(workspace: &Built, sample: &str) {
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        &format!("[build.cache]\nenabled = false\n\n[build.verify]\nsample = {sample}\n\n{DF}"),
    );
}

/// The exit code, the report and the standard error of one build.
fn report(workspace: &Built) -> (i32, Value, String) {
    workspace.clear_log();
    let run = workspace.build_with(&["--json"]);
    let report = serde_json::from_str(&run.stdout)
        .unwrap_or_else(|e| panic!("{e}:\n{}\n{}", run.stdout, run.stderr));
    (run.code, report, run.stderr)
}

#[test]
fn a_build_checks_a_sample_of_the_units_that_a_schema_change_kept_once() {
    let workspace = workspace(DF, &UNITS);
    sampled(&workspace, "1.0");
    let mut schema = Schema::start();
    schema.salt = "salt";
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.field("history", "stamp");
    schema.apply(&workspace);
    let plan = workspace.plan();
    assert_eq!(unit(&plan, ORDER)["action"], "up-to-date", "{plan}");
    let all = workspace.build_with(&["--plan", "--probe", "--all"]);
    for part in [
        "same part of the schema",
        "(3 with the same part of a changed schema)",
    ] {
        assert!(all.stdout.contains(part), "{}{}", all.stdout, all.stderr);
    }

    let (code, built, stderr) = report(&workspace);
    assert_eq!(code, 0, "{built}{stderr}");
    assert_eq!(
        built["sample"],
        json!({ "candidates": 3, "compared": 3, "different": null, "not_comparable": [] }),
        "{built}{stderr}"
    );

    let (_, built, _) = report(&workspace);
    assert_eq!(built["sample"], Value::Null, "{built}");
    assert_eq!(workspace.compiled(), NOTHING);
    // The result has the record of the new schema, so only the edit counts.
    workspace.write(PLAIN, "MESSAGE \"edited\".\n");
    let plan = workspace.plan();
    assert_eq!(Built::reasons(&plan, PLAIN), ["source-changed"], "{plan}");
}

/// The salt stands for whatever a schema key could miss.
#[test]
fn a_difference_compiles_every_unit_that_a_schema_change_kept() {
    let workspace = workspace(DF, &UNITS);
    workspace.env("OXABL_CACHE_MODE", Some("ci"));
    sampled(&workspace, "0.02");
    let mut schema = Schema::start();
    schema.salt = "first salt";
    schema.apply(&workspace);
    workspace.build().succeeded();

    schema.salt = "second salt";
    schema.field("history", "stamp");
    schema.apply(&workspace);
    let (code, built, stderr) = report(&workspace);

    assert_eq!(code, 1, "a ci build fails: {built}{stderr}");
    let sample = &built["sample"];
    assert_eq!(sample["candidates"], 3, "{built}{stderr}");
    assert_eq!(sample["different"]["schema"], true, "{built}{stderr}");
    let path = sample["different"]["path"].as_str().unwrap_or_default();
    let error = format!("error[schema-key-mismatch]: {path}: ");
    assert!(stderr.contains(&error), "{stderr}");
    assert!(
        stderr.contains("[build].schema_key = \"whole\""),
        "{stderr}"
    );
    for path in [PLAIN, CUSTOMER, ORDER] {
        assert_eq!(unit(&built, path)["source"], "compiled", "{built}");
    }
    let (_, built, stderr) = report(&workspace);
    assert_eq!(built["sample"], Value::Null, "{built}{stderr}");
    assert_eq!(workspace.compiled(), NOTHING);
}

#[test]
fn units_kept_by_a_signature_and_by_the_schema_each_get_a_sample() {
    let class = |body: &str| {
        format!(
            "CLASS pkg.Foo:\n    METHOD PUBLIC VOID Say():\n        {body}\n    END METHOD.\nEND CLASS.\n"
        )
    };
    let workspace = workspace(DF, &[]);
    workspace.write("src/pkg/Foo.cls", &class("MESSAGE \"one\"."));
    workspace.write(
        "src/use.p",
        "DEFINE VARIABLE hdl AS pkg.Foo NO-UNDO.\nhdl = NEW pkg.Foo().\n",
    );
    sampled(&workspace, "0.02");
    let mut schema = Schema::start();
    schema.salt = "salt";
    schema.apply(&workspace);
    workspace.build().succeeded();

    workspace.write("src/pkg/Foo.cls", &class("MESSAGE \"two\"."));
    schema.field("history", "stamp");
    schema.apply(&workspace);
    let (code, built, stderr) = report(&workspace);

    assert_eq!(code, 0, "{built}{stderr}");
    assert_eq!(built["sample"]["candidates"], 2, "{built}{stderr}");
    assert_eq!(built["sample"]["compared"], 2, "{built}{stderr}");
}
