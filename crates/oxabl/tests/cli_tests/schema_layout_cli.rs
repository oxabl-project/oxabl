//! The databases that a project declares, through `oxabl check --json`
//! (`docs/design/multi-database.md`, "The configuration").

use std::process::Command;

use serde_json::Value;

struct Workspace {
    dir: tempfile::TempDir,
}

/// The answer of one `oxabl check --json` run.
struct Run {
    json: Value,
    stderr: String,
}

impl Run {
    /// The `SCHEMA` codes of the warnings, in the order they are printed.
    fn schema_codes(&self) -> Vec<&str> {
        self.stderr
            .lines()
            .filter_map(|line| line.split_once("warning: schema: [")?.1.split_once(']'))
            .map(|(code, _)| code)
            .collect()
    }

    /// The messages of the findings.
    fn messages(&self) -> String {
        self.json["diagnostics"].to_string()
    }
}

impl Workspace {
    fn new(config: &str, files: &[(&str, &str)]) -> Workspace {
        let workspace = Workspace {
            dir: tempfile::tempdir().unwrap(),
        };
        workspace.write(
            "oxabl.toml",
            &format!("[workspace]\nname = \"p\"\n{config}"),
        );
        for (name, text) in files {
            workspace.write(name, text);
        }
        workspace
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.dir.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn check(&self) -> Run {
        self.run(&[], false)
    }

    /// A check with multi-database mode on, which no release binary has.
    fn check_gated(&self) -> Run {
        self.run(&[], true)
    }

    fn run(&self, arguments: &[&str], gate: bool) -> Run {
        let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
        command
            .args(["check", "--json"])
            .args(arguments)
            .arg(".")
            .current_dir(self.dir.path())
            .env_remove("OXABL_TEST_MULTI_DATABASE");
        if gate {
            command.env("OXABL_TEST_MULTI_DATABASE", "1");
        }
        let output = command.output().unwrap();
        let stderr = String::from_utf8(output.stderr).unwrap();
        let json = serde_json::from_slice(&output.stdout)
            .unwrap_or_else(|error| panic!("{error}: {stderr}"));
        Run { json, stderr }
    }
}

const PROGRAM: (&str, &str) = ("a.p", "MESSAGE \"a\".\n");

fn preprocessor(keys: &str) -> String {
    format!("[workspace.preprocessor]\n{keys}\n")
}

#[test]
fn a_name_that_openedge_refuses_is_reported_and_dropped() {
    let long = "a".repeat(33);
    for name in ["a/b", "../x", "1ab", "a{b", "a}b", &long] {
        let keys = format!("databases = [\"{name}\", \"dbb\"]");
        let run = Workspace::new(&preprocessor(&keys), &[PROGRAM]).check();
        assert_eq!(run.schema_codes(), ["SCHEMA0044"], "{name}: {}", run.stderr);
        assert!(run.stderr.contains(name), "{name}: {}", run.stderr);
    }
}

#[test]
fn a_name_that_openedge_connects_gives_no_message() {
    let longest = "a".repeat(32);
    for name in ["a#b", "a$b", "Ledger", &longest] {
        let keys = format!("databases = [\"{name}\", \"dbb\"]");
        let run = Workspace::new(&preprocessor(&keys), &[PROGRAM]).check();
        assert_eq!(run.schema_codes(), [""; 0], "{name}: {}", run.stderr);
    }
}

#[test]
fn a_second_name_and_a_bad_alias_are_reported() {
    for keys in [
        "databases = [\"ledger\", \"LEDGER\"]",
        "databases = [\"ledger\"]\naliases = { Ledger = \"ledger\" }",
        "databases = [\"ledger\"]\naliases = { app = \"zz\" }",
        "aliases = { app = \"ledger\" }",
    ] {
        let run = Workspace::new(&preprocessor(keys), &[PROGRAM]).check();
        assert_eq!(run.schema_codes(), ["SCHEMA0045"], "{keys}: {}", run.stderr);
    }
}

#[test]
fn an_alias_decides_a_branch_of_the_preprocessor() {
    let program = (
        "a.p",
        "&IF CONNECTED(\"app\") &THEN\nMESSAGE inTheBranch.\n&ENDIF\n",
    );
    let without = Workspace::new(&preprocessor("databases = [\"dba\"]"), &[program]).check();
    assert!(
        !without.messages().contains("inTheBranch"),
        "{}",
        without.json
    );

    let keys = "databases = [\"dba\"]\naliases = { app = \"dba\" }";
    let with = Workspace::new(&preprocessor(keys), &[program]).check();
    assert!(with.messages().contains("inTheBranch"), "{}", with.json);
    assert_eq!(with.schema_codes(), [""; 0], "{}", with.stderr);
}

/// A dump that declares `table`. Two files that declare one table give
/// `SCHEMA0010` only when they load into one database.
fn dump(table: &str) -> String {
    format!("ADD TABLE \"{table}\"\n\nADD FIELD \"id\" OF \"{table}\" AS integer\n  ORDER 10\n")
}

/// A project whose files are `files`, each with its table, with `keys` in the
/// configuration after `[workspace.schema] files`.
fn project(files: &[(&str, &str)], schema_keys: &str, keys: &str) -> Workspace {
    let listed: Vec<String> = files
        .iter()
        .map(|(name, _)| format!("\"{name}\""))
        .collect();
    let config = format!(
        "[workspace.schema]\nfiles = [{}]\n{schema_keys}\n{keys}",
        listed.join(", ")
    );
    let workspace = Workspace::new(&config, &[PROGRAM]);
    for (name, table) in files {
        workspace.write(name, &dump(table));
    }
    workspace
}

fn two_databases() -> String {
    preprocessor("databases = [\"ledger\", \"stock\"]")
}

/// The codes of a gated check of `files`, two databases declared.
fn codes_of(files: &[(&str, &str)], schema_keys: &str) -> Vec<String> {
    let run = project(files, schema_keys, &two_databases()).check_gated();
    run.schema_codes().into_iter().map(String::from).collect()
}

const NONE: [&str; 0] = [];

#[test]
fn without_two_listed_databases_every_file_is_one_name_space() {
    for keys in [
        String::new(),
        preprocessor("databases = []"),
        preprocessor("databases = [\"ledger\"]"),
    ] {
        let files = [("ledger.df", "t"), ("stock.df", "t")];
        let run = project(&files, "", &keys).check_gated();
        assert_eq!(run.schema_codes(), ["SCHEMA0010"], "{keys}: {}", run.stderr);
    }
}

#[test]
fn files_of_two_databases_are_two_name_spaces_only_behind_the_gate() {
    let files = [("ledger.df", "t"), ("stock.df", "t")];
    let workspace = project(&files, "", &two_databases());

    let gated = workspace.check_gated();
    assert_eq!(gated.schema_codes(), NONE, "{}", gated.stderr);

    let plain = workspace.check();
    assert_eq!(plain.schema_codes(), ["SCHEMA0010"], "{}", plain.stderr);
}

#[test]
fn files_that_name_one_database_or_none_stay_one_name_space() {
    for files in [
        [("db/main.df", "t"), ("db/more.df", "t")],
        [("base.df", "t"), ("ledger.df", "t")],
        [("ledger.df", "t"), ("more/Ledger.df", "t")],
    ] {
        assert_eq!(codes_of(&files, ""), ["SCHEMA0010"], "{files:?}");
    }
}

#[test]
fn a_file_of_no_database_beside_two_databases_is_reported() {
    let files = [("ledger.df", "t"), ("stock.df", "u"), ("changes.df", "t")];
    let workspace = project(&files, "", &two_databases());

    let gated = workspace.check_gated();
    assert_eq!(
        gated.schema_codes(),
        ["SCHEMA0040", "SCHEMA0010"],
        "{}",
        gated.stderr
    );
    assert!(gated.stderr.contains("`changes.df`"), "{}", gated.stderr);

    let plain = workspace.check();
    assert_eq!(plain.schema_codes(), ["SCHEMA0010"], "{}", plain.stderr);
}

#[test]
fn a_file_stem_names_its_database_with_case_ignored() {
    let files = [("Ledger.df", "t"), ("STOCK.df", "t")];
    assert_eq!(codes_of(&files, ""), NONE);
}

#[test]
fn an_alias_names_no_file() {
    let files = [("ledger.df", "t"), ("stock.df", "u"), ("app.df", "v")];
    let keys = preprocessor("databases = [\"ledger\", \"stock\"]\naliases = { app = \"ledger\" }");
    let run = project(&files, "", &keys).check_gated();
    assert_eq!(run.schema_codes(), ["SCHEMA0040"], "{}", run.stderr);

    let entry = "database = { \"app.df\" = \"app\" }";
    let run = project(&files, entry, &keys).check_gated();
    assert_eq!(
        run.schema_codes(),
        ["SCHEMA0041", "SCHEMA0040"],
        "{}",
        run.stderr
    );
}

/// `changes.df` declares `t`, as `ledger.df` does and `stock.df` does not.
const WITH_CHANGES: [(&str, &str); 3] =
    [("ledger.df", "t"), ("stock.df", "u"), ("changes.df", "t")];

#[test]
fn an_entry_gives_a_file_its_database() {
    let ledger = "database = { \"./changes.df\" = \"LEDGER\" }";
    assert_eq!(codes_of(&WITH_CHANGES, ledger), ["SCHEMA0010"]);
    let stock = "database = { \"changes.df\" = \"stock\" }";
    assert_eq!(codes_of(&WITH_CHANGES, stock), NONE);
}

#[test]
fn an_entry_wins_over_the_stem() {
    let files = [("ledger.df", "t"), ("stock.df", "u"), ("old/stock.df", "t")];
    assert_eq!(codes_of(&files, ""), NONE);
    let entry = "database = { \"old/stock.df\" = \"ledger\" }";
    assert_eq!(codes_of(&files, entry), ["SCHEMA0010"]);
}

#[test]
fn an_entry_of_a_folder_gives_its_files_their_database() {
    let config = format!(
        "[workspace.schema]\nfiles = [\"ledger.df\", \"stock.df\", \"more\"]\n\
         database = {{ \"more\" = \"ledger\" }}\n{}",
        two_databases()
    );
    let workspace = Workspace::new(&config, &[PROGRAM]);
    workspace.write("ledger.df", &dump("t"));
    workspace.write("stock.df", &dump("u"));
    workspace.write("more/changes.df", &dump("t"));
    let run = workspace.check_gated();
    assert_eq!(run.schema_codes(), ["SCHEMA0010"], "{}", run.stderr);
}

#[test]
fn a_file_of_a_list_is_a_file_of_each_database() {
    let list = "database = { \"app.df\" = [\"ledger\", \"stock\"] }";
    // `t` of the shared file and of one database's own file is one table.
    for own in ["ledger.df", "stock.df"] {
        let files = [("app.df", "t"), (own, "t")];
        let other = if own == "ledger.df" {
            "stock.df"
        } else {
            "ledger.df"
        };
        let files = [files[0], files[1], (other, "u")];
        assert_eq!(codes_of(&files, list), ["SCHEMA0010"], "{own}");
    }
    assert_eq!(codes_of(&[("app.df", "t")], list), NONE);
}

#[test]
fn a_bad_entry_is_reported_and_the_rest_stays() {
    for entry in [
        "database = { \"gone.df\" = \"ledger\" }",
        "database = { \"changes.df\" = [\"stock\", \"zz\"] }",
        "database = { \"changes.df\" = [\"stock\", \"STOCK\"] }",
    ] {
        let codes = codes_of(&WITH_CHANGES, entry);
        // With no usable entry `changes.df` maps to no database.
        let rest: &[&str] = if entry.contains("gone") {
            &["SCHEMA0041", "SCHEMA0040", "SCHEMA0010"]
        } else {
            &["SCHEMA0041"]
        };
        assert_eq!(codes, rest, "{entry}");
    }

    let files = [("ledger.df", "t")];
    let entry = "database = { \"ledger.df\" = \"zz\" }";
    let run = project(&files, entry, "").check();
    assert_eq!(run.schema_codes(), ["SCHEMA0041"], "{}", run.stderr);
}

#[test]
fn more_databases_than_openedge_connects_are_reported_only_for_two() {
    let names: Vec<String> = (0..241).map(|n| format!("\"db{n}\"")).collect();
    let keys = preprocessor(&format!("databases = [{}]", names.join(", ")));

    let two = project(&[("db0.df", "t"), ("db1.df", "t")], "", &keys).check_gated();
    assert_eq!(
        two.schema_codes(),
        ["SCHEMA0043", "SCHEMA0010"],
        "{}",
        two.stderr
    );

    let one = project(&[("db0.df", "t"), ("db2/db0.df", "t")], "", &keys).check_gated();
    assert_eq!(one.schema_codes(), ["SCHEMA0010"], "{}", one.stderr);
}

#[test]
fn two_deltas_of_one_database_are_reported() {
    let files = [("ledger.df", "t"), ("stock.df", "u"), ("changes.df", "v")];
    let stock = "database = { \"changes.df\" = \"stock\" }";
    let one_each = format!("delta = [\"ledger.df\", \"changes.df\"]\n{stock}");
    assert_eq!(codes_of(&files, &one_each), NONE);
    let two_of_one = format!("delta = [\"stock.df\", \"changes.df\"]\n{stock}");
    assert_eq!(codes_of(&files, &two_of_one), ["SCHEMA0042"]);

    let both = "delta = [\"ledger.df\", \"changes.df\"]";
    let single = project(&files, both, "").check();
    assert_eq!(single.schema_codes(), ["SCHEMA0042"], "{}", single.stderr);
    let one = project(&files, "delta = [\"changes.df\"]", "").check();
    assert_eq!(one.schema_codes(), NONE, "{}", one.stderr);
}

#[test]
fn the_schema_flag_takes_the_layout_from_the_stems() {
    // The entries name `files`, which `--schema` replaces.
    let entry = "database = { \"other/ledger.df\" = \"stock\", \"gone.df\" = \"ledger\" }";
    let workspace = project(&[("ledger.df", "t")], entry, &two_databases());
    workspace.write("other/ledger.df", &dump("t"));
    workspace.write("other/stock.df", &dump("t"));

    // Absolute, as the entries are, so a path of an entry is a path it gives.
    let other = workspace.dir.path().join("other");
    let arguments = ["--schema", other.to_str().unwrap()];
    let gated = workspace.run(&arguments, true);
    assert_eq!(gated.schema_codes(), NONE, "{}", gated.stderr);
    let plain = workspace.run(&arguments, false);
    assert_eq!(plain.schema_codes(), ["SCHEMA0010"], "{}", plain.stderr);
}

#[test]
fn print_config_of_a_one_database_project_shows_no_new_key() {
    let workspace = project(&[("base.df", "customer")], "", "");
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["build", "--print-config", "--json", "--root", "."])
        .current_dir(workspace.dir.path())
        .output()
        .unwrap();
    let printed: Value = serde_json::from_slice(&output.stdout)
        .unwrap_or_else(|error| panic!("{error}: {}", String::from_utf8_lossy(&output.stderr)));
    let mut keys: Vec<&str> = printed["settings"]
        .as_object()
        .unwrap()
        .keys()
        .map(String::as_str)
        .filter(|key| {
            key.starts_with("workspace.schema") || key.starts_with("workspace.preprocessor")
        })
        .collect();
    keys.sort_unstable();
    assert_eq!(
        keys,
        [
            "workspace.preprocessor.batch-mode",
            "workspace.preprocessor.database-types",
            "workspace.preprocessor.databases",
            "workspace.preprocessor.opsys",
            "workspace.preprocessor.process-architecture",
            "workspace.preprocessor.proversion",
            "workspace.preprocessor.window-system",
            "workspace.schema.delta",
            "workspace.schema.files",
        ]
    );
}

// A target without its database would name both tables. A lookup key is not a
// dependency, so the dump has none.
#[test]
fn an_analysis_dump_has_the_table_of_its_database_as_target() {
    let workspace = project(
        &[("ledger.df", "account"), ("stock.df", "account")],
        "",
        &two_databases(),
    );
    workspace.write("b.p", "FIND FIRST ledger.account.\n");
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["analyze", "--format", "json", "b.p"])
        .current_dir(workspace.dir.path())
        .env("OXABL_TEST_MULTI_DATABASE", "1")
        .output()
        .unwrap();
    let dump: Value = serde_json::from_slice(&output.stdout)
        .unwrap_or_else(|error| panic!("{error}: {}", String::from_utf8_lossy(&output.stderr)));
    let edges: Vec<(&str, &str)> = dump["dependencies"]["edges"]
        .as_array()
        .unwrap()
        .iter()
        .map(|edge| {
            (
                edge["via"].as_str().unwrap(),
                edge["target"].as_str().unwrap(),
            )
        })
        .collect();
    assert_eq!(edges, [("schema_table", "ledger.account")]);
}

/// The layout of two or more databases takes distinct names: two that differ
/// only in case are one name, and the second is reported and left out.
#[test]
fn names_that_differ_only_in_case_are_one_name_in_multi_database_mode() {
    let table = "ADD TABLE \"acct\"\nADD FIELD \"k\" OF \"acct\" AS integer\n";
    let files = [
        ("Ledger.df", table),
        ("dbb.df", table),
        ("main.p", "FIND FIRST dbb.acct.\n"),
    ];
    for keys in [
        "databases = [\"Ledger\", \"ledger\", \"dbb\"]",
        "databases = [\"Ledger\", \"dbb\"]\naliases = { LEDGER = \"dbb\" }",
        "databases = [\"Ledger\", \"dbb\"]\naliases = { App = \"dbb\", app = \"Ledger\" }",
        "databases = [\"Ledger\", \"dbb\"]\naliases = { dictdb = \"dbb\", DICTDB = \"Ledger\" }",
    ] {
        let config = format!(
            "[workspace.schema]\nfiles = [\"Ledger.df\", \"dbb.df\"]\n{}",
            preprocessor(keys)
        );
        let run = Workspace::new(&config, &files).check_gated();
        assert_eq!(run.schema_codes(), ["SCHEMA0045"], "{keys}: {}", run.stderr);
    }
}
