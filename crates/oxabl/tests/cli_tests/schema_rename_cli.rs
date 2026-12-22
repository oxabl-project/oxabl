//! `oxabl rename` of a database table or field through the built binary
//! (`docs/design/rename.md`, "Database tables and fields"): from a name in a
//! `.df` file and from a use in code, the files it writes, what it prints on
//! stderr (how the `.df` changed, and the places that can name the object at run
//! time and that it did not change), and that a refusal writes nothing.
//!
//! All fixtures are synthetic.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
const DELTA_CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\", \"db/delta.df\"]\ndelta = \"db/delta.df\"\n";

const SHOP: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  LABEL \"Name\"\n  ORDER 20\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n.\nPSC\ncpstream=UTF-8\n.\n0000000100\n";
const DELTA: &str = "\n.\nPSC\ncpstream=UTF-8\n.\n0000000000\n";
const READS: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n\
    DISPLAY customer.CustNa.\n";
const DYNAMIC: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nFIND FIRST customer NO-LOCK.\n\
    h = BUFFER customer:HANDLE.\nDISPLAY h:BUFFER-FIELD(\"CustName\"):BUFFER-VALUE.\n";
const COPY: &str = "DEFINE TEMP-TABLE tt LIKE customer.\nFIND FIRST customer NO-LOCK.\n\
    CREATE tt.\nBUFFER-COPY customer TO tt.\n";

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

fn project(config: &str, files: &[(&str, &str)]) -> (TempDir, PathBuf) {
    let dir = TempDir::new().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    fs::write(root.join("oxabl.toml"), config).unwrap();
    for (name, text) in files {
        let path = root.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    (dir, root)
}

fn rename(root: &Path, place: &str, new_name: &str, extra: &[&str]) -> Output {
    oxabl()
        .args(["rename", place, new_name])
        .args(extra)
        .current_dir(root)
        .output()
        .unwrap()
}

fn stderr(out: &Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

fn read(root: &Path, name: &str) -> String {
    fs::read_to_string(root.join(name)).unwrap()
}

/// `FILE:LINE:COLUMN` of the `n`th `needle` of `text`, one character in.
fn place(file: &str, text: &str, needle: &str, n: usize) -> String {
    let at = text.match_indices(needle).nth(n).unwrap().0 + 1;
    let line = text[..at].matches('\n').count() + 1;
    let column = text[..at].rsplit('\n').next().unwrap().chars().count() + 1;
    format!("{file}:{line}:{column}")
}

#[test]
fn the_count_of_dynamic_places_is_whole_past_a_thousand() {
    const DYNAMIC_BUFFER: &str = "DEFINE VARIABLE hb AS HANDLE NO-UNDO.\n\
        DEFINE VARIABLE cname AS CHARACTER NO-UNDO.\nCREATE BUFFER hb FOR TABLE cname.\n";
    let names: Vec<String> = (0..1_100).map(|n| format!("d{n:04}.p")).collect();
    let mut files: Vec<(&str, &str)> = vec![("db/shop.df", SHOP)];
    files.extend(names.iter().map(|name| (name.as_str(), DYNAMIC_BUFFER)));
    let (_dir, root) = project(CONFIG, &files);
    let at = place("db/shop.df", SHOP, "\"CustName\"", 0);
    let out = rename(&root, &at, "ClientName", &["--check"]);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    let err = stderr(&out);
    assert!(
        err.contains("1100 place(s) can name it at run time"),
        "{}",
        err.lines().take(4).collect::<Vec<_>>().join("\n")
    );
    // The list is cut at a thousand, and the count is not.
    assert_eq!(err.matches("a dynamic query or buffer").count(), 1_000);
}

#[test]
fn a_rename_from_a_df_file_that_no_configuration_names_is_refused() {
    let (_dir, root) = project(
        CONFIG,
        &[("db/shop.df", SHOP), ("other.df", SHOP), ("reads.p", READS)],
    );
    let at = place("other.df", SHOP, "\"CustName\"", 0);
    let out = rename(&root, &at, "ClientName", &[]);
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    assert!(
        stderr(&out).contains("not a configured schema file"),
        "{}",
        stderr(&out)
    );
    assert_eq!(read(&root, "db/shop.df"), SHOP);
    assert_eq!(read(&root, "other.df"), SHOP);
    assert_eq!(read(&root, "reads.p"), READS);
}

#[test]
fn a_rename_from_the_df_writes_the_df_and_the_code_and_lists_the_dynamic_uses_on_stderr() {
    let (_dir, root) = project(
        CONFIG,
        &[
            ("db/shop.df", SHOP),
            ("reads.p", READS),
            ("dynamic.p", DYNAMIC),
        ],
    );
    let at = place("db/shop.df", SHOP, "\"CustName\"", 0);
    let out = rename(&root, &at, "ClientName", &[]);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));

    // The `.df` in place, the code with the whole new name for an abbreviation,
    // and the file with only a dynamic use as it was.
    let df = read(&root, "db/shop.df");
    assert!(
        df.contains("ADD FIELD \"ClientName\" OF \"customer\""),
        "{df}"
    );
    assert!(
        df.contains("INDEX-FIELD \"CustNum\""),
        "another field is not touched"
    );
    assert_eq!(
        read(&root, "reads.p"),
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.ClientName.\nDISPLAY customer.ClientName.\n"
    );
    assert_eq!(read(&root, "dynamic.p"), DYNAMIC);

    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        stdout.contains("shop.df") && stdout.contains("reads.p"),
        "{stdout}"
    );
    assert!(!stdout.contains("dynamic.p"), "{stdout}");
    let err = stderr(&out);
    assert!(err.contains("edited the ADD directives in place"), "{err}");
    assert!(
        err.contains("can name it at run time and are not changed"),
        "{err}"
    );
    assert!(err.contains("dynamic.p:4"), "{err}");
}

#[test]
fn a_rename_from_a_use_in_code_and_with_check_writes_nothing() {
    let (_dir, root) = project(CONFIG, &[("db/shop.df", SHOP), ("reads.p", READS)]);
    let at = place("reads.p", READS, "CustName", 0);
    let out = rename(&root, &at, "ClientName", &["--check"]);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert!(stderr(&out).contains("would rename"), "{}", stderr(&out));
    assert_eq!(read(&root, "db/shop.df"), SHOP);
    assert_eq!(read(&root, "reads.p"), READS);

    let out = rename(&root, &at, "ClientName", &[]);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert!(read(&root, "db/shop.df").contains("ADD FIELD \"ClientName\""));
}

#[test]
fn with_a_delta_file_it_appends_one_directive_and_says_so() {
    let (_dir, root) = project(
        DELTA_CONFIG,
        &[
            ("db/shop.df", SHOP),
            ("db/delta.df", DELTA),
            ("reads.p", READS),
        ],
    );
    let at = place("db/shop.df", SHOP, "\"customer\"", 0);
    let out = rename(&root, &at, "client", &[]);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(
        read(&root, "db/shop.df"),
        SHOP,
        "the base file is not edited"
    );
    let delta = read(&root, "db/delta.df");
    assert!(
        delta.contains("RENAME TABLE \"customer\" TO \"client\""),
        "{delta}"
    );
    assert!(
        delta.find("RENAME").unwrap() < delta.find("PSC").unwrap(),
        "{delta}"
    );
    assert!(read(&root, "reads.p").contains("FIND FIRST client NO-LOCK"));
    let err = stderr(&out);
    assert!(
        err.contains("appended a RENAME directive") && err.contains("delta.df"),
        "{err}"
    );
    assert!(err.contains("dump name of the table stays"), "{err}");
}

#[test]
fn a_refusal_names_each_reason_and_writes_nothing() {
    let (_dir, root) = project(
        CONFIG,
        &[("db/shop.df", SHOP), ("reads.p", READS), ("copy.p", COPY)],
    );
    let at = place("db/shop.df", SHOP, "\"CustName\"", 0);
    let out = rename(&root, &at, "ClientName", &[]);
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    assert!(stderr(&out).contains("BUFFER-COPY"), "{}", stderr(&out));
    assert_eq!(read(&root, "db/shop.df"), SHOP);
    assert_eq!(read(&root, "reads.p"), READS);

    // A new name that is reserved is refused before any search.
    let out = rename(&root, &at, "for", &[]);
    assert_eq!(out.status.code(), Some(1));
    assert!(stderr(&out).contains("reserved"), "{}", stderr(&out));
}

#[test]
fn a_place_that_is_no_name_of_the_df_is_a_usage_error() {
    let (_dir, root) = project(CONFIG, &[("db/shop.df", SHOP)]);
    let at = place("db/shop.df", SHOP, "AREA", 0);
    let out = rename(&root, &at, "x", &[]);
    assert_eq!(out.status.code(), Some(2), "{}", stderr(&out));
    assert!(
        stderr(&out).contains("not on the name of a table or a field"),
        "{}",
        stderr(&out)
    );
}

/// The schema that the `.df` files of the project load to.
fn load(root: &Path, files: &[&str]) -> oxabl_schema::Schema {
    let paths: Vec<PathBuf> = files.iter().map(|name| root.join(name)).collect();
    let (schema, diagnostics) = oxabl_schema::SchemaLoader::load_files_without_metaschema(
        &paths,
        &oxabl_workspace::RealFileSystem,
    );
    assert_eq!(diagnostics, [], "{files:?}");
    schema
}

/// The written files must load to the schema before, with the rename that the
/// hint line says: the diff with the hint holds that rename and nothing else.
/// A table that sets no dump name has its own name as the dump name, so a
/// rename of its `ADD` in place moves the dump name with it (`in_place`), and a
/// `RENAME` directive keeps it.
fn assert_loads_as_renamed(
    before: &oxabl_schema::Schema,
    after: &oxabl_schema::Schema,
    hint: &str,
    in_place: bool,
) {
    let (hints, problems) = oxabl_schema::read_rename_hints(hint);
    assert_eq!(problems, Vec::<String>::new());
    let rest = oxabl_schema::diff(before, after, &hints).to_text();
    let lines: Vec<&str> = rest.lines().collect();
    assert!(lines[0].starts_with("> "), "not a rename:\n{rest}");
    if in_place {
        assert_eq!(lines.len(), 2, "left over:\n{rest}");
        assert!(lines[1].contains("DUMP-NAME"), "left over:\n{rest}");
    } else {
        assert_eq!(lines.len(), 1, "left over:\n{rest}");
    }
}

#[test]
fn what_the_rename_writes_loads_to_the_schema_with_the_object_renamed_in_both_modes() {
    for (config, files, delta) in [
        (CONFIG, vec!["db/shop.df"], false),
        (DELTA_CONFIG, vec!["db/shop.df", "db/delta.df"], true),
    ] {
        let (_dir, root) = project(
            config,
            &[
                ("db/shop.df", SHOP),
                ("db/delta.df", DELTA),
                ("reads.p", READS),
            ],
        );
        // A field that an index uses: the index names the new name. The
        // diff does not know that rule, so the model is read directly.
        let at = place("db/shop.df", SHOP, "\"CustNum\"", 0);
        let out = rename(&root, &at, "ClientNum", &[]);
        assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
        let after = load(&root, &files);
        let table = after.table("customer").unwrap();
        assert!(table.field("ClientNum").is_some() && table.field("CustNum").is_none());
        let index = table
            .get_index(&oxabl_schema::fold_atom("CustNum"))
            .unwrap();
        assert_eq!(index.fields[0].display_name, "ClientNum", "delta: {delta}");
        assert_eq!(table.fields.len(), 2);

        // The table: a rename writes no `DUMP-NAME`, so the dump name stays the
        // old name with a `RENAME` directive and follows the new name in an
        // `ADD` that sets none.
        let before = load(&root, &files);
        let at = place("db/shop.df", &read(&root, "db/shop.df"), "\"customer\"", 0);
        let out = rename(&root, &at, "client", &[]);
        assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
        let after = load(&root, &files);
        assert_loads_as_renamed(&before, &after, "T,customer,client\n", !delta);
        assert!(after.table("customer").is_none() && after.table("client").is_some());
    }
}

const TWO: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/dba.df\", \"db/dbb.df\"]\n\
    [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
const SHARED: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shared.df\"]\n\
    [workspace.schema.database]\n\"db/shared.df\" = [\"dba\", \"dbb\"]\n\
    [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
const TRAILER: &str = "\n.\nPSC\ncpstream=UTF-8\n.\n0000000000\n";

/// A `.df` of `tables`, each with one character field.
fn dump(tables: &[(&str, &str)]) -> String {
    let mut text = String::new();
    for (table, field) in tables {
        text.push_str(&format!(
            "ADD TABLE \"{table}\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"{field}\" OF \"{table}\" AS character\n  ORDER 10\n\n"
        ));
    }
    text + TRAILER
}

/// `oxabl rename` with two or more databases.
fn rename_in(root: &Path, place: &str, new_name: &str) -> Output {
    oxabl()
        .args(["rename", place, new_name])
        .env("OXABL_TEST_MULTI_DATABASE", "1")
        .current_dir(root)
        .output()
        .unwrap()
}

/// The rename of the `n`th `needle` of `file` to `new_name` goes through.
fn goes_through(root: &Path, (file, needle): (&str, &str), new_name: &str) {
    let text = read(root, file);
    let out = rename_in(root, &place(file, &text, needle, 0), new_name);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
}

/// The rename is refused with `words`, and no file of `files` changes.
fn refused(root: &Path, (file, needle): (&str, &str), new_name: &str, words: &str) {
    let text = read(root, file);
    let before = sources(root);
    let out = rename_in(root, &place(file, &text, needle, 0), new_name);
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    assert!(stderr(&out).contains(words), "{words}: {}", stderr(&out));
    assert_eq!(sources(root), before);
}

/// The text of each source and `.df` file under `root`.
fn sources(root: &Path) -> std::collections::BTreeMap<PathBuf, String> {
    let mut out = std::collections::BTreeMap::new();
    for folder in [root.to_path_buf(), root.join("db")] {
        for entry in fs::read_dir(folder).unwrap() {
            let path = entry.unwrap().path();
            if path.extension().is_some_and(|e| e == "p" || e == "df") {
                out.insert(path.clone(), fs::read_to_string(&path).unwrap());
            }
        }
    }
    out
}

#[test]
fn with_two_databases_a_rename_edits_the_table_of_its_database_only() {
    let both = dump(&[("acct", "code")]);
    let (_dir, root) = project(
        TWO,
        &[
            ("db/dba.df", &both),
            ("db/dbb.df", &both),
            (
                "a.p",
                "FIND FIRST dba.acct NO-LOCK.\nDISPLAY dba.acct.code.\n",
            ),
            (
                "b.p",
                "FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.code.\n",
            ),
            ("c.p", "FOR EACH dba.acc:\n  DISPLAY dba.acc.cod.\nEND.\n"),
        ],
    );
    goes_through(&root, ("db/dba.df", "\"acct\""), "ledger");
    // An abbreviated table gets the whole new name, after its database.
    assert_eq!(
        read(&root, "c.p"),
        "FOR EACH dba.ledger:\n  DISPLAY dba.ledger.cod.\nEND.\n"
    );
    assert_eq!(
        read(&root, "a.p"),
        "FIND FIRST dba.ledger NO-LOCK.\nDISPLAY dba.ledger.code.\n"
    );
    assert!(read(&root, "db/dba.df").contains("ADD TABLE \"ledger\""));
    assert_eq!(read(&root, "db/dbb.df"), both);
    assert!(read(&root, "b.p").contains("dbb.acct.code"));
    // A field, from a use in code.
    goes_through(&root, ("b.p", "code"), "kind");
    assert_eq!(
        read(&root, "b.p"),
        "FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.kind.\n"
    );
    assert!(read(&root, "a.p").contains("dba.ledger.code"));
    assert!(read(&root, "db/dbb.df").contains("ADD FIELD \"kind\" OF \"acct\""));
}

#[test]
fn a_rename_is_refused_while_a_use_names_no_known_database() {
    let dba = dump(&[("acct", "code")]);
    let dbb = dump(&[("other", "code")]);
    let (_dir, root) = project(
        TWO,
        &[
            ("db/dba.df", &dba),
            ("db/dbb.df", &dbb),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
            ("x.p", "FIND FIRST xx.acct NO-LOCK.\n"),
        ],
    );
    refused(
        &root,
        ("db/dba.df", "\"acct\""),
        "ledger",
        "could not place",
    );
    fs::remove_file(root.join("x.p")).unwrap();
    goes_through(&root, ("db/dba.df", "\"acct\""), "ledger");
}

#[test]
fn a_rename_is_refused_while_a_use_is_ambiguous() {
    let both = dump(&[("acct", "code")]);
    let (_dir, root) = project(
        TWO,
        &[
            ("db/dba.df", &both),
            ("db/dbb.df", &both),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
            ("either.p", "FIND FIRST acct NO-LOCK.\n"),
        ],
    );
    refused(
        &root,
        ("db/dba.df", "\"acct\""),
        "ledger",
        "can be either table",
    );
    fs::remove_file(root.join("either.p")).unwrap();
    goes_through(&root, ("db/dba.df", "\"acct\""), "ledger");
}

#[test]
fn a_new_name_of_a_table_of_another_database_refuses_an_unqualified_use() {
    let dba = dump(&[("acct", "code")]);
    let dbb = dump(&[("ledger", "code")]);
    let (_dir, root) = project(
        TWO,
        &[
            ("db/dba.df", &dba),
            ("db/dbb.df", &dbb),
            ("a.p", "FIND FIRST acct NO-LOCK.\n"),
        ],
    );
    refused(&root, ("db/dba.df", "\"acct\""), "ledger", "ambiguous");
    fs::write(root.join("a.p"), "FIND FIRST dba.acct NO-LOCK.\n").unwrap();
    goes_through(&root, ("db/dba.df", "\"acct\""), "ledger");
}

#[test]
fn a_new_name_that_an_abbreviation_of_another_database_starts_is_refused() {
    let dba = dump(&[("acct", "code")]);
    let dbb = dump(&[("custom", "code")]);
    let (_dir, root) = project(
        TWO,
        &[
            ("db/dba.df", &dba),
            ("db/dbb.df", &dbb),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
            ("b.p", "FIND FIRST cust NO-LOCK.\n"),
        ],
    );
    // `cust` would start two names, or be the whole new name.
    refused(&root, ("db/dba.df", "\"acct\""), "customer", "b.p:1");
    refused(&root, ("db/dba.df", "\"acct\""), "cust", "b.p:1");
    goes_through(&root, ("db/dba.df", "\"acct\""), "ledger");
}

#[test]
fn a_new_name_that_a_bound_abbreviation_writes_is_refused() {
    let dba = dump(&[("acct", "code")]);
    let dbb = dump(&[("custom", "code")]);
    let (_dir, root) = project(
        TWO,
        &[
            ("db/dba.df", &dba),
            ("db/dbb.df", &dbb),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
            (
                "b.p",
                "FIND FIRST dbb.custom NO-LOCK.\nDISPLAY cust.code.\n",
            ),
        ],
    );
    refused(&root, ("db/dba.df", "\"acct\""), "cust", "b.p:2");
    goes_through(&root, ("db/dba.df", "\"acct\""), "ledger");
}

/// `DISPLAY dbb.fa.` reads the field `fa` of `dba.dbb`, until a table of `dbb`
/// takes a name that `fa` starts.
#[test]
fn a_new_name_that_takes_a_field_position_name_is_refused() {
    let dba = dump(&[("dbb", "fa")]);
    let dbb = dump(&[("zz", "code")]);
    let (_dir, root) = project(
        TWO,
        &[
            ("db/dba.df", &dba),
            ("db/dbb.df", &dbb),
            ("a.p", "FIND FIRST dba.dbb NO-LOCK.\nDISPLAY dbb.fa.\n"),
            ("b.p", "FIND FIRST dbb.zz NO-LOCK.\n"),
        ],
    );
    refused(&root, ("db/dbb.df", "\"zz\""), "fab", "a.p:2");
    goes_through(&root, ("db/dbb.df", "\"zz\""), "qq");
}

#[test]
fn a_rename_of_a_table_of_a_shared_file_renames_it_in_each_database() {
    let shared = dump(&[("acct", "code")]);
    let (_dir, root) = project(
        SHARED,
        &[
            ("db/shared.df", &shared),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
            ("b.p", "FIND FIRST dbb.acct NO-LOCK.\n"),
        ],
    );
    goes_through(&root, ("a.p", "acct"), "ledger");
    assert_eq!(read(&root, "a.p"), "FIND FIRST dba.ledger NO-LOCK.\n");
    assert_eq!(read(&root, "b.p"), "FIND FIRST dbb.ledger NO-LOCK.\n");
    assert_eq!(read(&root, "db/shared.df").matches("\"ledger\"").count(), 2);
    // A field from the `.df` itself.
    goes_through(&root, ("db/shared.df", "\"code\""), "kind");
    assert!(read(&root, "db/shared.df").contains("ADD FIELD \"kind\" OF \"ledger\""));
}

#[test]
fn the_rename_directive_goes_to_the_delta_file_of_its_database() {
    let config = "[workspace]\nname = \"shop\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\n\
        files = [\"db/dba.df\", \"db/dbb.df\", \"db/dba-changes.df\"]\n\
        delta = [\"db/dba-changes.df\"]\n\
        [workspace.schema.database]\n\"db/dba-changes.df\" = \"dba\"\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let both = dump(&[("acct", "code")]);
    let (_dir, root) = project(
        config,
        &[
            ("db/dba.df", &both),
            ("db/dbb.df", &both),
            ("db/dba-changes.df", TRAILER),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
        ],
    );
    goes_through(&root, ("a.p", "acct"), "ledger");
    assert_eq!(read(&root, "db/dba.df"), both);
    assert!(read(&root, "db/dba-changes.df").contains("RENAME TABLE \"acct\" TO \"ledger\""));
    // The database with no delta file is edited in place.
    fs::write(root.join("b.p"), "FIND FIRST dbb.acct NO-LOCK.\n").unwrap();
    goes_through(&root, ("b.p", "acct"), "journal");
    assert!(read(&root, "db/dbb.df").contains("ADD TABLE \"journal\""));
    assert!(!read(&root, "db/dba-changes.df").contains("journal"));
}

/// One database has a delta file and the other that loads the same file has
/// none: a directive and an edit in place cannot both change it.
#[test]
fn a_shared_file_with_a_delta_for_one_database_is_refused() {
    let config = "[workspace]\nname = \"shop\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/shared.df\", \"db/dba-changes.df\"]\n\
        delta = \"db/dba-changes.df\"\n\
        [workspace.schema.database]\n\
        \"db/shared.df\" = [\"dba\", \"dbb\"]\n\"db/dba-changes.df\" = \"dba\"\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let shared = dump(&[("acct", "code")]);
    let (_dir, root) = project(
        config,
        &[
            ("db/shared.df", &shared),
            ("db/dba-changes.df", TRAILER),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
        ],
    );
    refused(&root, ("a.p", "acct"), "ledger", "`dbb` has none");
}

const THREE: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/ledger.df\", \"db/stock.df\"]\n\
    [workspace.preprocessor]\ndatabases = [\"ledger\", \"stock\", \"audit\"]\n";

/// A database with no schema file may hold any name.
#[test]
fn a_database_with_no_file_refuses_the_rename_of_a_use_that_it_could_hold() {
    let ledger = dump(&[("customer", "name")]);
    let stock = dump(&[("item", "code")]);
    let program = "FIND FIRST customer NO-LOCK.\n";
    let files = [
        ("db/ledger.df", ledger.as_str()),
        ("db/stock.df", stock.as_str()),
        ("a.p", program),
    ];
    let (_dir, root) = project(THREE, &files);
    refused(&root, ("db/ledger.df", "\"customer\""), "cust", "audit");

    let with_audit = THREE.replace("\"db/stock.df\"]", "\"db/stock.df\", \"db/audit.df\"]");
    let audit = dump(&[("trail", "code")]);
    let mut files = files.to_vec();
    files.push(("db/audit.df", audit.as_str()));
    let (_dir, root) = project(&with_audit, &files);
    goes_through(&root, ("db/ledger.df", "\"customer\""), "cust");
    assert_eq!(read(&root, "a.p"), "FIND FIRST cust NO-LOCK.\n");
}

/// The field part of `customer.name` is certain: the table of the database with
/// no file could not be read without error 425.
#[test]
fn a_field_of_an_exact_table_name_is_renamed_beside_a_database_with_no_file() {
    let ledger = dump(&[("customer", "name")]);
    let stock = dump(&[("item", "code")]);
    let (_dir, root) = project(
        THREE,
        &[
            ("db/ledger.df", &ledger),
            ("db/stock.df", &stock),
            ("a.p", "DISPLAY customer.name.\n"),
        ],
    );
    goes_through(&root, ("db/ledger.df", "\"name\""), "nickname");
    assert_eq!(read(&root, "a.p"), "DISPLAY customer.nickname.\n");

    let (_dir, root) = project(
        THREE,
        &[
            ("db/ledger.df", &ledger),
            ("db/stock.df", &stock),
            ("a.p", "DISPLAY cust.name.\n"),
        ],
    );
    refused(&root, ("db/ledger.df", "\"name\""), "nickname", "a.p");
}

/// A validation expression runs with every database connected.
#[test]
fn a_validation_expression_of_another_database_that_means_the_table_refuses() {
    let dba = dump(&[("acct", "code")]);
    let with_expression = |expression: &str| {
        dump(&[("order", "num")]).replace(
            "  ORDER 10\n",
            &format!("  ORDER 10\n  VALEXP \"{expression}\"\n"),
        )
    };
    let dbb = with_expression("CAN-FIND(FIRST dba.acct)");
    let files = [
        ("db/dba.df", dba.as_str()),
        ("db/dbb.df", &dbb),
        ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
    ];
    let (_dir, root) = project(TWO, &files);
    refused(&root, ("a.p", "acct"), "ledger", "of another database");
    let dbb = with_expression("num NE ''");
    fs::write(root.join("db/dbb.df"), &dbb).unwrap();
    goes_through(&root, ("a.p", "acct"), "ledger");
    assert_eq!(read(&root, "db/dbb.df"), dbb);
}

/// The shared file adds a field to `acct`, which `dbb` does not have.
#[test]
fn a_shared_file_that_names_a_table_that_one_database_lacks_is_refused() {
    let config = "[workspace]\nname = \"shop\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/dba.df\", \"db/dbb.df\", \"db/shared.df\"]\n\
        [workspace.schema.database]\n\"db/shared.df\" = [\"dba\", \"dbb\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let dba = dump(&[("acct", "code")]);
    let dbb = dump(&[("other", "code")]);
    let patch = |table: &str| {
        format!("ADD FIELD \"memox\" OF \"{table}\" AS character\n  ORDER 20\n{TRAILER}")
    };
    let shared = patch("acct");
    let files = [
        ("db/dba.df", dba.as_str()),
        ("db/dbb.df", &dbb),
        ("db/shared.df", &shared),
        ("a.p", "DISPLAY dba.acct.memox.\n"),
    ];
    let (_dir, root) = project(config, &files);
    refused(&root, ("a.p", "memox"), "remark", "has no such field");
    let dbb = dump(&[("acct", "code")]);
    fs::write(root.join("db/dbb.df"), dbb).unwrap();
    goes_through(&root, ("a.p", "memox"), "remark");
    assert_eq!(read(&root, "a.p"), "DISPLAY dba.acct.remark.\n");
}

/// The new name is no name of any table, and the use is still not certain.
#[test]
fn an_edited_use_that_a_database_with_no_file_leaves_open_refuses() {
    let ledger = dump(&[("customer", "name")]);
    let stock = dump(&[("item", "code")]);
    let (_dir, root) = project(
        THREE,
        &[
            ("db/ledger.df", &ledger),
            ("db/stock.df", &stock),
            ("a.p", "FIND FIRST customer NO-LOCK.\n"),
        ],
    );
    refused(
        &root,
        ("db/ledger.df", "\"customer\""),
        "patron",
        "are not certain",
    );
    fs::write(root.join("a.p"), "FIND FIRST ledger.customer NO-LOCK.\n").unwrap();
    goes_through(&root, ("db/ledger.df", "\"customer\""), "patron");
}

/// A table named as its database: `acct.acct` writes both, and the first part
/// of `acct.code` is the table.
#[test]
fn a_table_named_as_its_database_is_renamed_after_the_qualifier() {
    let config = TWO.replace("\"db/dba.df\"", "\"db/acct.df\"").replace(
        "databases = [\"dba\", \"dbb\"]",
        "databases = [\"acct\", \"dbb\"]",
    );
    let acct = dump(&[("acct", "code")]);
    let other = dump(&[("other", "num")]);
    let program = "FIND FIRST acct.acct NO-LOCK.\nDISPLAY acct.acct.code acct.code.\n\
        FIND FIRST acct.acc NO-LOCK.\n";
    let (_dir, root) = project(
        &config,
        &[
            ("db/acct.df", &acct),
            ("db/dbb.df", &other),
            ("a.p", program),
            ("t.p", "TRIGGER PROCEDURE FOR WRITE OF acct.acct.\n"),
        ],
    );
    goes_through(&root, ("db/acct.df", "\"acct\""), "ledger");
    assert_eq!(
        read(&root, "a.p"),
        "FIND FIRST acct.ledger NO-LOCK.\nDISPLAY acct.ledger.code ledger.code.\n\
         FIND FIRST acct.ledger NO-LOCK.\n"
    );
    assert_eq!(
        read(&root, "t.p"),
        "TRIGGER PROCEDURE FOR WRITE OF acct.ledger.\n"
    );
}

#[test]
fn a_table_named_as_an_alias_of_its_database_is_renamed_after_the_qualifier() {
    let config = format!("{TWO}aliases = {{ acct = \"dba\" }}\n");
    let dba = dump(&[("acct", "code")]);
    let dbb = dump(&[("other", "num")]);
    let program = "FIND FIRST acct.acct NO-LOCK.\nDISPLAY acct.acct.code.\n\
        FIND FIRST acct.acc NO-LOCK.\n";
    let (_dir, root) = project(
        &config,
        &[
            ("db/dba.df", &dba),
            ("db/dbb.df", &dbb),
            ("a.p", program),
            ("t.p", "TRIGGER PROCEDURE FOR WRITE OF acct.acct.\n"),
        ],
    );
    goes_through(&root, ("db/dba.df", "\"acct\""), "ledger");
    assert_eq!(
        read(&root, "a.p"),
        "FIND FIRST acct.ledger NO-LOCK.\nDISPLAY acct.ledger.code.\n\
         FIND FIRST acct.ledger NO-LOCK.\n"
    );
    assert_eq!(
        read(&root, "t.p"),
        "TRIGGER PROCEDURE FOR WRITE OF acct.ledger.\n"
    );
}

/// `stamp.stamp` is the table and then its field, in every form.
#[test]
fn a_field_with_the_name_of_its_table_is_told_apart_from_it() {
    let shop = dump(&[("stamp", "stamp")]);
    let program = "FOR EACH stamp:\n  DISPLAY stamp.stamp shop.stamp.stamp.\nEND.\n\
        DEFINE VARIABLE v LIKE stamp.stamp.\nDEFINE VARIABLE w LIKE shop.stamp.stamp.\n";
    let (_dir, root) = project(CONFIG, &[("db/shop.df", &shop), ("a.p", program)]);
    let out = rename(
        &root,
        &place("db/shop.df", &shop, "\"stamp\"", 0),
        "seal",
        &[],
    );
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(
        read(&root, "a.p"),
        "FOR EACH seal:\n  DISPLAY seal.stamp shop.seal.stamp.\nEND.\n\
         DEFINE VARIABLE v LIKE seal.stamp.\nDEFINE VARIABLE w LIKE shop.seal.stamp.\n"
    );

    let (_dir, root) = project(CONFIG, &[("db/shop.df", &shop), ("a.p", program)]);
    let out = rename(
        &root,
        &place("db/shop.df", &shop, "\"stamp\"", 1),
        "mark",
        &[],
    );
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(
        read(&root, "a.p"),
        "FOR EACH stamp:\n  DISPLAY stamp.mark shop.stamp.mark.\nEND.\n\
         DEFINE VARIABLE v LIKE stamp.mark.\nDEFINE VARIABLE w LIKE shop.stamp.mark.\n"
    );
}

/// An alias and `DICTDB` name a database in a validation expression as they do
/// in code. Each database has the table, so only the qualifier says which one.
#[test]
fn a_validation_expression_that_writes_an_alias_of_the_database_refuses() {
    let config = format!("{TWO}aliases = {{ app = \"dba\" }}\n");
    let dba = dump(&[("acct", "code")]);
    let with_expression = |expression: &str| {
        dump(&[("acct", "num")]).replace(
            "  ORDER 10\n",
            &format!("  ORDER 10\n  VALEXP \"{expression}\"\n"),
        )
    };
    for expression in [
        "CAN-FIND(FIRST app.acct)",
        "CAN-FIND(FIRST dictdb.acct)",
        "CAN-FIND(FIRST APP.acct WHERE app.acct.code = '')",
    ] {
        let dbb = with_expression(expression);
        let files = [
            ("db/dba.df", dba.as_str()),
            ("db/dbb.df", &dbb),
            ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
        ];
        let (_dir, root) = project(&config, &files);
        refused(&root, ("a.p", "acct"), "ledger", "of another database");
    }
    let dbb = with_expression("CAN-FIND(FIRST dbb.acct)");
    let files = [
        ("db/dba.df", dba.as_str()),
        ("db/dbb.df", &dbb),
        ("a.p", "FIND FIRST dba.acct NO-LOCK.\n"),
    ];
    let (_dir, root) = project(&config, &files);
    goes_through(&root, ("a.p", "acct"), "ledger");
    assert_eq!(read(&root, "db/dbb.df"), dbb);
}

#[test]
fn with_two_databases_a_field_with_no_label_gets_the_note_about_it() {
    let dba = dump(&[("acct", "code")]);
    let dbb = dump(&[("acct", "code")]).replace("  ORDER 10\n", "  LABEL \"Code\"\n  ORDER 10\n");
    let (_dir, root) = project(TWO, &[("db/dba.df", &dba), ("db/dbb.df", &dbb)]);
    let note = "the field has no label, so a widget shows `kind` as its label";
    let out = rename_in(&root, &place("db/dbb.df", &dbb, "\"code\"", 0), "kind");
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert!(!stderr(&out).contains(note), "{}", stderr(&out));
    let out = rename_in(&root, &place("db/dba.df", &dba, "\"code\"", 0), "kind");
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert!(stderr(&out).contains(note), "{}", stderr(&out));
}

/// `customer name` is a record and then a variable: only a period makes a field.
#[test]
fn a_variable_after_an_uncertain_record_name_is_not_its_field() {
    let ledger = dump(&[("customer", "name")]);
    let stock = dump(&[("item", "code")]);
    let program = "FIND FIRST customer NO-LOCK.\n\
        DEFINE VARIABLE name AS CHARACTER NO-UNDO.\nDISPLAY customer name.\n\
        DISPLAY customer.name.\n";
    let (_dir, root) = project(
        THREE,
        &[
            ("db/ledger.df", &ledger),
            ("db/stock.df", &stock),
            ("a.p", program),
        ],
    );
    goes_through(&root, ("db/ledger.df", "\"name\""), "nickname");
    assert_eq!(
        read(&root, "a.p"),
        program.replace("customer.name", "customer.nickname")
    );
}

/// The database `ord` holds the table `order`, and `o` is its alias: both
/// names start the table's name, and neither abbreviates it.
#[test]
fn a_qualifier_that_starts_the_table_name_is_no_abbreviation_of_it() {
    let config = "[workspace]\nname = \"shop\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/ord.df\", \"db/dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"ord\", \"dbb\"]\naliases = { o = \"ord\" }\n";
    let ord = dump(&[("order", "ordnum")]);
    let other = dump(&[("item", "code")]);
    let program = "FIND FIRST ord.order NO-LOCK.\nDISPLAY ord.order.ordnum.\n\
        DEFINE BUFFER b FOR o.order.\nDISPLAY o.order.ordnum.\n";
    let (_dir, root) = project(
        config,
        &[("db/ord.df", &ord), ("db/dbb.df", &other), ("a.p", program)],
    );
    goes_through(&root, ("db/ord.df", "\"order\""), "purchase");
    assert_eq!(read(&root, "a.p"), program.replace(".order", ".purchase"));
    goes_through(&root, ("db/ord.df", "\"ordnum\""), "serial");
    assert_eq!(
        read(&root, "a.p"),
        program
            .replace(".order", ".purchase")
            .replace("ordnum", "serial")
    );
}
