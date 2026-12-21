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
