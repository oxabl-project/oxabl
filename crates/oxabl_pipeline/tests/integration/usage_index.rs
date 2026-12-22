//! The usage index over real analyses: the rows of a file, the answers about
//! one table, one field and one index, and the uses that a new name changes.

use std::fs;
use std::path::Path;
use std::sync::Arc;

use oxabl_pipeline::usage::{
    Conflict, ConflictKind, FileUsage, NewName, UsageIndex, Window, index_report, usage_line,
};
use oxabl_pipeline::{ConfigOverrides, LintPipeline, PipelineConfig};
use oxabl_schema::{Schema, TableId, fold_atom};
use oxabl_workspace::RealFileSystem;

const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 10\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD FIELD \"Balance\" OF \"customer\" AS decimal\n  ORDER 30\n\n\
    ADD INDEX \"CustName\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustName\" ASCENDING\n\n\
    ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD INDEX \"RegionName\" ON \"customer\"\n  AREA \"Data\"\n  \
    INDEX-FIELD \"Region\" ASCENDING\n  INDEX-FIELD \"CustName\" ASCENDING\n\n\
    ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n.\n";

/// A workspace on disk, analysed with usage on.
pub struct Workspace {
    _tmp: tempfile::TempDir,
    pub schema: Schema,
    pub parts: Vec<Arc<FileUsage>>,
}

impl Workspace {
    /// Analyse the programs `files` (name and text); the other `includes` are
    /// written beside them.
    pub fn new(files: &[(&str, &str)], includes: &[(&str, &str)]) -> Workspace {
        Self::made(files, includes, false)
    }

    /// [`Workspace::new`], with the files read by the full lint run
    /// (`LintHandle::collect`) and not by the analysis alone.
    pub fn linted(files: &[(&str, &str)], includes: &[(&str, &str)]) -> Workspace {
        Self::made(files, includes, true)
    }

    /// [`Workspace::new`] over the schema text `df`.
    pub fn with_schema(df: &str, files: &[(&str, &str)]) -> Workspace {
        Self::made_with(df, files, &[], false)
    }

    fn made(files: &[(&str, &str)], includes: &[(&str, &str)], lint: bool) -> Workspace {
        Self::made_with(DF, files, includes, lint)
    }

    fn made_with(
        df: &str,
        files: &[(&str, &str)],
        includes: &[(&str, &str)],
        lint: bool,
    ) -> Workspace {
        let tmp = tempfile::TempDir::new().unwrap();
        let root = tmp.path().to_path_buf();
        fs::write(root.join("schema.df"), df).unwrap();
        fs::write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n",
        )
        .unwrap();
        for (name, text) in files.iter().chain(includes) {
            fs::write(root.join(name), text).unwrap();
        }
        let first = root.join(files[0].0);
        let (mut config, warnings) = PipelineConfig::resolve(&first, &ConfigOverrides::default());
        assert!(warnings.is_empty(), "{warnings:?}");
        config.include_paths = vec![root.clone()];
        let real = RealFileSystem;
        let run = LintPipeline::new(&config, &real).with_usage(true);
        let mut parts = Vec::new();
        for (name, text) in files {
            let path = root.join(name);
            let handle = run.with_file(&path);
            let expansion = handle.expand(text);
            let result = if lint {
                handle.collect(&expansion)
            } else {
                handle.analyze(&expansion)
            };
            parts.push(Arc::clone(
                result
                    .usage()
                    .expect("a run with usage and a schema keeps rows"),
            ));
        }
        Workspace {
            _tmp: tmp,
            schema: config.schema.clone(),
            parts,
        }
    }

    pub fn index(&self) -> UsageIndex {
        UsageIndex::build(self.parts.clone(), Vec::new())
    }

    pub fn table(&self, name: &str) -> TableId {
        self.schema.resolve_table(&fold_atom(name)).unwrap()
    }

    pub fn name_of(&self, path: &Path) -> String {
        path.file_name().unwrap().to_string_lossy().into_owned()
    }
}

fn new_field(table: &str, field: &str) -> NewName {
    NewName {
        table: table.to_string(),
        field: Some(field.to_string()),
        sequence: false,
    }
}

fn describe(ws: &Workspace, found: &[Conflict]) -> Vec<(String, ConflictKind, String)> {
    found
        .iter()
        .map(|conflict| {
            (
                ws.name_of(&conflict.place.path),
                conflict.kind,
                conflict.written.clone(),
            )
        })
        .collect()
}

const A: &str = "FIND FIRST customer NO-LOCK.\n\
    DISPLAY customer.CustName.\n\
    DISPLAY customer.Region.\n\
    DISPLAY customer.CustNa.\n\
    DISPLAY customer.Cu.\n\
    {rd.i}\n";

const RD: &str = "DISPLAY customer.CustN.\n";

#[test]
fn a_new_field_makes_a_shared_prefix_ambiguous_and_leaves_the_rest_alone() {
    let ws = Workspace::new(&[("a.p", A)], &[("rd.i", RD)]);
    let found = ws
        .index()
        .abbreviation_conflicts(&ws.schema, &[new_field("customer", "CustNum")]);
    // `Cu` and `CustN` are prefixes of the old name and of the new one; `CustNa`
    // is no prefix of `CustNum`, and the full names are never in conflict.
    assert_eq!(
        describe(&ws, &found),
        vec![
            ("a.p".to_string(), ConflictKind::Ambiguous, "Cu".to_string()),
            (
                "rd.i".to_string(),
                ConflictKind::Ambiguous,
                "CustN".to_string()
            ),
        ],
        "{found:?}"
    );
    assert!(found.iter().all(|c| c.resolved == "CustName"), "{found:?}");
}

#[test]
fn a_use_in_an_include_is_listed_at_the_include() {
    let ws = Workspace::new(&[("a.p", A)], &[("rd.i", RD)]);
    let found = ws
        .index()
        .abbreviation_conflicts(&ws.schema, &[new_field("customer", "CustNum")]);
    let in_include: Vec<_> = found
        .iter()
        .filter(|conflict| conflict.place.include)
        .collect();
    assert_eq!(in_include.len(), 1, "{found:?}");
    assert!(in_include[0].place.path.ends_with("rd.i"));
    assert_eq!(in_include[0].root.file_name().unwrap(), "a.p");
    let text = fs::read_to_string(&in_include[0].place.path).unwrap();
    let place = &in_include[0].place;
    assert_eq!(&text[place.start as usize..place.end as usize], "CustN");
}

#[test]
fn a_new_field_named_as_an_abbreviation_rebinds_it() {
    let ws = Workspace::new(&[("a.p", A)], &[("rd.i", RD)]);
    let found = ws
        .index()
        .abbreviation_conflicts(&ws.schema, &[new_field("customer", "CustNa")]);
    let by_text = |text: &str| {
        found
            .iter()
            .find(|conflict| conflict.written == text)
            .map(|conflict| conflict.kind)
    };
    // The exact name wins over the prefix: the use silently means the new field.
    assert_eq!(by_text("CustNa"), Some(ConflictKind::Rebinds), "{found:?}");
    assert_eq!(by_text("CustN"), Some(ConflictKind::Ambiguous), "{found:?}");
    assert_eq!(by_text("Cu"), Some(ConflictKind::Ambiguous), "{found:?}");
    // Still a prefix of one name only, in full, or another field: no conflict.
    for text in ["CustName", "Region"] {
        assert_eq!(by_text(text), None, "{found:?}");
    }
}

#[test]
fn a_new_table_makes_a_table_prefix_ambiguous() {
    let ws = Workspace::new(
        &[(
            "b.p",
            "FIND FIRST cus NO-LOCK.\nFIND FIRST cust NO-LOCK.\nFIND FIRST customer NO-LOCK.\n",
        )],
        &[],
    );
    let found = ws.index().abbreviation_conflicts(
        &ws.schema,
        &[NewName {
            table: "cust".to_string(),
            field: None,
            sequence: false,
        }],
    );
    let kinds = describe(&ws, &found);
    assert_eq!(
        kinds,
        vec![
            (
                "b.p".to_string(),
                ConflictKind::Ambiguous,
                "cus".to_string()
            ),
            ("b.p".to_string(), ConflictKind::Rebinds, "cust".to_string()),
        ],
        "{found:?}"
    );
}

#[test]
fn an_unqualified_field_of_another_table_is_unsure() {
    let ws = Workspace::new(
        &[(
            "c.p",
            "FIND FIRST customer NO-LOCK.\nFIND FIRST ordhead NO-LOCK.\nDISPLAY OrdNum.\n",
        )],
        &[],
    );
    // The new field takes the name of a field that the unit uses unqualified
    // from another table; the compiler's answer is not known.
    let found = ws
        .index()
        .abbreviation_conflicts(&ws.schema, &[new_field("customer", "OrdNum")]);
    assert_eq!(
        describe(&ws, &found),
        vec![(
            "c.p".to_string(),
            ConflictKind::Unsure,
            "OrdNum".to_string()
        )],
        "{found:?}"
    );
    assert_eq!(found[0].resolved, "OrdNum");
    // A unit that does not read the new field's table is not touched.
    let alone = Workspace::new(
        &[("d.p", "FIND FIRST ordhead NO-LOCK.\nDISPLAY OrdNum.\n")],
        &[],
    );
    let found = alone
        .index()
        .abbreviation_conflicts(&alone.schema, &[new_field("customer", "OrdNum")]);
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn a_field_row_is_listed_with_its_place_and_write_flag() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustNa = \"x\".\nDISPLAY customer.CustName.\n{rd.i}\n",
        )],
        &[("rd.i", "DISPLAY customer.CustNa.\n")],
    );
    let customer = ws.table("customer");
    let usage = ws
        .index()
        .field_usage(
            &ws.schema,
            (customer, 0),
            Window {
                offset: 0,
                limit: 100,
            },
        )
        .unwrap();
    assert_eq!(usage.field, "CustName");
    let rows: Vec<_> = usage
        .rows
        .rows
        .iter()
        .filter(|row| !row.whole_record)
        .map(|row| {
            (
                row.written.clone(),
                row.write,
                row.abbreviated,
                row.place.include,
            )
        })
        .collect();
    assert_eq!(
        rows,
        vec![
            ("CustNa".to_string(), true, true, false),
            ("CustName".to_string(), false, false, false),
            ("CustNa".to_string(), false, true, true),
        ],
        "{usage:?}"
    );
}

/// A statement that names a whole record or a list of fields uses each field
/// that its list covers, and none that it leaves out.
#[test]
fn a_whole_record_statement_covers_the_fields_of_its_list_only() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "DEFINE TEMP-TABLE src LIKE customer.\nFIND FIRST customer EXCLUSIVE-LOCK.\n\
             BUFFER-COPY src EXCEPT Region TO customer.\nEXPORT customer.\n",
        )],
        &[],
    );
    let index = ws.index();
    let customer = ws.table("customer");
    // Field positions in the schema: CustName 0, Region 1.
    let whole = |field: usize| -> Vec<(bool, u32)> {
        let usage = index
            .field_usage(
                &ws.schema,
                (customer, field),
                Window {
                    offset: 0,
                    limit: 100,
                },
            )
            .unwrap();
        usage
            .rows
            .rows
            .iter()
            .filter(|row| row.whole_record)
            .map(|row| (row.write, row.place.start))
            .collect()
    };
    let name = whole(0);
    let region = whole(1);
    // `CustName` is in the copy (a write) and in the export; `Region` only in
    // the export.
    assert_eq!(name.len(), 2, "{name:?}");
    assert!(name.iter().any(|(write, _)| *write), "{name:?}");
    assert_eq!(region.len(), 1, "{region:?}");
    assert!(!region[0].0, "{region:?}");
}

/// `BUFFER-COMPARE` reads only the fields that both records have by name: a
/// field that one side alone has gets no use from the statement.
#[test]
fn buffer_compare_is_a_use_of_the_common_fields_only() {
    let df = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
        ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 10\n\n\
        ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 20\n\n\
        ADD FIELD \"Balance\" OF \"customer\" AS decimal\n  ORDER 30\n\n\
        ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
        ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
        ADD FIELD \"Region\" OF \"ordhead\" AS character\n  ORDER 20\n\n.\n";
    let ws = Workspace::with_schema(
        df,
        &[(
            "a.p",
            "FIND FIRST customer NO-LOCK.\nFIND FIRST ordhead NO-LOCK.\n\
             BUFFER-COMPARE customer TO ordhead.\n",
        )],
    );
    let index = ws.index();
    let whole_rows = |table: &str, field: usize| -> usize {
        let usage = index
            .field_usage(
                &ws.schema,
                (ws.table(table), field),
                Window {
                    offset: 0,
                    limit: 100,
                },
            )
            .unwrap();
        usage
            .rows
            .rows
            .iter()
            .filter(|row| row.whole_record)
            .count()
    };
    // `customer`: CustName 0, Region 1, Balance 2. `ordhead`: OrdNum 0, Region 1.
    assert_eq!(whole_rows("customer", 1), 1, "Region is read on each side");
    assert_eq!(whole_rows("ordhead", 1), 1);
    assert_eq!(whole_rows("customer", 0), 0, "CustName is only in customer");
    assert_eq!(whole_rows("customer", 2), 0, "Balance is only in customer");
    assert_eq!(whole_rows("ordhead", 0), 0, "OrdNum is only in ordhead");
}

#[test]
fn the_index_report_names_the_unused_and_the_redundant_index() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n\
             FOR EACH customer NO-LOCK: END.\n",
        )],
        &[],
    );
    let index = ws.index();
    let report = index_report(&index, &ws.schema, None).unwrap();
    let customer = report
        .tables
        .iter()
        .find(|t| t.table == "customer")
        .expect("customer has findings");
    // `Region` is a leading part of `RegionName`: DF008's own answer.
    assert!(
        customer
            .redundant
            .iter()
            .any(|(name, other)| name == "Region" && other == "RegionName"),
        "{customer:?}"
    );
    assert!(
        customer.unused.contains(&"RegionName".to_string()),
        "{customer:?}"
    );
    assert!(
        !customer.unused.contains(&"CustName".to_string()),
        "{customer:?}"
    );
    assert_eq!(customer.whole_index.len(), 1, "{customer:?}");
}

#[test]
fn a_dynamic_query_is_a_gap_and_never_a_use() {
    let ws = Workspace::new(
        &[
            (
                "a.p",
                "FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n",
            ),
            (
                "c.p",
                "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\nh:QUERY-PREPARE(\"FOR EACH customer\").\n",
            ),
        ],
        &[],
    );
    let index = ws.index();
    let customer = ws.table("customer");
    let usage = index.index_usage(&ws.schema, customer).unwrap();
    // Nothing from `c.p` is a search of an index: the dynamic unit is listed
    // apart.
    let region = usage.indexes.iter().find(|i| i.name == "Region").unwrap();
    // The dynamic query may have searched it: its use is not known.
    assert_eq!(
        (region.searches, region.unused, region.use_unknown),
        (0, false, true),
        "{usage:?}"
    );
    assert!(
        usage.gaps.iter().any(|search| search.root.ends_with("c.p")),
        "{usage:?}"
    );
    assert!(
        usage.searches.iter().all(|s| s.root.ends_with("a.p")),
        "{usage:?}"
    );
}

/// A search whose index the model cannot name is no use of any index and no
/// proof that an index is idle: it is listed apart and counts for no index.
#[test]
fn a_search_with_an_unknown_access_is_no_use_of_any_index() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "FOR EACH customer NO-LOCK\n  WHERE customer.Region = \"x\" OR customer.CustName = \"y\":\nEND.\n\
             FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n",
        )],
        &[],
    );
    let index = ws.index();
    let usage = index.index_usage(&ws.schema, ws.table("customer")).unwrap();
    assert_eq!(usage.unknown.len(), 1, "{usage:?}");
    assert_eq!(usage.unknown[0].access.unknown, Some("multi-index"));
    assert_eq!(usage.known_searches, 1, "{usage:?}");
    let searches = |name: &str| {
        usage
            .indexes
            .iter()
            .find(|i| i.name == name)
            .unwrap()
            .searches
    };
    // Only the `FIND` chose an index.
    assert_eq!(searches("CustName"), 1, "{usage:?}");
    assert_eq!(searches("Region"), 0, "{usage:?}");
    assert_eq!(searches("RegionName"), 0, "{usage:?}");
}

/// A lint run with no rule that reads field facts keeps the table level only,
/// and the usage rows still hold the fields: the rows never read what the run
/// did not compute.
#[test]
fn a_lint_run_with_no_field_rule_still_gives_the_field_rows() {
    let tmp = tempfile::TempDir::new().unwrap();
    let root = tmp.path();
    fs::write(root.join("schema.df"), DF).unwrap();
    fs::write(
        root.join("oxabl.toml"),
        "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n",
    )
    .unwrap();
    let text = "FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustName = \"x\".\n";
    fs::write(root.join("a.p"), text).unwrap();
    let path = root.join("a.p");
    let (config, _) = PipelineConfig::resolve(&path, &ConfigOverrides::default());
    let real = RealFileSystem;
    let run = LintPipeline::new(&config, &real).with_usage(true);
    let handle = run.with_file(&path);
    let expansion = handle.expand(text);
    let result = handle.collect(&expansion);
    let usage = result.usage().expect("the run keeps rows");
    assert_eq!(usage.fields.len(), 1, "{usage:?}");
    assert!(usage.fields[0].write);
}

/// What a file whose text is not all known gives: a gap of the file, so the
/// index of the workspace never says an index is unused or a field unread on
/// the word of a file that may search it.
fn assert_file_gap(ws: &Workspace, root: &str, kind: &str, words: &str) {
    let index = ws.index();
    assert!(index.has_gaps(), "no gap: {words}");
    let customer = ws.table("customer");
    let usage = index.index_usage(&ws.schema, customer).unwrap();
    assert!(
        usage
            .gaps
            .iter()
            .any(|search| search.root.ends_with(root) && search.access.unknown == Some(kind)),
        "{usage:?}"
    );
    let field = index
        .field_usage(
            &ws.schema,
            (customer, 0),
            Window {
                offset: 0,
                limit: 100,
            },
        )
        .unwrap();
    assert!(
        field
            .gaps
            .iter()
            .any(|line| line.contains(words) && line.contains(root)),
        "{field:?}"
    );
}

#[test]
fn an_include_that_did_not_expand_is_a_gap_of_its_file() {
    let ws = Workspace::new(
        &[(
            "e.p",
            "{missing.i}\nFIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n",
        )],
        &[],
    );
    assert_file_gap(
        &ws,
        "e.p",
        "unexpanded-include",
        "an include did not expand",
    );
}

#[test]
fn a_parse_that_recovered_from_an_error_is_a_gap_of_its_file() {
    let ws = Workspace::new(
        &[(
            "r.p",
            "FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\nIF THEN ELSE (((.\n",
        )],
        &[],
    );
    assert_file_gap(
        &ws,
        "r.p",
        "recovered-parse",
        "the parse recovered from an error",
    );
}

#[test]
fn a_file_that_is_whole_makes_no_file_gap() {
    let ws = Workspace::new(
        &[(
            "w.p",
            "{ok.i}\nFIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n",
        )],
        &[("ok.i", "DISPLAY 1.\n")],
    );
    assert!(!ws.index().has_gaps());
}

#[test]
fn a_lint_run_makes_the_same_file_gaps() {
    let lost = Workspace::linted(
        &[(
            "e.p",
            "{missing.i}\nFIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n",
        )],
        &[],
    );
    assert_file_gap(
        &lost,
        "e.p",
        "unexpanded-include",
        "an include did not expand",
    );
    let recovered = Workspace::linted(
        &[(
            "r.p",
            "FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\nIF THEN ELSE (((.\n",
        )],
        &[],
    );
    assert_file_gap(
        &recovered,
        "r.p",
        "recovered-parse",
        "the parse recovered from an error",
    );
}

/// `FIND FIRST custo` compiles and reads `customer`: the name is no unknown,
/// so the usage answers count it.
#[test]
fn an_abbreviated_table_name_is_a_use_of_the_table() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "FIND FIRST custo WHERE custo.CustName = \"x\" NO-LOCK NO-ERROR.\n",
        )],
        &[],
    );
    let index = ws.index();
    let customer = ws.table("customer");
    assert_eq!(index.table_counts(customer).units, 1);
    assert_eq!(index.field_counts(customer, 0).units, 1, "CustName");
    let report = index_report(&index, &ws.schema, None).unwrap();
    let customer = report
        .tables
        .iter()
        .find(|t| t.table == "customer")
        .expect("customer is touched");
    assert!(
        !customer.unused.contains(&"CustName".to_string()),
        "the search of the abbreviated name chose CustName: {customer:?}"
    );
}

/// A new table that makes the written name ambiguous is found for a name
/// written as an abbreviation in a field qualifier or a `CREATE`, not only in
/// a read.
#[test]
fn a_new_table_finds_the_abbreviation_in_a_qualifier_and_a_create() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "FIND FIRST customer NO-LOCK.\nDISPLAY custo.CustName.\n\
             DO TRANSACTION: CREATE custo. END.\n",
        )],
        &[],
    );
    let found = ws.index().abbreviation_conflicts(
        &ws.schema,
        &[NewName {
            table: "custom".to_string(),
            field: None,
            sequence: false,
        }],
    );
    let kinds = describe(&ws, &found);
    assert_eq!(
        kinds,
        vec![
            (
                "a.p".to_string(),
                ConflictKind::Ambiguous,
                "custo".to_string()
            ),
            (
                "a.p".to_string(),
                ConflictKind::Ambiguous,
                "custo".to_string()
            ),
        ],
        "{found:?}"
    );
}

/// A buffer of a temp-table is no use of a database table whose name the
/// temp-table's name abbreviates.
#[test]
fn a_buffer_of_a_temp_table_is_no_table_name_row() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "DEFINE TEMP-TABLE custo NO-UNDO FIELD x AS CHARACTER.\n\
             DEFINE BUFFER bc FOR custo.\nFIND FIRST bc NO-LOCK NO-ERROR.\n",
        )],
        &[],
    );
    let found = ws.index().abbreviation_conflicts(
        &ws.schema,
        &[NewName {
            table: "custom".to_string(),
            field: None,
            sequence: false,
        }],
    );
    assert!(found.is_empty(), "{found:?}");
    assert_eq!(ws.index().table_counts(ws.table("customer")).units, 0);
}

fn index_states(usage: &oxabl_pipeline::usage::IndexUsage) -> Vec<(String, bool, bool)> {
    usage
        .indexes
        .iter()
        .map(|row| (row.name.clone(), row.unused, row.use_unknown))
        .collect()
}

const BY_NAME: &str = "FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n";
const DYNAMIC: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
                       h:QUERY-PREPARE(\"FOR EACH customer\").\n";

#[test]
fn an_index_that_no_search_chose_is_unused_only_when_every_search_is_known() {
    let customer = |ws: &Workspace| {
        let index = ws.index();
        index_states(&index.index_usage(&ws.schema, ws.table("customer")).unwrap())
    };
    let clean = customer(&Workspace::new(&[("a.p", BY_NAME)], &[]));
    assert_eq!(
        clean,
        [
            ("CustName".to_string(), false, false),
            ("Region".to_string(), true, false),
            ("RegionName".to_string(), true, false),
        ]
    );
    // A dynamic query in another file can have chosen any index.
    let gap = customer(&Workspace::new(&[("a.p", BY_NAME), ("c.p", DYNAMIC)], &[]));
    assert_eq!(
        gap,
        [
            ("CustName".to_string(), false, false),
            ("Region".to_string(), false, true),
            ("RegionName".to_string(), false, true),
        ]
    );
    // A search of this table whose index the model cannot name.
    let unknown = "FOR EACH customer NO-LOCK\n  WHERE customer.Region = \"x\" OR customer.CustName = \"y\":\nEND.\n";
    let unnamed = customer(&Workspace::new(&[("a.p", unknown)], &[]));
    assert!(
        unnamed
            .iter()
            .all(|(_, unused, unknown)| !unused && *unknown),
        "{unnamed:?}"
    );
}

#[test]
fn a_file_that_was_not_analysed_leaves_the_use_of_an_index_unknown() {
    let ws = Workspace::new(&[("a.p", BY_NAME)], &[]);
    let index = UsageIndex::build(
        ws.parts.clone(),
        vec![(
            "/w/broken.p".into(),
            "the file could not be read".to_string(),
        )],
    );
    let usage = index.index_usage(&ws.schema, ws.table("customer")).unwrap();
    let region = usage.indexes.iter().find(|i| i.name == "Region").unwrap();
    assert_eq!(
        (region.unused, region.use_unknown),
        (false, true),
        "{usage:?}"
    );
}

#[test]
fn the_index_report_lists_an_index_of_unknown_use_apart_from_an_unused_one() {
    let report = |programs: &[(&str, &str)]| {
        let ws = Workspace::new(programs, &[]);
        let report = index_report(&ws.index(), &ws.schema, None).unwrap();
        let text = report.render_text(&oxabl_pipeline::usage::PlaceLines::new(&|_| None));
        let json = report.to_json();
        let customer = report
            .tables
            .iter()
            .find(|t| t.table == "customer")
            .cloned();
        (customer, text, json)
    };
    let (clean, text, json) = report(&[("a.p", BY_NAME)]);
    let clean = clean.expect("customer has findings");
    assert_eq!(clean.unused, ["Region", "RegionName"]);
    assert!(clean.use_unknown.is_empty());
    assert!(text.contains("unused: Region"), "{text}");
    assert!(!text.contains("use not known"), "{text}");
    assert_eq!(json["tables"][0]["useUnknown"], serde_json::json!([]));

    let (gap, text, json) = report(&[("a.p", BY_NAME), ("c.p", DYNAMIC)]);
    let gap = gap.expect("customer has findings");
    assert!(gap.unused.is_empty(), "{gap:?}");
    assert_eq!(gap.use_unknown, ["Region", "RegionName"]);
    assert!(text.contains("use not known: Region"), "{text}");
    assert!(!text.contains("unused: Region"), "{text}");
    let table = json["tables"]
        .as_array()
        .unwrap()
        .iter()
        .find(|t| t["table"] == "customer")
        .unwrap();
    assert_eq!(table["unused"], serde_json::json!([]));
    assert_eq!(
        table["useUnknown"],
        serde_json::json!(["Region", "RegionName"])
    );
}

#[test]
fn a_table_that_a_unit_reads_only_through_a_parameter_buffer_is_used() {
    // The unit names the fields of `customer` and has no read of its own.
    let program = "DEFINE INPUT PARAMETER BUFFER bCust FOR customer.\nDISPLAY bCust.CustName.\n";
    let ws = Workspace::new(&[("a.p", program)], &[]);
    let index = ws.index();
    let counts = index.table_counts(ws.table("customer"));
    assert_eq!(
        (counts.units, counts.read, counts.write),
        (1, 1, 0),
        "{counts:?}"
    );
    assert_eq!(
        usage_line(&index, &ws.schema, ws.table("customer"), None).as_deref(),
        Some("Used in 1 unit: 1 read, 0 write (last workspace pass)")
    );
    // A unit that also searches the table is still one unit.
    let both = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
    let ws = Workspace::new(&[("a.p", both)], &[]);
    let counts = ws.index().table_counts(ws.table("customer"));
    assert_eq!(counts.units, 1);
}

/// A class whose base class is on no include path: its `customer` may be a
/// temp-table of the base class, so its search is no known search.
const UNREAD_BASE_REGION: &str = "CLASS web.H INHERITS OpenEdge.Web.WebHandler:\n  \
    METHOD PUBLIC VOID Run():\n    \
    FIND FIRST customer WHERE customer.Region = \"x\" NO-LOCK NO-ERROR.\n  END METHOD.\nEND CLASS.\n";

fn report_text(ws: &Workspace) -> String {
    let report = index_report(&ws.index(), &ws.schema, None).unwrap();
    report.render_text(&oxabl_pipeline::usage::PlaceLines::new(&|_| None))
}

#[test]
fn a_search_of_a_class_with_an_unread_base_class_leaves_the_index_it_chooses_unknown() {
    // `a.p` searches by `CustName`; only the class chooses `Region`.
    let ws = Workspace::new(&[("a.p", BY_NAME), ("H.cls", UNREAD_BASE_REGION)], &[]);
    let index = ws.index();
    let usage = index.index_usage(&ws.schema, ws.table("customer")).unwrap();
    let row = |name: &str| usage.indexes.iter().find(|i| i.name == name).unwrap();
    assert_eq!(row("CustName").searches, 1, "{usage:?}");
    let region = row("Region");
    assert_eq!(
        region.searches, 0,
        "the class's search is no known search: {usage:?}"
    );
    assert!(region.use_unknown && !region.unused, "{region:?}");
    // The search is listed apart, and no known search is the class's.
    assert!(
        usage
            .unknown
            .iter()
            .any(|s| s.root.ends_with("H.cls") && s.access.unknown == Some("unplaced-table")),
        "{usage:?}"
    );
    assert!(
        usage.searches.iter().all(|s| !s.root.ends_with("H.cls")),
        "{usage:?}"
    );
    // The class is a gap of the pass.
    let text = report_text(&ws);
    assert!(text.contains("use not known: Region"), "{text}");
    assert!(text.contains("H.cls: unknown-table"), "{text}");
}

/// The gap of a name that may be a table of the schema: a prefix of two
/// tables is no table, and a read of it can be a search of either.
const TWO_CUST_TABLES: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 10\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD INDEX \"CustName\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustName\" ASCENDING\n\n\
    ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD TABLE \"custtype\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"Code\" OF \"custtype\" AS character\n  ORDER 10\n\n.\n";

fn customer_states(ws: &Workspace) -> Vec<(String, bool, bool)> {
    let index = ws.index();
    index_states(&index.index_usage(&ws.schema, ws.table("customer")).unwrap())
}

/// A field, a table name or a join that a preprocessor value writes has no
/// place, so its row is dropped. It is no search: the search that holds it has
/// a place and a known index, so no index becomes unknown for it.
#[test]
fn a_name_that_a_preprocessor_value_writes_leaves_every_index_known() {
    for body in [
        "&SCOPED-DEFINE w customer.CustName = \"y\"\n\
         FIND FIRST customer WHERE {&w} NO-LOCK NO-ERROR.\n",
        "&SCOPED-DEFINE q FOR EACH customer WHERE customer.CustName = \"y\"\n\
         DEFINE QUERY qq FOR customer.\nOPEN QUERY qq {&q}.\n",
    ] {
        let ws = Workspace::new(&[("a.p", BY_NAME), ("m.p", body)], &[]);
        assert_eq!(
            customer_states(&ws),
            [
                ("CustName".to_string(), false, false),
                ("Region".to_string(), true, false),
                ("RegionName".to_string(), true, false),
            ],
            "{body}"
        );
        let text = report_text(&ws);
        assert!(text.contains("unused: Region"), "{body}: {text}");
        assert!(!text.contains("can search any index"), "{body}: {text}");
        let json = index_report(&ws.index(), &ws.schema, None)
            .unwrap()
            .to_json();
        assert_eq!(json["totalGaps"], 0, "{body}: {json}");
    }
}

/// The control: a whole statement that a preprocessor value writes is a search
/// with no place, and it can choose any index.
#[test]
fn a_search_that_a_preprocessor_value_writes_leaves_every_index_unknown() {
    let body = "&SCOPED-DEFINE body FIND FIRST customer WHERE customer.Region = \"x\" NO-LOCK.\n\
                {&body}\n";
    let ws = Workspace::new(&[("a.p", BY_NAME), ("m.p", body)], &[]);
    let states = customer_states(&ws);
    assert!(states.iter().any(|(_, _, unknown)| *unknown), "{states:?}");
    assert!(report_text(&ws).contains("m.p: unplaced"));
}

/// A field that a program names at run time is no search either: the report
/// lists it under no "can search any index" line.
#[test]
fn a_field_named_at_run_time_is_no_place_that_can_search_any_index() {
    let dynamic_field = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nFIND FIRST customer NO-LOCK.\n\
                         h = BUFFER customer:HANDLE.\n\
                         DISPLAY h:BUFFER-FIELD(\"Region\"):BUFFER-VALUE.\n";
    let ws = Workspace::new(&[("a.p", BY_NAME), ("d.p", dynamic_field)], &[]);
    let text = report_text(&ws);
    assert!(text.contains("unused: Region"), "{text}");
    assert!(!text.contains("can search any index"), "{text}");
    assert!(!text.contains("dynamic-field"), "{text}");
}

#[test]
fn a_table_name_that_the_schema_cannot_have_leaves_every_index_known() {
    // `widget` is no table and no prefix of one, and `otherdb.widget` names
    // a table of another database: neither can be a search of `customer`.
    for other in [
        "FIND FIRST widget NO-LOCK NO-ERROR.\n",
        "FIND FIRST otherdb.widget NO-LOCK NO-ERROR.\n",
    ] {
        let ws = Workspace::new(&[("a.p", BY_NAME), ("other.p", other)], &[]);
        assert_eq!(
            customer_states(&ws),
            [
                ("CustName".to_string(), false, false),
                ("Region".to_string(), true, false),
                ("RegionName".to_string(), true, false),
            ],
            "{other}"
        );
        let text = report_text(&ws);
        assert!(text.contains("unused: Region"), "{other}: {text}");
        assert!(!text.contains("unknown-table"), "{other}: {text}");
    }
}

#[test]
fn a_table_name_that_may_be_a_table_of_the_schema_leaves_every_index_unknown() {
    // The control of the test above: `cust` abbreviates two tables, so it is
    // no table, and it may be a search of either.
    let known = Workspace::with_schema(TWO_CUST_TABLES, &[("a.p", BY_NAME)]);
    assert_eq!(
        customer_states(&known),
        [
            ("CustName".to_string(), false, false),
            ("Region".to_string(), true, false),
        ]
    );
    let ambiguous = Workspace::with_schema(
        TWO_CUST_TABLES,
        &[
            ("a.p", BY_NAME),
            ("other.p", "FIND FIRST cust NO-LOCK NO-ERROR.\n"),
        ],
    );
    assert_eq!(
        customer_states(&ambiguous),
        [
            ("CustName".to_string(), false, false),
            ("Region".to_string(), false, true),
        ]
    );
    let text = report_text(&ambiguous);
    assert!(text.contains("other.p: unknown-table"), "{text}");
}

/// A class with a superclass that is not read: the name of a schema table is
/// no known use of that table, because it can be a temp-table of the
/// superclass. The place is kept with its gap.
#[test]
fn a_field_that_only_a_class_with_an_unread_base_names_is_no_known_use() {
    let class = "CLASS H INHERITS Missing.Base:\n  METHOD PUBLIC VOID Show():\n    \
                 DISPLAY customer.Region.\n  END METHOD.\nEND CLASS.\n";
    let ws = Workspace::new(&[("H.cls", class)], &[]);
    let usage = ws
        .index()
        .field_usage(
            &ws.schema,
            (ws.table("customer"), 1),
            Window {
                offset: 0,
                limit: 100,
            },
        )
        .unwrap();
    assert_eq!(usage.field, "Region");
    assert_eq!(usage.rows.total, 0, "{usage:?}");
    assert!(
        usage
            .gaps
            .iter()
            .any(|line| line.contains("could not place")),
        "{usage:?}"
    );
    // The control: the same use in a class that inherits nothing is known.
    let plain = "CLASS H:\n  METHOD PUBLIC VOID Show():\n    DISPLAY customer.Region.\n  \
                 END METHOD.\nEND CLASS.\n";
    let ws = Workspace::new(&[("H.cls", plain)], &[]);
    let usage = ws
        .index()
        .field_usage(
            &ws.schema,
            (ws.table("customer"), 1),
            Window {
                offset: 0,
                limit: 100,
            },
        )
        .unwrap();
    assert_eq!(usage.rows.total, 1, "{usage:?}");
    assert!(usage.gaps.is_empty(), "{usage:?}");
}

/// The whole-record statements of such a class are no known use either: a
/// `BUFFER-COPY` or an `EXPORT` of `customer` is a use of its fields only if
/// the superclass defines no record of that name.
#[test]
fn a_record_that_only_a_class_with_an_unread_base_names_is_no_known_use() {
    let body = "  DEFINE TEMP-TABLE tt FIELD Region AS CHARACTER.\n  \
                METHOD PUBLIC VOID Go():\n    BUFFER-COPY customer TO tt.\n    \
                EXPORT customer.\n  END METHOD.\nEND CLASS.\n";
    let usage_of = |header: &str| {
        let class = format!("{header}\n{body}");
        let ws = Workspace::new(&[("K.cls", &class)], &[]);
        ws.index()
            .field_usage(
                &ws.schema,
                (ws.table("customer"), 1),
                Window {
                    offset: 0,
                    limit: 100,
                },
            )
            .unwrap()
    };
    let usage = usage_of("CLASS K INHERITS Missing.Base:");
    assert_eq!(usage.field, "Region");
    assert_eq!(usage.rows.total, 0, "{usage:?}");
    assert!(
        usage
            .gaps
            .iter()
            .any(|line| line.contains("could not place")),
        "{usage:?}"
    );
    // The control: the same statements in a class that inherits nothing are
    // two known uses, and there is no gap.
    let usage = usage_of("CLASS K:");
    assert_eq!(usage.rows.total, 2, "{usage:?}");
    assert!(usage.gaps.is_empty(), "{usage:?}");
}

/// The field set of a whole-record write with an `EXCEPT` list names the
/// fields that the list leaves out, so the table answer does not say that the
/// statement writes them.
#[test]
fn the_field_set_of_a_whole_record_write_names_what_its_except_list_leaves_out() {
    let ws = Workspace::new(
        &[(
            "a.p",
            "FIND FIRST customer EXCLUSIVE-LOCK.\nIMPORT customer EXCEPT Region.\n",
        )],
        &[],
    );
    let usage = ws
        .index()
        .table_usage(
            &ws.schema,
            ws.table("customer"),
            Window {
                offset: 0,
                limit: 100,
            },
        )
        .unwrap();
    let sets: Vec<_> = usage
        .units
        .rows
        .iter()
        .flat_map(|unit| &unit.effects)
        .filter(|effect| effect.operation == "update")
        .filter_map(|effect| effect.fields.clone())
        .collect();
    assert_eq!(sets.len(), 1, "{sets:?}");
    assert!(sets[0].all_written, "{sets:?}");
    assert_eq!(sets[0].except, ["Region"], "{sets:?}");
}
