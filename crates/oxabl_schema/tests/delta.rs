//! The `UPDATE`, `RENAME` and `DROP` directives of a `.df`, applied by the
//! loader in file order. All inline inputs are synthetic.

use std::path::{Path, PathBuf};

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan, Severity};
use oxabl_schema::{Schema, SchemaLoader, Table, fold_atom};
use oxabl_workspace::InMemoryFileSystem;

fn load_all(files: &[&str]) -> (Schema, Vec<Diagnostic>) {
    let mut fs = InMemoryFileSystem::new();
    let mut paths = Vec::new();
    for (at, text) in files.iter().enumerate() {
        let path = PathBuf::from(format!("/f{at}.df"));
        fs.insert(path.clone(), (*text).to_string());
        paths.push(path);
    }
    SchemaLoader::load_files(&paths, &fs)
}

/// A load that must raise no diagnostic.
fn load_clean(files: &[&str]) -> Schema {
    let (schema, diagnostics) = load_all(files);
    assert_eq!(diagnostics, [], "unexpected diagnostics");
    schema
}

const BASE: &str = r#"
ADD SEQUENCE "seq"
  INITIAL 1
  INCREMENT 1
  CYCLE-ON-LIMIT no

ADD TABLE "t"
  AREA "Data"
  LABEL "Old"
  DESCRIPTION "old description"
  VALEXP "TRUE"
  VALMSG "old message"
  TABLE-TRIGGER "CREATE" NO-OVERRIDE PROCEDURE "cr.p" CRC "?"
  TABLE-TRIGGER "DELETE" NO-OVERRIDE PROCEDURE "del.p" CRC "?"

ADD FIELD "a" OF "t" AS character
  FORMAT "x(8)"
  LABEL "A"
  MANDATORY
  CASE-SENSITIVE
  FIELD-TRIGGER "Assign" OVERRIDE PROCEDURE "as.p" CRC "?"

ADD FIELD "b" OF "t" AS integer
  FORMAT ">9"

ADD INDEX "ia" ON "t"
  UNIQUE
  PRIMARY
  INDEX-FIELD "a" ASCENDING
  INDEX-FIELD "b" DESCENDING

ADD INDEX "ib" ON "t"
  INDEX-FIELD "b" ASCENDING

ADD TABLE "other"
  AREA "Data"
"#;

fn with(delta: &str) -> Schema {
    load_clean(&[BASE, delta])
}

/// The offsets of `needle` in `text`, as the span of a directive.
fn span_of(text: &str, needle: &str) -> Span {
    let start = text.find(needle).expect("the text has the needle");
    Span {
        start: u32::try_from(start).unwrap(),
        end: u32::try_from(start + needle.len()).unwrap(),
    }
}

fn warnings_of(diagnostics: &[Diagnostic]) -> Vec<(&str, Span)> {
    diagnostics
        .iter()
        .filter(|d| d.code.0 == "SCHEMA0020")
        .map(|d| (d.message.as_str(), d.span.span))
        .collect()
}

#[test]
fn update_table_sets_what_it_writes_and_keeps_the_rest() {
    let schema = with(
        r#"UPDATE TABLE "t"
  LABEL "New"
  DESCRIPTION ?
  VALEXP ?
  VALMSG ""
  CATEGORY "Archive"
  FROZEN
"#,
    );
    let t = schema.table("t").expect("t");
    assert_eq!(t.label.as_deref(), Some("New"));
    assert_eq!(t.description, None, "`?` clears");
    assert_eq!(t.valexp, None, "`?` clears");
    assert_eq!(t.valmsg, None, "an empty string clears");
    assert_eq!(t.category.as_deref(), Some("Archive"));
    assert!(t.frozen);
    assert_eq!(t.area.as_deref(), Some("Data"), "not written, so kept");
    assert_eq!(t.triggers.len(), 2);
    assert_eq!(t.fields.len(), 2);
}

#[test]
fn update_field_sets_what_it_writes_and_keeps_the_rest() {
    let schema = with(
        r#"UPDATE FIELD "a" OF "t"
  FORMAT "x(20)"
  LABEL ?
  NULL-ALLOWED
  NOT-CASE-SENSITIVE
  MAX-WIDTH 40
  COLUMN-LABEL "Col"
  VIEW-AS "combo-box"
"#,
    );
    let a = schema.table("t").and_then(|t| t.field("a")).expect("a");
    assert_eq!(a.format.as_deref(), Some("x(20)"));
    assert_eq!(a.label, None);
    assert!(!a.mandatory && !a.case_sensitive);
    assert_eq!(a.max_width, Some(40));
    assert_eq!(a.column_label.as_deref(), Some("Col"));
    assert!(
        a.extras
            .iter()
            .any(|(k, v)| *k == fold_atom("VIEW-AS") && v == "combo-box")
    );
    assert_eq!(a.triggers().len(), 1, "the trigger stays");
}

#[test]
fn update_field_keeps_a_quoted_question_mark_apart_from_the_unknown_value() {
    let schema = with("UPDATE FIELD \"b\" OF \"t\"\n  INITIAL \"?\"\n");
    let b = schema.table("t").and_then(|t| t.field("b")).expect("b");
    assert_eq!(b.initial.as_deref(), Some("?"));
    assert!(!b.initial_is_unknown());
    let schema = load_clean(&[
        BASE,
        "UPDATE FIELD \"b\" OF \"t\"\n  INITIAL \"?\"\n",
        "UPDATE FIELD \"b\" OF \"t\"\n  INITIAL ?\n",
    ]);
    let b = schema.table("t").and_then(|t| t.field("b")).expect("b");
    assert!(b.initial_is_unknown());
}

#[test]
fn update_index_sets_its_attributes() {
    let schema = with("UPDATE INDEX \"ib\" ON \"t\"\n  WORD\n  DESCRIPTION \"by b\"\n");
    let ib = schema
        .table("t")
        .and_then(|t| t.get_index(&fold_atom("ib")))
        .expect("ib");
    assert!(ib.word);
    assert_eq!(ib.description.as_deref(), Some("by b"));
    assert!(!ib.primary, "not written, so kept");
}

#[test]
fn update_index_accepts_of_and_on() {
    for word in ["ON", "OF"] {
        let schema = with(&format!("UPDATE INDEX \"ib\" {word} \"t\"\n  WORD\n"));
        let ib = schema
            .table("t")
            .and_then(|t| t.get_index(&fold_atom("ib")))
            .expect("ib");
        assert!(ib.word, "{word}");
    }
}

#[test]
fn update_primary_index_clears_the_primary_of_the_others() {
    let schema = with("UPDATE PRIMARY INDEX \"ib\" ON \"t\"\n");
    let t = schema.table("t").expect("t");
    let primary: Vec<_> = t
        .indexes
        .iter()
        .filter(|i| i.primary)
        .map(|i| i.display_name.as_str())
        .collect();
    assert_eq!(primary, ["ib"]);
}

#[test]
fn update_inactive_index_makes_it_inactive() {
    let schema = with("UPDATE INACTIVE INDEX \"ib\" OF \"t\"\n");
    let t = schema.table("t").expect("t");
    let inactive: Vec<_> = t
        .indexes
        .iter()
        .filter(|i| i.inactive)
        .map(|i| i.display_name.as_str())
        .collect();
    assert_eq!(inactive, ["ib"]);
    assert!(t.indexes.iter().any(|i| i.primary), "the primary stays");
}

#[test]
fn update_sequence_sets_what_it_writes() {
    let schema =
        with("UPDATE SEQUENCE \"seq\"\n  INCREMENT 5\n  MAX-VAL 900\n  CYCLE-ON-LIMIT yes\n");
    let seq = schema.sequence("seq").expect("seq");
    assert_eq!(
        (seq.initial, seq.increment, seq.max_val),
        (Some(1), Some(5), Some(900))
    );
    assert!(seq.cycle_on_limit);
    let schema = with("UPDATE SEQUENCE \"seq\"\n  INCREMENT ?\n");
    assert_eq!(schema.sequence("seq").expect("seq").increment, None);
}

#[test]
fn rename_table_moves_the_name_and_keeps_the_object() {
    let schema = with("RENAME TABLE \"t\" TO \"Renamed\"\n");
    assert!(schema.table("t").is_none());
    let renamed = schema.table("renamed").expect("renamed");
    assert_eq!(renamed.display_name, "Renamed");
    assert_eq!(renamed.fields.len(), 2);
    assert_eq!(schema.len(), 2);
    // Lookups by abbreviation see the new name.
    assert!(schema.resolve_table(&fold_atom("renam")).is_some());
    assert!(schema.resolve_table(&fold_atom("t")).is_none());
}

#[test]
fn rename_table_keeps_the_dump_name_it_had() {
    // OpenEdge fills a missing `DUMP-NAME` with the table's name when it loads
    // the table, and a rename leaves it (step RN02). A table that sets one
    // keeps that one.
    let schema = load_clean(&[
        "ADD TABLE \"ta\"\nADD TABLE \"tn\"\n  DUMP-NAME \"dumpn\"\n",
        "RENAME TABLE \"ta\" TO \"tb\"\nRENAME TABLE \"tn\" TO \"tm\"\n",
    ]);
    assert_eq!(
        schema.table("tb").expect("tb").dump_name.as_deref(),
        Some("ta")
    );
    assert_eq!(
        schema.table("tm").expect("tm").dump_name.as_deref(),
        Some("dumpn")
    );
    let update = load_clean(&[
        "ADD TABLE \"ta\"\n",
        "RENAME TABLE \"ta\" TO \"tb\"\nUPDATE TABLE \"tb\"\n  DUMP-NAME \"tb\"\n",
    ]);
    assert_eq!(
        update.table("tb").expect("tb").dump_name.as_deref(),
        Some("tb")
    );
}

#[test]
fn rename_field_also_renames_the_index_components() {
    let schema = with("RENAME FIELD \"b\" OF \"t\" TO \"Bee\"\n");
    let t = schema.table("t").expect("t");
    assert!(t.field("b").is_none());
    assert_eq!(t.field("bee").expect("bee").display_name, "Bee");
    for index in &t.indexes {
        assert!(
            index.fields.iter().all(|part| part.name != fold_atom("b")),
            "{index:?}"
        );
    }
    let ia = t.get_index(&fold_atom("ia")).expect("ia");
    let parts: Vec<_> = ia.fields.iter().map(|p| p.display_name.as_str()).collect();
    assert_eq!(parts, ["a", "Bee"]);
    assert!(!ia.fields[1].ascending, "the direction stays");
}

#[test]
fn rename_index_and_sequence_change_only_the_name() {
    let schema =
        with("RENAME INDEX \"ib\" TO \"Second\" ON \"t\"\nRENAME SEQUENCE \"seq\" TO \"Next\"\n");
    let t = schema.table("t").expect("t");
    assert!(t.get_index(&fold_atom("ib")).is_none());
    let second = t.get_index(&fold_atom("second")).expect("second");
    assert_eq!(second.display_name, "Second");
    assert_eq!(second.fields.len(), 1);
    assert!(schema.sequence("seq").is_none());
    let next = schema.sequence("next").expect("next");
    assert_eq!(
        (next.display_name.as_str(), next.initial),
        ("Next", Some(1))
    );
    assert_eq!(schema.sequence_count(), 1);
}

#[test]
fn drop_removes_each_kind_of_object() {
    // `ic` stays: OpenEdge refuses to drop the last index that is not a word index.
    let schema = with(
        "ADD INDEX \"ic\" ON \"t\"\n  INDEX-FIELD \"a\" ASCENDING\n\
         DROP INDEX \"ib\" ON \"t\"\nDROP INDEX \"ia\" ON \"t\"\nDROP FIELD \"b\" OF \"t\"\n\
         DROP TABLE \"other\"\nDROP SEQUENCE \"seq\"\n",
    );
    assert_eq!(schema.len(), 1);
    assert_eq!(schema.sequence_count(), 0);
    assert!(schema.table("other").is_none());
    let t = schema.table("t").expect("t");
    assert!(t.field("b").is_none() && t.field("a").is_some());
    assert_eq!(t.indexes.len(), 1);
    assert!(
        t.indexes[0].primary,
        "the primary index went, `ic` takes its place"
    );
    // The ids are dense after the drop, and every name leads to its table.
    for (id, table) in schema.tables() {
        assert_eq!(schema.table_id(&table.name), Some(id));
        assert_eq!(schema.get_by_id(id).map(|t| &t.name), Some(&table.name));
    }
}

#[test]
fn a_dropped_table_can_be_declared_again_in_the_same_file() {
    let schema = with("DROP TABLE \"other\"\nADD TABLE \"other\"\n  AREA \"Fresh\"\n");
    assert_eq!(schema.len(), 2);
    assert_eq!(
        schema.table("other").and_then(|t| t.area.as_deref()),
        Some("Fresh")
    );
}

#[test]
fn table_trigger_delete_removes_that_trigger_only() {
    let schema = with("UPDATE TABLE \"t\"\n  TABLE-TRIGGER \"DELETE\" DELETE\n");
    let events: Vec<_> = schema
        .table("t")
        .expect("t")
        .triggers
        .iter()
        .map(|t| t.event.as_str())
        .collect();
    assert_eq!(events, ["CREATE"]);
}

#[test]
fn a_trigger_with_a_procedure_replaces_the_trigger_of_its_event() {
    let schema = with(
        "UPDATE TABLE \"t\"\n  TABLE-TRIGGER \"create\" OVERRIDE PROCEDURE \"new.p\" CRC \"7\"\n",
    );
    let triggers = &schema.table("t").expect("t").triggers;
    assert_eq!(triggers.len(), 2);
    let create = &triggers[0];
    assert_eq!(create.procedure.as_deref(), Some("new.p"));
    assert!(create.overridable);
    assert_eq!(create.crc.as_deref(), Some("7"));
}

#[test]
fn field_trigger_delete_removes_the_trigger_and_the_empty_details() {
    let schema = with("UPDATE FIELD \"a\" OF \"t\"\n  FIELD-TRIGGER \"Assign\" DELETE\n");
    let a = schema.table("t").and_then(|t| t.field("a")).expect("a");
    assert!(a.triggers().is_empty());
    assert!(a.details.is_none(), "nothing else is in the details");
}

#[test]
fn a_directive_on_an_object_of_an_earlier_file_applies_in_a_later_one() {
    let schema = load_clean(&[
        BASE,
        "RENAME TABLE \"t\" TO \"u\"\n",
        "UPDATE FIELD \"a\" OF \"u\"\n  LABEL \"Third file\"\nDROP INDEX \"ib\" ON \"u\"\n",
    ]);
    let u = schema.table("u").expect("u");
    assert_eq!(
        u.field("a").and_then(|f| f.label.as_deref()),
        Some("Third file")
    );
    assert_eq!(u.indexes.len(), 1);
}

#[test]
fn a_field_before_its_table_in_one_file_still_loads() {
    let schema = load_clean(&[
        "ADD FIELD \"f\" OF \"late\" AS integer\nADD INDEX \"i\" ON \"late\"\n  INDEX-FIELD \"f\" ASCENDING\n\
         ADD TABLE \"late\"\n  AREA \"Data\"\n",
    ]);
    let late = schema.table("late").expect("late");
    assert_eq!((late.fields.len(), late.indexes.len()), (1, 1));
}

#[test]
fn a_field_before_its_table_waits_across_a_change() {
    let schema = load_clean(&[
        "ADD TABLE \"first\"\nADD FIELD \"f\" OF \"later\" AS integer\n\
         RENAME TABLE \"first\" TO \"second\"\nADD TABLE \"later\"\n",
    ]);
    assert_eq!(schema.table("later").expect("later").fields.len(), 1);
    assert!(schema.table("second").is_some());
}

#[test]
fn a_field_of_a_table_that_never_comes_is_still_the_loaders_error() {
    let (_, diagnostics) = load_all(&[
        "ADD TABLE \"t\"\nRENAME TABLE \"t\" TO \"u\"\nADD FIELD \"f\" OF \"nowhere\" AS integer\n",
    ]);
    let errors: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .map(|d| d.code.0)
        .collect();
    assert_eq!(errors, ["SCHEMA0001"]);
}

#[test]
fn a_field_before_a_change_and_the_table_of_an_earlier_file_is_kept() {
    // The field comes before the change and before the `ADD TABLE` that
    // replaces the table of the first file: it belongs to the new table.
    let first = "ADD TABLE \"t\"\nADD FIELD \"old\" OF \"t\" AS integer\nADD TABLE \"other\"\n";
    let second = "ADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n\
                  UPDATE TABLE \"other\"\n  LABEL \"x\"\nADD TABLE \"t\"\n  AREA \"Data\"\n";
    let (schema, diagnostics) = load_all(&[first, second]);
    let t = schema.table("t").expect("t");
    let fields: Vec<_> = t.fields.iter().map(|f| f.name.to_string()).collect();
    assert_eq!(fields, ["f"], "{diagnostics:#?}");
    assert_eq!(t.indexes.len(), 1);
    let errors = diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .count();
    assert_eq!(errors, 0, "{diagnostics:#?}");
}

#[test]
fn a_table_the_file_adds_and_renames_stays_declared_by_the_file() {
    let text = "ADD TABLE \"a\"\nADD FIELD \"f\" OF \"a\" AS integer\nRENAME TABLE \"a\" TO \"b\"\n\
                ADD TABLE \"c\"\n";
    let read = SchemaLoader::load_file_after(text, FileId::new(1), Schema::empty());
    assert_eq!(read.skipped.len(), 0);
    assert_eq!(read.extended, []);
    let table = read.schema.table("b").expect("b");
    assert_eq!(table.fields.len(), 1);
    assert_eq!(table.source.span, span_of(text, "\"a\""));
}

#[test]
fn a_table_of_an_earlier_file_that_a_file_renames_is_extended() {
    let read = SchemaLoader::load_file_after(
        "RENAME TABLE \"t\" TO \"u\"\n",
        FileId::new(2),
        SchemaLoader::load_file_after(BASE, FileId::new(1), Schema::empty()).folded,
    );
    assert_eq!(read.extended.len(), 1);
    assert!(read.schema.table("u").is_some());
}

#[test]
fn update_database_is_a_directive_that_changes_nothing() {
    let dump = format!("UPDATE DATABASE \"?\"\n\n{BASE}");
    let (schema, diagnostics) = load_all(&[&dump]);
    assert_eq!(diagnostics, []);
    assert_eq!(schema.table("t").expect("t").fields.len(), 2);
    let read = SchemaLoader::load_file_after(&dump, FileId::new(1), Schema::empty());
    assert_eq!(read.skipped.len(), 0);
    assert_eq!(read.diagnostics, []);
    assert!(!read.needs_earlier);
    assert_eq!(read.schema.len(), 2);
}

/// A directive that cannot apply: the warning is at the directive, and the
/// schema is the one the file would give without it.
#[track_caller]
fn cannot_apply(delta: &str, directive: &str, reason: &str) {
    let (changed, diagnostics) = load_all(&[BASE, delta]);
    let (unchanged, _) = load_all(&[BASE]);
    let warnings = warnings_of(&diagnostics);
    // The delta starts at byte 0 of its own file, and the span is the whole
    // directive.
    let [(message, span)] = warnings.as_slice() else {
        panic!("one SCHEMA0020 for {directive}: {diagnostics:#?}");
    };
    assert_eq!(*span, span_of(delta, directive), "{message}");
    assert!(message.contains(reason), "{message}");
    assert!(
        diagnostics.iter().all(|d| d.severity != Severity::Error),
        "{diagnostics:#?}"
    );
    assert_eq!(dump(&changed), dump(&unchanged), "nothing changes: {delta}");
}

#[test]
fn a_directive_that_cannot_apply_warns_at_its_span_and_changes_nothing() {
    cannot_apply(
        "DROP TABLE \"nothere\"\n",
        "DROP TABLE \"nothere\"",
        "no such table",
    );
    cannot_apply(
        "UPDATE TABLE \"nothere\"\n  LABEL \"x\"\n",
        "UPDATE TABLE \"nothere\"\n  LABEL \"x\"",
        "no such table",
    );
    cannot_apply(
        "DROP FIELD \"nofield\" OF \"t\"\n",
        "DROP FIELD \"nofield\" OF \"t\"",
        "no such field",
    );
    cannot_apply(
        "UPDATE FIELD \"nofield\" OF \"nothere\"\n  LABEL \"x\"\n",
        "UPDATE FIELD \"nofield\" OF \"nothere\"\n  LABEL \"x\"",
        "no table `nothere`",
    );
    cannot_apply(
        "RENAME TABLE \"t\" TO \"other\"\n",
        "RENAME TABLE \"t\" TO \"other\"",
        "table `other` exists",
    );
    cannot_apply(
        "RENAME FIELD \"a\" OF \"t\" TO \"B\"\n",
        "RENAME FIELD \"a\" OF \"t\" TO \"B\"",
        "field `B` exists",
    );
    cannot_apply(
        "RENAME INDEX \"ia\" TO \"IB\" ON \"t\"\n",
        "RENAME INDEX \"ia\" TO \"IB\" ON \"t\"",
        "index `IB` exists",
    );
    cannot_apply(
        "RENAME SEQUENCE \"nothere\" TO \"x\"\n",
        "RENAME SEQUENCE \"nothere\" TO \"x\"",
        "no such sequence",
    );
    cannot_apply(
        "DROP INDEX \"noindex\" ON \"t\"\n",
        "DROP INDEX \"noindex\" ON \"t\"",
        "no such index",
    );
}

#[test]
fn dropping_a_field_that_the_primary_index_uses_is_refused() {
    // OpenEdge: "must change Prime-Index before deleting primary Index".
    cannot_apply(
        "DROP FIELD \"b\" OF \"t\"\n",
        "DROP FIELD \"b\" OF \"t\"",
        "primary index `ia` uses it",
    );
}

#[test]
fn dropping_a_field_drops_each_index_that_uses_it() {
    // OpenEdge drops the indexes with the field, with no `DROP INDEX` before it.
    // `ia` and `ib` use `b`; `ic` is primary and does not.
    let schema = with(
        "ADD INDEX \"ic\" ON \"t\"\n  INDEX-FIELD \"a\" ASCENDING\n\
         UPDATE PRIMARY INDEX \"ic\" ON \"t\"\nDROP FIELD \"b\" OF \"t\"\n",
    );
    let t = schema.table("t").expect("t");
    assert!(t.field("b").is_none());
    let names: Vec<&str> = t.indexes.iter().map(|i| i.display_name.as_str()).collect();
    assert_eq!(names, ["ic"]);
    assert!(t.indexes[0].primary);
}

#[test]
fn a_field_is_dropped_after_the_index_that_used_it() {
    // The order of an incremental dump: the index goes first.
    let schema = with(
        "ADD INDEX \"ic\" ON \"t\"\n  INDEX-FIELD \"a\" ASCENDING\n\
         DROP INDEX \"ib\" ON \"t\"\nDROP INDEX \"ia\" ON \"t\"\nDROP FIELD \"b\" OF \"t\"\n",
    );
    assert!(schema.table("t").expect("t").field("b").is_none());
}

#[test]
fn a_form_the_parser_does_not_read_is_reported_and_skipped() {
    let delta = "CHANGE TABLE \"t\"\n  LABEL \"x\"\nUPDATE FIELD \"a\" OF \"t\" AS integer\n";
    let (schema, diagnostics) = load_all(&[BASE, delta]);
    let warnings = warnings_of(&diagnostics);
    assert_eq!(warnings.len(), 2, "{diagnostics:#?}");
    assert_eq!(
        warnings[0].1,
        span_of(delta, "CHANGE TABLE \"t\"\n  LABEL \"x\"")
    );
    let a = schema.table("t").and_then(|t| t.field("a")).expect("a");
    assert_eq!(a.data_type, oxabl_schema::SchemaType::Character);
    assert_eq!(schema.table("t").expect("t").label.as_deref(), Some("Old"));
}

#[test]
fn a_change_that_names_an_object_after_it_is_added_applies() {
    let schema = with(
        "ADD TABLE \"n\"\nADD FIELD \"x\" OF \"n\" AS integer\n\nUPDATE FIELD \"x\" OF \"n\"\n  FORMAT \">9\"\n",
    );
    let x = schema.table("n").and_then(|t| t.field("x")).expect("x");
    assert_eq!(x.format.as_deref(), Some(">9"));
}

// ---------------------------------------------------------------------------
// `load(a, delta) == load(b)` for each pair of the fixtures
// ---------------------------------------------------------------------------

fn span_zero() -> FileSpan {
    FileSpan {
        file: FileId::UNKNOWN,
        span: Span { start: 0, end: 0 },
    }
}

/// What a reader of the schema sees, with no span and no file id, the tables,
/// fields, indexes and sequences each in name order.
///
/// `MAX-WIDTH` is left out: a full dump never writes it, because OpenEdge
/// derives it from the format, and an incremental dump writes it for each
/// field that it adds or changes.
fn dump(schema: &Schema) -> String {
    let mut tables: Vec<Table> = schema
        .tables()
        .map(|(_, table)| {
            let mut table = table.clone();
            table.source = span_zero();
            for field in &mut table.fields {
                field.source = span_zero();
                field.max_width = None;
            }
            for index in &mut table.indexes {
                index.source = span_zero();
            }
            table.fields.sort_by_key(|f| f.name.to_string());
            table.indexes.sort_by_key(|i| i.name.to_string());
            table
        })
        .collect();
    tables.sort_by_key(|t| t.name.to_string());
    let mut sequences: Vec<_> = schema.sequences().cloned().collect();
    for sequence in &mut sequences {
        sequence.source = span_zero();
    }
    sequences.sort_by_key(|s| s.name.to_string());
    format!("{tables:#?}\n{sequences:#?}")
}

fn read(path: &Path) -> String {
    std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))
}

#[test]
fn a_full_dump_and_its_delta_give_the_later_full_dump() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("fixtures/delta");
    let mut pairs: Vec<PathBuf> = std::fs::read_dir(&root)
        .expect("fixtures/delta")
        .map(|e| e.expect("entry").path())
        .filter(|p| p.is_dir())
        .collect();
    pairs.sort();
    assert!(pairs.len() >= 4, "{pairs:?}");
    let mut wrong = Vec::new();
    for pair in pairs {
        let name = pair
            .file_name()
            .expect("a name")
            .to_string_lossy()
            .into_owned();
        let (a, delta, b) = (
            read(&pair.join("a.df")),
            read(&pair.join("delta.df")),
            read(&pair.join("b.df")),
        );
        let (folded, diagnostics) = load_all(&[&a, &delta]);
        let (later, later_diagnostics) = load_all(&[&b]);
        if !diagnostics.is_empty() || !later_diagnostics.is_empty() {
            wrong.push(format!(
                "{name}: diagnostics {diagnostics:?} {later_diagnostics:?}"
            ));
        }
        if dump(&folded) != dump(&later) {
            wrong.push(format!("{name}: the folded schema is not the later one"));
        }
        // The delta does something: the first file alone is another schema.
        let (first, _) = load_all(&[&a]);
        if dump(&first) == dump(&later) {
            wrong.push(format!("{name}: the delta changes nothing"));
        }
    }
    assert_eq!(wrong, Vec::<String>::new());
}
