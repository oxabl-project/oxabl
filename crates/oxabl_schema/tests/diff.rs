//! The structural diff of two schemas: each kind of change, renames from
//! hints, the hints that are refused, and the attribute table. All inputs are
//! synthetic, except the pair of `.df` files that a rename file belongs to.

use std::path::PathBuf;

use oxabl_common::Severity;
use oxabl_schema::{
    AttrClass, DeltaError, DeltaOptions, ObjectChange, PrintOptions, RenameHints, Schema,
    SchemaDiff, SchemaLoader, diff, read_rename_hints, write_delta_with,
};
use oxabl_workspace::InMemoryFileSystem;

fn load(text: &str) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/a.df"), text.to_string());
    let (schema, diagnostics) =
        SchemaLoader::load_files_without_metaschema(&[PathBuf::from("/a.df")], &fs);
    assert!(
        diagnostics.iter().all(|d| d.severity != Severity::Error),
        "{diagnostics:#?}"
    );
    schema
}

fn plain(a: &str, b: &str) -> SchemaDiff {
    diff(&load(a), &load(b), &RenameHints::default())
}

fn hinted(a: &str, b: &str, hints: &str) -> SchemaDiff {
    let (parsed, problems) = read_rename_hints(hints);
    assert!(problems.is_empty(), "{problems:?}");
    diff(&load(a), &load(b), &parsed)
}

fn lines(d: &SchemaDiff) -> Vec<String> {
    d.to_text().lines().map(str::to_string).collect()
}

const T: &str = "ADD TABLE \"t\"\n";
const TF: &str = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n";

#[test]
fn equal_schemas_have_no_difference() {
    let text = format!(
        "{TF}ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\nADD SEQUENCE \"s\"\n"
    );
    let d = plain(&text, &text);
    assert!(d.is_empty());
    assert_eq!(d.to_text(), "");
}

#[test]
fn a_table_is_added_and_a_table_is_removed() {
    let d = plain(
        &format!("{T}ADD TABLE \"gone\"\n"),
        &format!("{T}ADD TABLE \"new\"\n"),
    );
    assert_eq!(lines(&d), ["- table gone", "+ table new"]);
    assert_eq!(d.tables[0].change, ObjectChange::Removed);
    assert_eq!(d.tables[1].change, ObjectChange::Added);
    assert!(!d.is_empty());
}

#[test]
fn a_field_is_added_and_a_field_is_removed() {
    let a = format!(
        "{T}ADD FIELD \"old\" OF \"t\" AS integer\nADD FIELD \"keep\" OF \"t\" AS integer\n"
    );
    let b = format!(
        "{T}ADD FIELD \"keep\" OF \"t\" AS integer\nADD FIELD \"fresh\" OF \"t\" AS integer\n"
    );
    let d = plain(&a, &b);
    assert_eq!(lines(&d), ["+ field t.fresh", "- field t.old"]);
    assert_eq!(d.tables[0].change, ObjectChange::Same);
}

#[test]
fn an_index_is_added_and_an_index_is_removed() {
    let idx =
        |name: &str| format!("ADD INDEX \"{name}\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n");
    let d = plain(
        &format!("{TF}{}", idx("old")),
        &format!("{TF}{}", idx("fresh")),
    );
    assert_eq!(lines(&d), ["+ index t.fresh", "- index t.old"]);
}

#[test]
fn a_sequence_is_added_and_a_sequence_is_removed() {
    let d = plain("ADD SEQUENCE \"old\"\n", "ADD SEQUENCE \"fresh\"\n");
    assert_eq!(lines(&d), ["+ sequence fresh", "- sequence old"]);
    assert!(d.tables.is_empty());
}

struct Case {
    keyword: &'static str,
    a: &'static str,
    b: &'static str,
    old: Option<&'static str>,
    new: Option<&'static str>,
    physical: bool,
}

const fn case(
    keyword: &'static str,
    a: &'static str,
    b: &'static str,
    old: Option<&'static str>,
    new: Option<&'static str>,
) -> Case {
    Case {
        keyword,
        a,
        b,
        old,
        new,
        physical: false,
    }
}

const fn physical(c: Case) -> Case {
    Case {
        physical: true,
        ..c
    }
}

/// The attributes that no directive changes, so a delta of them is refused
/// and names them (they have no negative keyword, or are an unknown one).
const NO_DIRECTIVE: &[&str] = &["FROZEN", "HIDDEN"];

/// One diff row and the delta are one fact: the delta of the two texts, loaded
/// after the first, gives the second, or it is refused for an attribute that no
/// directive changes.
fn assert_delta_matches(a: &str, b: &str, c: &Case) {
    let (first, second) = (load(a), load(b));
    let result = diff(&first, &second, &RenameHints::default());
    let options = DeltaOptions {
        physical: c.physical,
    };
    match write_delta_with(&result, &first, &second, &PrintOptions::default(), options) {
        Ok(delta) => {
            let mut fs = InMemoryFileSystem::new();
            let paths = [PathBuf::from("/a.df"), PathBuf::from("/delta.df")];
            fs.insert(paths[0].clone(), a.to_string());
            fs.insert(paths[1].clone(), delta.text.clone());
            let (applied, diagnostics) = SchemaLoader::load_files_without_metaschema(&paths, &fs);
            assert_eq!(diagnostics, [], "{}: {}", c.keyword, delta.text);
            let mut rest = diff(&applied, &second, &RenameHints::default());
            if !c.physical {
                rest = rest.logical_only();
            }
            assert!(
                rest.is_empty(),
                "{}: the delta leaves\n{}\n{}",
                c.keyword,
                rest.to_text(),
                delta.text
            );
        }
        Err(DeltaError::NotWritable(lines)) => assert!(
            NO_DIRECTIVE.contains(&c.keyword),
            "{}: no delta, though a directive can change it: {lines:?}",
            c.keyword
        ),
    }
}

/// The only change of two texts that differ in one attribute line.
fn one_change(template: &str, c: &Case, pick: impl Fn(&SchemaDiff) -> &[oxabl_schema::AttrChange]) {
    let build = |attr: &str| template.replace("{attr}", attr);
    assert_delta_matches(&build(c.a), &build(c.b), c);
    let d = plain(&build(c.a), &build(c.b));
    let got = pick(&d);
    assert_eq!(got.len(), 1, "{}: {got:?}", c.keyword);
    let change = &got[0];
    assert_eq!(change.keyword, c.keyword);
    assert_eq!(change.old.as_deref(), c.old, "{}", c.keyword);
    assert_eq!(change.new.as_deref(), c.new, "{}", c.keyword);
    let class = if c.physical {
        AttrClass::Physical
    } else {
        AttrClass::Logical
    };
    assert_eq!(change.class, class, "{}", c.keyword);
}

#[test]
fn each_table_attribute_is_compared() {
    let cases = [
        physical(case(
            "AREA",
            "AREA \"a\"",
            "AREA \"b\"",
            Some("\"a\""),
            Some("\"b\""),
        )),
        case(
            "DESCRIPTION",
            "DESCRIPTION \"x\"",
            "DESCRIPTION \"y\"",
            Some("\"x\""),
            Some("\"y\""),
        ),
        case(
            "DUMP-NAME",
            "DUMP-NAME \"x\"",
            "DUMP-NAME \"y\"",
            Some("\"x\""),
            Some("\"y\""),
        ),
        case("FROZEN", "", "FROZEN", Some("no"), Some("yes")),
        case("HIDDEN", "", "HIDDEN", Some("no"), Some("yes")),
        case("LABEL", "LABEL \"x\"", "", Some("\"x\""), None),
        case("VALEXP", "", "VALEXP \"a > 1\"", None, Some("\"a > 1\"")),
        case(
            "VALMSG",
            "VALMSG \"x\"",
            "VALMSG \"y\"",
            Some("\"x\""),
            Some("\"y\""),
        ),
        case(
            "TABLE-TRIGGER",
            "",
            "TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"a.p\" CRC \"1234\"",
            None,
            Some("\"CREATE\" NO-OVERRIDE PROCEDURE \"a.p\" CRC \"1234\""),
        ),
        case(
            "MULTITENANT",
            "",
            "MULTITENANT yes",
            Some("no"),
            Some("yes"),
        ),
        physical(case(
            "KEEP-DEFAULT-AREA",
            "",
            "KEEP-DEFAULT-AREA",
            Some("no"),
            Some("yes"),
        )),
        physical(case(
            "BUFFER-POOL",
            "",
            "BUFFER-POOL \"Alt\"",
            None,
            Some("\"Alt\""),
        )),
        physical(case(
            "ENCRYPTION",
            "ENCRYPTION no",
            "ENCRYPTION yes",
            Some("no"),
            Some("yes"),
        )),
        physical(case(
            "CIPHER-NAME",
            "",
            "CIPHER-NAME \"AES\"",
            None,
            Some("\"AES\""),
        )),
    ];
    for c in &cases {
        one_change("ADD TABLE \"t\"\n  {attr}\n", c, |d| {
            &d.tables[0].attributes
        });
    }
}

#[test]
fn each_field_attribute_is_compared() {
    let cases = [
        case("EXTENT", "", "EXTENT 3", None, Some("3")),
        case("MANDATORY", "", "MANDATORY", Some("no"), Some("yes")),
        case(
            "CASE-SENSITIVE",
            "",
            "CASE-SENSITIVE",
            Some("no"),
            Some("yes"),
        ),
        case(
            "FORMAT",
            "FORMAT \"x(8)\"",
            "FORMAT \"x(10)\"",
            Some("\"x(8)\""),
            Some("\"x(10)\""),
        ),
        case(
            "LABEL",
            "LABEL \"a\"",
            "LABEL \"b\"",
            Some("\"a\""),
            Some("\"b\""),
        ),
        case(
            "INITIAL",
            "INITIAL \"0\"",
            "INITIAL \"1\"",
            Some("\"0\""),
            Some("\"1\""),
        ),
        case("DESCRIPTION", "", "DESCRIPTION \"d\"", None, Some("\"d\"")),
        case("DECIMALS", "DECIMALS 2", "DECIMALS 4", Some("2"), Some("4")),
        case("POSITION", "POSITION 2", "POSITION 3", Some("2"), Some("3")),
        case("ORDER", "ORDER 10", "ORDER 20", Some("10"), Some("20")),
        case("MAX-WIDTH", "", "MAX-WIDTH 8", None, Some("8")),
        // A loaded `SQL-WIDTH` replaces `MAX-WIDTH` (step PR01).
        case(
            "MAX-WIDTH",
            "MAX-WIDTH 80",
            "SQL-WIDTH 99",
            Some("80"),
            Some("99"),
        ),
        case("HELP", "HELP \"a\"", "", Some("\"a\""), None),
        case("VALEXP", "", "VALEXP \"f > 1\"", None, Some("\"f > 1\"")),
        case("VALMSG", "", "VALMSG \"m\"", None, Some("\"m\"")),
        case(
            "COLUMN-LABEL",
            "",
            "COLUMN-LABEL \"c\"",
            None,
            Some("\"c\""),
        ),
        case(
            "FIELD-TRIGGER",
            "",
            "FIELD-TRIGGER \"ASSIGN\" OVERRIDE PROCEDURE \"a.p\" CRC \"1234\"",
            None,
            Some("\"ASSIGN\" OVERRIDE PROCEDURE \"a.p\" CRC \"1234\""),
        ),
        physical(case(
            "LOB-AREA",
            "",
            "LOB-AREA \"Lob\"",
            None,
            Some("\"Lob\""),
        )),
        physical(case("LOB-BYTES", "", "LOB-BYTES 1024", None, Some("1024"))),
        physical(case(
            "LOB-SIZE",
            "",
            "LOB-SIZE 100M",
            None,
            Some("\"100M\""),
        )),
        case(
            "CLOB-CODEPAGE",
            "",
            "CLOB-CODEPAGE \"utf-8\"",
            None,
            Some("\"utf-8\""),
        ),
        case(
            "CLOB-COLLATION",
            "",
            "CLOB-COLLATION \"basic\"",
            None,
            Some("\"basic\""),
        ),
        case("CLOB-TYPE", "", "CLOB-TYPE 2", None, Some("2")),
        case("LABEL-SA", "", "LABEL-SA \"l\"", None, Some("\"l\"")),
        case(
            "COLUMN-LABEL-SA",
            "",
            "COLUMN-LABEL-SA \"c\"",
            None,
            Some("\"c\""),
        ),
        case("FORMAT-SA", "", "FORMAT-SA \"f\"", None, Some("\"f\"")),
        case("INITIAL-SA", "", "INITIAL-SA \"i\"", None, Some("\"i\"")),
        case("HELP-SA", "", "HELP-SA \"h\"", None, Some("\"h\"")),
        case("VALMSG-SA", "", "VALMSG-SA \"v\"", None, Some("\"v\"")),
    ];
    for c in &cases {
        one_change(
            "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n  {attr}\n",
            c,
            |d| &d.tables[0].fields[0].attributes,
        );
    }
}

#[test]
fn each_index_attribute_is_compared() {
    let cases = [
        physical(case(
            "AREA",
            "AREA \"a\"",
            "AREA \"b\"",
            Some("\"a\""),
            Some("\"b\""),
        )),
        case("DESCRIPTION", "", "DESCRIPTION \"d\"", None, Some("\"d\"")),
        case("UNIQUE", "", "UNIQUE", Some("no"), Some("yes")),
        case("PRIMARY", "", "PRIMARY", Some("no"), Some("yes")),
        case("WORD", "", "WORD", Some("no"), Some("yes")),
        case("INACTIVE", "", "INACTIVE", Some("no"), Some("yes")),
        case("IS-LOCAL", "", "IS-LOCAL", Some("no"), Some("yes")),
    ];
    for c in &cases {
        // `p` is the primary index, so that `i` is not the primary index of the
        // table unless the text says so; `PRIMARY` on `i` also changes `p`.
        one_change(
            "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n\
             ADD INDEX \"p\" ON \"t\"\n  PRIMARY\n  INDEX-FIELD \"f\" ASCENDING\n\
             ADD INDEX \"i\" ON \"t\"\n  {attr}\n  INDEX-FIELD \"f\" ASCENDING\n",
            c,
            |d| {
                let index = d.tables[0].indexes.iter().find(|i| i.name == "i");
                &index.expect("index i").attributes
            },
        );
    }
}

#[test]
fn each_sequence_attribute_is_compared() {
    let cases = [
        case("INITIAL", "INITIAL 0", "INITIAL 5", Some("0"), Some("5")),
        case(
            "INCREMENT",
            "INCREMENT 1",
            "INCREMENT 2",
            Some("1"),
            Some("2"),
        ),
        case("MIN-VAL", "", "MIN-VAL 1", None, Some("1")),
        case("MAX-VAL", "MAX-VAL 9", "MAX-VAL ?", Some("9"), None),
        case(
            "CYCLE-ON-LIMIT",
            "CYCLE-ON-LIMIT no",
            "CYCLE-ON-LIMIT yes",
            Some("no"),
            Some("yes"),
        ),
    ];
    for c in &cases {
        one_change("ADD SEQUENCE \"s\"\n  {attr}\n", c, |d| {
            &d.sequences[0].attributes
        });
    }
}

#[test]
fn the_data_type_of_a_field_is_compared() {
    let d = plain(
        &format!("{T}ADD FIELD \"f\" OF \"t\" AS integer\n"),
        &format!("{T}ADD FIELD \"f\" OF \"t\" AS int64\n"),
    );
    assert_eq!(lines(&d), ["~ field t.f: AS integer -> int64"]);
}

#[test]
fn a_name_that_differs_only_in_case_is_a_changed_object_with_a_name_attribute() {
    let d = plain(
        "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\nADD SEQUENCE \"Seq\"\n",
        "ADD TABLE \"customer\"\nADD FIELD \"custnum\" OF \"customer\" AS integer\nADD SEQUENCE \"SEQ\"\n",
    );
    assert_eq!(
        lines(&d),
        [
            "~ table customer: NAME \"Customer\" -> \"customer\"",
            "~ table customer: DUMP-NAME \"Customer\" -> \"customer\"",
            "~ field customer.custnum: NAME \"CustNum\" -> \"custnum\"",
            "~ sequence SEQ: NAME \"Seq\" -> \"SEQ\"",
        ]
    );
    assert_eq!(d.tables[0].change, ObjectChange::Changed);
    assert!(
        d.tables
            .iter()
            .all(|t| !matches!(t.change, ObjectChange::Added | ObjectChange::Removed)),
        "a case-only change must not be an addition and a removal"
    );
}

#[test]
fn an_index_whose_field_list_changes_order_is_changed() {
    let t = "ADD TABLE \"t\"\nADD FIELD \"a\" OF \"t\" AS integer\nADD FIELD \"b\" OF \"t\" AS integer\n";
    let a = format!(
        "{t}ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"a\" ASCENDING\n  INDEX-FIELD \"b\" ASCENDING\n"
    );
    let b = format!(
        "{t}ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"b\" ASCENDING\n  INDEX-FIELD \"a\" ASCENDING\n"
    );
    let d = plain(&a, &b);
    assert_eq!(
        lines(&d),
        [
            "~ index t.i: INDEX-FIELD \"a\" ASCENDING, \"b\" ASCENDING -> \"b\" ASCENDING, \"a\" ASCENDING"
        ]
    );
}

#[test]
fn an_index_field_direction_and_abbreviation_are_compared() {
    let t = "ADD TABLE \"t\"\nADD FIELD \"a\" OF \"t\" AS character\n";
    let a = format!("{t}ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"a\" ASCENDING\n");
    let b = format!("{t}ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"a\" DESCENDING\n");
    assert_eq!(
        lines(&plain(&a, &b)),
        ["~ index t.i: INDEX-FIELD \"a\" ASCENDING -> \"a\" DESCENDING"]
    );
}

#[test]
fn an_opaque_extra_attribute_of_a_field_is_compared() {
    let a = format!("{TF}  SHADOW-COL 1\n");
    let b = format!("{TF}  SHADOW-COL 2\n");
    let d = plain(&a, &b);
    assert_eq!(lines(&d), ["~ field t.f: SHADOW-COL 1 -> 2"]);
    let none = plain(TF, &b);
    assert_eq!(lines(&none), ["~ field t.f: SHADOW-COL (none) -> 2"]);
}

#[test]
fn an_unknown_initial_and_a_quoted_question_mark_differ() {
    let a = format!("{T}ADD FIELD \"f\" OF \"t\" AS character\n  INITIAL ?\n");
    let b = format!("{T}ADD FIELD \"f\" OF \"t\" AS character\n  INITIAL \"?\"\n");
    assert_eq!(lines(&plain(&a, &b)), ["~ field t.f: INITIAL ? -> \"?\""]);
}

#[test]
fn a_quote_inside_a_text_is_doubled_in_the_output() {
    let a = format!("{T}  LABEL \"say \"\"hi\"\"\"\n");
    let d = plain(T, &a);
    assert_eq!(
        d.tables[0].attributes[0].new.as_deref(),
        Some("\"say \"\"hi\"\"\"")
    );
}

#[test]
fn logical_only_drops_the_physical_attributes() {
    let a = format!("{T}  AREA \"a\"\n  LABEL \"x\"\n");
    let b = format!("{T}  AREA \"b\"\n  LABEL \"y\"\n");
    let d = plain(&a, &b);
    assert_eq!(d.tables[0].attributes.len(), 2);
    let logical = d.logical_only();
    let kept: Vec<&str> = logical.tables[0]
        .attributes
        .iter()
        .map(|a| a.keyword.as_str())
        .collect();
    assert_eq!(kept, ["LABEL"]);

    let area_only = plain(&format!("{T}  AREA \"a\"\n"), &format!("{T}  AREA \"b\"\n"));
    assert!(!area_only.is_empty());
    assert!(area_only.logical_only().is_empty());
}

#[test]
fn logical_only_keeps_a_table_that_holds_a_logical_change() {
    let a = format!("{T}  AREA \"a\"\nADD FIELD \"f\" OF \"t\" AS integer\n");
    let b = format!("{T}  AREA \"b\"\nADD FIELD \"f\" OF \"t\" AS integer\n  LABEL \"l\"\n");
    let d = plain(&a, &b).logical_only();
    assert_eq!(lines(&d), ["~ field t.f: LABEL (none) -> \"l\""]);
    assert_eq!(d.tables[0].change, ObjectChange::Same);
}

#[test]
fn an_attribute_that_the_database_does_not_store_is_no_difference() {
    // `load_df.p` accepts `CATEGORY` and the `CAN-*` permissions and stores
    // none of them, so a dump never has them (step PR).
    let a = format!("{T}ADD FIELD \"f\" OF \"t\" AS integer\n");
    let b = "ADD TABLE \"t\"\n  CATEGORY \"x\"\nADD FIELD \"f\" OF \"t\" AS integer\n  CAN-READ \"*\"\n  CAN-WRITE \"mgr\"\n";
    assert!(plain(&a, b).is_empty(), "{}", plain(&a, b).to_text());
    assert!(plain(b, &a).is_empty());
    // Control: a stored attribute in the same place is a difference.
    let c = "ADD TABLE \"t\"\n  LABEL \"x\"\nADD FIELD \"f\" OF \"t\" AS integer\n  LABEL \"y\"\n";
    assert_eq!(plain(&a, c).tables.len(), 1);
}

#[test]
fn a_loaded_sql_width_is_the_max_width() {
    // A loaded `SQL-WIDTH` replaces `MAX-WIDTH` and is not stored (step PR).
    let field =
        |extra: &str| format!("{T}ADD FIELD \"f\" OF \"t\" AS character\n  MAX-WIDTH 16\n{extra}");
    let dumped = format!("{T}ADD FIELD \"f\" OF \"t\" AS character\n  MAX-WIDTH 99\n");
    assert!(plain(&field("  SQL-WIDTH 99\n"), &dumped).is_empty());
    assert_eq!(
        lines(&plain(&field(""), &dumped)),
        ["~ field t.f: MAX-WIDTH 16 -> 99"]
    );
    assert_eq!(
        lines(&plain(&field(""), &field("  SQL-WIDTH 99\n"))),
        ["~ field t.f: MAX-WIDTH 16 -> 99"]
    );
}

#[test]
fn a_table_with_no_dump_name_has_its_name_as_the_dump_name() {
    // OpenEdge fills the dump name on load and `dump_df.p` always writes it,
    // so a `.df` with none and a dump of the same table agree.
    let none = format!("{T}ADD FIELD \"f\" OF \"t\" AS integer\n");
    let same = "ADD TABLE \"t\"\n  DUMP-NAME \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\n";
    assert!(plain(&none, same).is_empty());
    assert!(plain(same, &none).is_empty());
    let other = "ADD TABLE \"t\"\n  DUMP-NAME \"tt\"\nADD FIELD \"f\" OF \"t\" AS integer\n";
    assert_eq!(
        lines(&plain(&none, other)),
        ["~ table t: DUMP-NAME \"t\" -> \"tt\""]
    );
    assert_eq!(
        lines(&plain(other, &none)),
        ["~ table t: DUMP-NAME \"tt\" -> \"t\""]
    );
}

#[test]
fn a_rename_with_a_hint_is_one_renamed_table() {
    let d = hinted(
        &format!("{T}ADD FIELD \"f\" OF \"t\" AS integer\n"),
        "ADD TABLE \"u\"\nADD FIELD \"f\" OF \"u\" AS integer\n",
        "T,t,u\n",
    );
    // The dump name of a table stays when the table is renamed, so a file that
    // sets none still differs from the renamed table's own `.df` in it.
    assert_eq!(
        lines(&d),
        ["> table t -> u", "~ table u: DUMP-NAME \"t\" -> \"u\""]
    );
    assert_eq!(
        d.tables[0].change,
        ObjectChange::Renamed { from: "t".into() }
    );
    assert!(d.hint_problems.is_empty());
}

#[test]
fn a_renamed_table_still_shows_its_other_changes() {
    let d = hinted(
        &format!("{T}  LABEL \"a\"\nADD FIELD \"f\" OF \"t\" AS integer\n"),
        "ADD TABLE \"u\"\n  LABEL \"b\"\nADD FIELD \"f\" OF \"u\" AS integer\n  LABEL \"x\"\n",
        "T,t,u\n",
    );
    assert_eq!(
        lines(&d),
        [
            "> table t -> u",
            "~ table u: DUMP-NAME \"t\" -> \"u\"",
            "~ table u: LABEL \"a\" -> \"b\"",
            "~ field u.f: LABEL (none) -> \"x\"",
        ]
    );
}

#[test]
fn a_rename_of_a_field_and_an_index_with_hints() {
    let a = "ADD TABLE \"t\"\nADD FIELD \"old\" OF \"t\" AS integer\nADD INDEX \"iold\" ON \"t\"\n  INDEX-FIELD \"old\" ASCENDING\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"new\" OF \"t\" AS integer\nADD INDEX \"inew\" ON \"t\"\n  INDEX-FIELD \"new\" ASCENDING\n";
    let d = hinted(a, b, "F,t,old,new\nI,t,iold,inew\n");
    assert_eq!(
        lines(&d),
        ["> field t.old -> t.new", "> index t.iold -> t.inew"]
    );
}

#[test]
fn a_field_of_a_renamed_table_is_found_by_the_old_table_name() {
    let a = format!("{T}ADD FIELD \"old\" OF \"t\" AS integer\n");
    let b = "ADD TABLE \"u\"\nADD FIELD \"new\" OF \"u\" AS integer\n";
    let d = hinted(&a, b, "T,t,u\nF,t,old,new\n");
    assert_eq!(
        lines(&d),
        [
            "> table t -> u",
            "~ table u: DUMP-NAME \"t\" -> \"u\"",
            "> field t.old -> u.new"
        ]
    );
}

#[test]
fn a_field_and_index_hint_may_name_the_new_table_as_dump_inc_does() {
    // With a renamed table, `dump_inc.p` matches the field and the index lines
    // by the new name of the table; with the old name it drops and adds them
    // (step RN01). Both forms pair the members here.
    let a = "ADD TABLE \"tren\"\nADD FIELD \"fold\" OF \"tren\" AS integer\nADD INDEX \"iold\" ON \"tren\"\n  INDEX-FIELD \"fold\" ASCENDING\n";
    let b = "ADD TABLE \"tnew\"\nADD FIELD \"fnew\" OF \"tnew\" AS integer\nADD INDEX \"inew\" ON \"tnew\"\n  INDEX-FIELD \"fnew\" ASCENDING\n";
    let new_form = hinted(a, b, "T,tren,tnew\nF,tnew,fold,fnew\nI,tnew,iold,inew\n");
    let old_form = hinted(a, b, "T,tren,tnew\nF,tren,fold,fnew\nI,tren,iold,inew\n");
    assert_eq!(new_form.to_text(), old_form.to_text());
    assert_eq!(
        lines(&new_form),
        [
            "> table tren -> tnew",
            "~ table tnew: DUMP-NAME \"tren\" -> \"tnew\"",
            "> field tren.fold -> tnew.fnew",
            "> index tren.iold -> tnew.inew",
        ]
    );
    assert!(
        new_form.hint_problems.is_empty(),
        "{:?}",
        new_form.hint_problems
    );
    // Control: the name of a table that no rename names finds no table, as before.
    let none = plain_with_hints(a, b, "T,tren,tnew\nF,ghost,fold,fnew\n");
    assert_eq!(none.hint_problems.len(), 1);
    assert!(none.hint_problems[0].contains("not in the first schema"));
}

#[test]
fn a_table_that_is_the_old_name_of_one_rename_and_the_new_name_of_another_names_no_table() {
    // `y` is the new name of the first rename and the old name of the second:
    // a field hint of `y` could be either table, so it is not applied.
    let a = "ADD TABLE \"x\"\nADD FIELD \"f\" OF \"x\" AS integer\nADD TABLE \"y\"\nADD FIELD \"f\" OF \"y\" AS integer\nADD TABLE \"z\"\n";
    let b = "ADD TABLE \"y\"\nADD FIELD \"g\" OF \"y\" AS integer\nADD TABLE \"z\"\nADD FIELD \"f\" OF \"z\" AS integer\nADD TABLE \"x\"\n";
    let d = plain_with_hints(a, b, "T,x,y\nT,y,z\nF,y,f,g\n");
    assert_eq!(d.hint_problems.len(), 1, "{:?}", d.hint_problems);
    assert!(
        d.hint_problems[0].starts_with("line 3: "),
        "{:?}",
        d.hint_problems
    );
    assert!(
        d.hint_problems[0].contains("old name of one table rename and the new name of another")
    );
    assert!(
        !lines(&d).iter().any(|l| l.starts_with("> field")),
        "{}",
        d.to_text()
    );
}

#[test]
fn the_same_pair_with_no_hint_is_a_removal_and_an_addition() {
    let a = format!("{T}ADD FIELD \"old\" OF \"t\" AS integer\n");
    let b = format!("{T}ADD FIELD \"new\" OF \"t\" AS integer\n");
    let d = plain(&a, &b);
    assert_eq!(lines(&d), ["+ field t.new", "- field t.old"]);
    let with = hinted(&a, &b, "F,t,old,new\n");
    assert_eq!(lines(&with), ["> field t.old -> t.new"]);
}

#[test]
fn two_tables_can_swap_names_with_two_hints() {
    let a = "ADD TABLE \"x\"\n  LABEL \"was x\"\nADD TABLE \"y\"\n  LABEL \"was y\"\n";
    let b = "ADD TABLE \"x\"\n  LABEL \"was y\"\nADD TABLE \"y\"\n  LABEL \"was x\"\n";
    let d = hinted(a, b, "T,x,y\nT,y,x\n");
    assert_eq!(
        lines(&d),
        [
            "> table y -> x",
            "~ table x: DUMP-NAME \"y\" -> \"x\"",
            "> table x -> y",
            "~ table y: DUMP-NAME \"x\" -> \"y\""
        ]
    );
}

#[test]
fn a_hint_whose_old_name_is_absent_is_a_problem_and_no_rename() {
    let d = plain_with_hints("ADD TABLE \"a\"\n", "ADD TABLE \"b\"\n", "T,ghost,b\n");
    assert_eq!(lines(&d), ["- table a", "+ table b"]);
    assert_eq!(
        d.hint_problems,
        ["line 1: the table `ghost` is not in the first schema"]
    );
}

#[test]
fn a_hint_whose_new_name_is_absent_is_a_problem_and_no_rename() {
    let d = plain_with_hints("ADD TABLE \"a\"\n", "ADD TABLE \"b\"\n", "T,a,ghost\n");
    assert_eq!(lines(&d), ["- table a", "+ table b"]);
    assert_eq!(
        d.hint_problems,
        ["line 1: the table `ghost` is not in the second schema"]
    );
}

#[test]
fn hints_that_name_one_object_twice_are_all_refused() {
    let a = "ADD TABLE \"a\"\nADD TABLE \"c\"\n";
    let b = "ADD TABLE \"b\"\nADD TABLE \"d\"\n";
    let same_old = plain_with_hints(a, b, "T,a,b\nT,a,d\n");
    assert_eq!(
        same_old.hint_problems.len(),
        2,
        "{:?}",
        same_old.hint_problems
    );
    assert!(
        same_old
            .tables
            .iter()
            .all(|t| !matches!(t.change, ObjectChange::Renamed { .. })),
        "{:?}",
        lines(&same_old)
    );
    let same_new = plain_with_hints(a, b, "T,a,b\nT,c,b\n");
    assert_eq!(
        same_new.hint_problems.len(),
        2,
        "{:?}",
        same_new.hint_problems
    );
    assert!(
        same_new
            .tables
            .iter()
            .all(|t| !matches!(t.change, ObjectChange::Renamed { .. }))
    );
}

#[test]
fn a_hint_that_only_changes_the_case_is_a_problem() {
    let d = plain_with_hints("ADD TABLE \"a\"\n", "ADD TABLE \"A\"\n", "T,a,A\n");
    assert_eq!(d.hint_problems.len(), 1);
    assert_eq!(
        lines(&d),
        [
            "~ table A: NAME \"a\" -> \"A\"",
            "~ table A: DUMP-NAME \"a\" -> \"A\""
        ]
    );
}

#[test]
fn a_field_hint_of_a_removed_table_is_a_problem() {
    let a = format!("{T}ADD FIELD \"f\" OF \"t\" AS integer\n");
    let d = plain_with_hints(&a, "ADD TABLE \"other\"\n", "F,t,f,g\n");
    assert_eq!(d.hint_problems.len(), 1, "{:?}", d.hint_problems);
    assert!(d.hint_problems[0].contains("no table in the second schema"));
}

#[test]
fn a_field_hint_of_a_table_whose_name_another_table_takes_is_a_problem() {
    let a = "ADD TABLE \"x\"\nADD FIELD \"f\" OF \"x\" AS integer\nADD TABLE \"y\"\n";
    let b = "ADD TABLE \"x\"\nADD FIELD \"g\" OF \"x\" AS integer\n";
    let d = plain_with_hints(a, b, "T,y,x\nF,x,f,g\n");
    assert_eq!(d.hint_problems.len(), 1, "{:?}", d.hint_problems);
    assert!(
        d.hint_problems[0].starts_with("line 2: "),
        "{:?}",
        d.hint_problems
    );
    assert_eq!(
        lines(&d),
        [
            "> table y -> x",
            "~ table x: DUMP-NAME \"y\" -> \"x\"",
            "+ field x.g",
            "- table x"
        ]
    );
}

#[test]
fn a_field_hint_of_an_unknown_table_is_a_problem() {
    let d = plain_with_hints(T, T, "F,ghost,f,g\n");
    assert_eq!(d.hint_problems.len(), 1);
    assert!(d.hint_problems[0].contains("not in the first schema"));
    assert!(d.is_empty());
}

/// Like `hinted`, for a hint file that has problems of its own.
fn plain_with_hints(a: &str, b: &str, hints: &str) -> SchemaDiff {
    let (parsed, _) = read_rename_hints(hints);
    diff(&load(a), &load(b), &parsed)
}

#[test]
fn a_sequence_rename_hint_pairs_the_two_sequences() {
    // The `S,old,new` line is the form of the rename file of `dump_inc.p`
    // (step RN01): the two sequences are one, with the changes of the new one.
    let a = "ADD SEQUENCE \"old\"\n  INCREMENT 1\n";
    let b = "ADD SEQUENCE \"new\"\n  INCREMENT 3\n";
    let d = hinted(a, b, "S,old,new\n");
    assert_eq!(
        lines(&d),
        ["> sequence old -> new", "~ sequence new: INCREMENT 1 -> 3"]
    );
    assert!(d.hint_problems.is_empty());
    assert_eq!(
        d.sequences[0].change,
        ObjectChange::Renamed { from: "old".into() }
    );
    // Control: with no hint the pair is a removal and an addition.
    assert_eq!(lines(&plain(a, b)), ["+ sequence new", "- sequence old"]);
}

#[test]
fn a_sequence_rename_hint_that_names_a_missing_sequence_is_a_problem() {
    let a = "ADD SEQUENCE \"old\"\n";
    let b = "ADD SEQUENCE \"new\"\n";
    let d = plain_with_hints(a, b, "S,ghost,new\nS,old,ghost\n");
    assert_eq!(lines(&d), ["+ sequence new", "- sequence old"]);
    assert_eq!(
        d.hint_problems,
        [
            "line 1: the sequence `ghost` is not in the first schema",
            "line 2: the sequence `ghost` is not in the second schema",
        ]
    );
}

#[test]
fn an_index_that_names_a_renamed_field_has_not_changed() {
    // `RENAME FIELD` renames the field in each index that uses it (step RN03),
    // so the index shows no change of its field list. An index that names
    // another field still does.
    let a = "ADD TABLE \"t\"\nADD FIELD \"old\" OF \"t\" AS integer\nADD FIELD \"other\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"old\" ASCENDING\n  INDEX-FIELD \"other\" ASCENDING\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"new\" OF \"t\" AS integer\nADD FIELD \"other\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"new\" ASCENDING\n  INDEX-FIELD \"other\" ASCENDING\n";
    let d = hinted(a, b, "F,t,old,new\n");
    assert_eq!(lines(&d), ["> field t.old -> t.new"]);
    let c = b.replace(
        "INDEX-FIELD \"new\" ASCENDING",
        "INDEX-FIELD \"new\" DESCENDING",
    );
    let d = hinted(a, &c, "F,t,old,new\n");
    assert_eq!(d.tables[0].indexes.len(), 1, "{}", d.to_text());
    // Without the hint the field is gone and the index names a field that is new.
    let d = plain(a, b);
    assert_eq!(d.tables[0].indexes.len(), 1, "{}", d.to_text());
}

#[test]
fn the_rename_file_of_the_dump_inc_fixture_pairs_what_it_names() {
    let a = load(include_str!("../fixtures/delta/dump-inc/a.df"));
    let b = load(include_str!("../fixtures/delta/dump-inc/b.df"));
    let (hints, problems) =
        read_rename_hints(include_str!("../fixtures/delta/dump-inc/rename.txt"));
    assert!(problems.is_empty(), "{problems:?}");
    let d = diff(&a, &b, &hints);
    assert!(d.hint_problems.is_empty(), "{:?}", d.hint_problems);
    let text = d.to_text();
    for want in [
        "> table tren -> tnew",
        "- table tdrop",
        "> field t1.fold -> t1.fnew",
        "- field t1.fdrop",
        "+ field t1.fadd",
        "> index t1.iold -> t1.irenamed",
        "- sequence s2",
    ] {
        assert!(
            text.lines().any(|l| l == want),
            "missing `{want}` in\n{text}"
        );
    }
    assert!(
        !text.contains("+ table tnew") && !text.contains("- table tren"),
        "{text}"
    );
    let without = diff(&a, &b, &RenameHints::default()).to_text();
    assert!(without.contains("- table tren") && without.contains("+ table tnew"));
}

#[test]
fn a_hint_file_is_read_line_by_line() {
    let (hints, problems) = read_rename_hints("T,a,b\r\n\nF,t,x,y\nI,t,i,j\nS,s,r\n  T , c , d \n");
    assert!(problems.is_empty(), "{problems:?}");
    assert_eq!(hints.tables.len(), 2);
    assert_eq!(hints.tables[1].line, 6);
    assert_eq!(hints.tables[1].old, "c");
    assert_eq!(hints.fields[0].table.as_deref(), Some("t"));
    assert_eq!(hints.indexes.len(), 1);
    assert_eq!(hints.sequences.len(), 1);
}

#[test]
fn a_line_that_is_not_a_hint_is_a_problem_with_its_line() {
    let (hints, problems) =
        read_rename_hints("T,a,b\nX,a,b\nT,a\nF,t,a\nT,,b\n# comment\nt,a,b\nT,a,b,c\n");
    assert_eq!(hints.tables.len(), 1);
    assert_eq!(problems.len(), 7, "{problems:#?}");
    for (at, line) in [2, 3, 4, 5, 6, 7, 8].iter().enumerate() {
        assert!(
            problems[at].starts_with(&format!("line {line}: ")),
            "{problems:#?}"
        );
    }
}

#[test]
fn a_hint_file_stops_at_its_line_limit() {
    let text = "T,a,b\n".repeat(100_000) + "T,c,d\n";
    let (hints, problems) = read_rename_hints(&text);
    assert_eq!(hints.tables.len(), 100_000);
    assert_eq!(problems.len(), 1);
    assert!(problems[0].starts_with("line 100001: "), "{problems:?}");
}

#[test]
fn the_hint_reader_and_the_diff_take_any_text() {
    let mut state = 0x2545_f491_4f6c_dd1d_u64;
    let alphabet = b"TFISx,\n\r \"\xc3\xa9\x00;a1-";
    let mut text = Vec::new();
    for _ in 0..20_000 {
        state = state
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        text.push(alphabet[(state >> 33) as usize % alphabet.len()]);
    }
    let text = String::from_utf8_lossy(&text).into_owned();
    let (hints, _) = read_rename_hints(&text);
    let d = diff(&load(T), &load(TF), &hints);
    assert!(!d.is_empty());
}

#[test]
fn the_json_has_the_shape_the_command_prints() {
    let d = plain(
        &format!("{T}  AREA \"a\"\n"),
        &format!("{T}  AREA \"b\"\nADD FIELD \"f\" OF \"t\" AS integer\n"),
    );
    let json = d.to_json(&["a.df".into()], &["b\"\\.df".into()]);
    assert!(
        json.starts_with("{\"version\":1,\"a\":[\"a.df\"],\"b\":[\"b\\\"\\\\.df\"],\"tables\":[{")
    );
    assert!(json.contains("\"change\":\"same\"") || json.contains("\"change\":\"changed\""));
    assert!(json.contains(
        "{\"keyword\":\"AREA\",\"class\":\"physical\",\"old\":\"\\\"a\\\"\",\"new\":\"\\\"b\\\"\"}"
    ));
    assert!(json.contains("\"fields\":[{\"name\":\"f\",\"change\":\"added\",\"attributes\":[]}]"));
    assert!(json.ends_with("\"sequences\":[],\"hintProblems\":[]}"));
}

#[test]
fn an_index_field_that_differs_only_in_case_is_the_same_field() {
    // OpenEdge names the field of an index by the field, so the case in the
    // text of the index says nothing. The field has its own `NAME` change.
    let a = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"F\" ASCENDING\n";
    assert!(plain(a, b).is_empty());
    // Control: another field is a change.
    let c = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD FIELD \"g\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"g\" ASCENDING\n";
    assert!(!plain(a, c).is_empty());
}

#[test]
fn the_json_separates_the_items_of_a_list_and_escapes_control_characters() {
    let a = [
        "one.df".to_string(),
        "a b\u{1}\u{1f}\t\n\r\"\\.df".to_string(),
    ];
    let json = plain(T, T).to_json(&a, &["two.df".to_string()]);
    assert_eq!(
        json,
        r#"{"version":1,"a":["one.df","a b\u0001\u001f\t\n\r\"\\.df"],"b":["two.df"],"tables":[],"sequences":[],"hintProblems":[]}"#
    );
}

#[test]
fn a_hint_problem_says_whether_it_is_of_a_field_or_an_index() {
    for (line, kind) in [("F,ghost,f,g\n", "field"), ("I,ghost,i,j\n", "index")] {
        let d = plain_with_hints(T, T, line);
        assert_eq!(d.hint_problems.len(), 1, "{:?}", d.hint_problems);
        assert!(
            d.hint_problems[0].contains(&format!("of the {kind} hint")),
            "{:?}",
            d.hint_problems
        );
    }
}
