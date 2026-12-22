//! The XREF parser and comparison, over synthetic XREF text written from the
//! remembered format (`docs/design/strict-analysis-open-questions.md`,
//! section 8.1): no compiler produced these files.

use std::path::Path;

use oxabl_effects::xref::{self, ModelSearch};
use oxabl_effects::{Access, EffectOptions};
use oxabl_index::calls::FileCalls;
use oxabl_scope::ScopeOptions;

fn fixture(name: &str) -> String {
    std::fs::read_to_string(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/xref")
            .join(name),
    )
    .expect("fixture")
}

#[test]
fn rows_are_read_leniently() {
    let rows = xref::parse(&fixture("search.xref"));
    assert_eq!(rows.len(), 14, "the garbage line is skipped");
    let run = rows.iter().find(|r| r.kind == "RUN").expect("a RUN row");
    assert_eq!(run.source, "my dir/search.p");
    assert_eq!(run.details, ["other prog.p"]);
    let searches = xref::searches(&rows);
    assert_eq!(searches.len(), 8);
    assert!(searches[1].whole);
    assert_eq!(searches[1].index.as_deref(), Some("CustNum"));
    assert!(searches[5].table_scan);
    assert_eq!(searches[5].index, None);
}

#[test]
fn files_match_by_suffix() {
    assert!(xref::same_file("src/a/b.p", "a/b.p"));
    assert!(xref::same_file("C:\\src\\A\\B.p", "a/b.p"));
    assert!(xref::same_file("./a/b.p", "a/b.p"));
    assert!(!xref::same_file("src/xa/b.p", "a/b.p"));
}

#[test]
fn dot_segments_do_not_change_the_join_key() {
    assert_eq!(xref::path_key("/src/./inc/a.i"), "/src/inc/a.i");
    assert_eq!(xref::path_key("/src//inc/./a.i"), "/src/inc/a.i");
    assert_eq!(xref::path_key("./src/inc/A.I"), "src/inc/a.i");
    assert_eq!(xref::path_key("C:\\src\\.\\a.i"), "c:/src/a.i");
    assert_eq!(xref::path_key("/src/inc/a.i"), "/src/inc/a.i");
    // An absolute path stays apart from a relative one.
    assert_ne!(xref::path_key("/a.p"), xref::path_key("a.p"));
    // The model's include row (include path `.`) joins the compiler's row.
    assert!(xref::same_file("/work/src/./inc/a.i", "/work/src/inc/a.i"));
    assert!(xref::same_file("/work/src/inc/./a.i", "inc/a.i"));
    assert!(!xref::same_file("/work/src/./inc/a.i", "/work/src/inc/b.i"));
    assert!(!xref::same_file("/work/xinc/./a.i", "inc/a.i"));
}

/// The model's searches of `xref/search.p`, placed on their statement lines.
fn model() -> Vec<ModelSearch> {
    let source = fixture("search.p");
    let df = std::fs::read_to_string(
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/schema.df"),
    )
    .expect("schema");
    let schema = oxabl_schema::test_support::schema_from_df(&df);
    let tokens = oxabl_lexer::tokenize(&source);
    let program = oxabl_parser::Parser::new(&tokens, &source).parse_program();
    assert!(program.errors.is_empty());
    let options = ScopeOptions::default();
    let flow =
        oxabl_flow::build_file_with(program.statements, &program.pools, &source, &options.flow);
    let scopes = oxabl_scope::analyze_flow(
        oxabl_flow::FileInput::new(program.statements, &program.pools, &source, &tokens),
        &flow,
        Some(&schema),
        &options,
    );
    let calls = FileCalls::extract(program.statements, &program.pools, &source, &tokens);
    let effects = oxabl_effects::analyze_file(
        program.statements,
        &program.pools,
        &source,
        &tokens,
        &flow,
        &scopes,
        &calls,
        Some(&schema),
        &EffectOptions::default(),
    );
    effects
        .effects()
        .iter()
        .filter_map(|e| {
            let access = e.access.clone()?;
            let line = source[..e.statement.start as usize].matches('\n').count() as u32 + 1;
            Some(ModelSearch {
                file: "search.p".to_string(),
                line,
                table: e.table.name().to_string(),
                access,
            })
        })
        .collect()
}

#[test]
fn the_model_agrees_with_the_synthetic_xref() {
    let model = model();
    let c = xref::compare(
        &model,
        &xref::searches(&xref::parse(&fixture("search.xref"))),
    );
    // Line 5 is a multi-index search, which the model leaves Unknown.
    assert!(matches!(
        model.iter().find(|m| m.line == 5).map(|m| &m.access),
        Some(Access::Unknown(_))
    ));
    assert_eq!(c.matched, 6);
    assert_eq!(c.unknown, 1);
    assert_eq!(c.agree, 4);
    assert_eq!(c.whole_agree, 4);
    // Line 9: the model brackets OrderDate by its range; this XREF says
    // WHOLE-INDEX, so it is reported with both sides.
    assert_eq!(c.whole_missed, 1);
    let d = c
        .disagreements
        .iter()
        .find(|d| d.line == 9)
        .expect("line 9 disagrees");
    assert_eq!(d.model, ["OrderDate"]);
    assert_eq!(d.xref, ["OrderDate whole-index"]);
    // Line 11 has no search in the model.
    assert_eq!(c.xref_only, 1);
    assert!(
        c.disagreements
            .iter()
            .any(|d| d.line == 11 && d.model.is_empty())
    );
}

#[test]
fn a_different_index_is_a_disagreement() {
    let model = model();
    let text = "search.p search.p 1 SEARCH sports.Customer Name\n";
    let c = xref::compare(&model, &xref::searches(&xref::parse(text)));
    let d = c
        .disagreements
        .iter()
        .find(|d| d.line == 1)
        .expect("line 1 disagrees");
    assert_eq!(d.model, ["CustNum"]);
    assert_eq!(d.xref, ["Name"]);
    assert!(d.whole_agrees);
    // The model's other searches have no XREF row.
    assert!(c.model_only >= 4);
}

/// The model's field rows of `xref/fields.p` over `xref/fields.df`, placed on
/// the line of each reference as the compiler's XREF has it.
fn model_field_rows() -> Vec<xref::ModelField> {
    model_rows_of(&fixture("fields.p"))
}

/// [`model_field_rows`] for another program over the same schema.
fn model_rows_of(source: &str) -> Vec<xref::ModelField> {
    model_rows_over(&fixture("fields.df"), source)
}

/// [`model_rows_of`] over the schema text `df`.
fn model_rows_over(df: &str, source: &str) -> Vec<xref::ModelField> {
    let source = source.to_string();
    let schema = oxabl_schema::test_support::schema_from_df(df);
    let tokens = oxabl_lexer::tokenize(&source);
    let program = oxabl_parser::Parser::new(&tokens, &source).parse_program();
    assert!(program.errors.is_empty());
    let options = ScopeOptions::default();
    let flow =
        oxabl_flow::build_file_with(program.statements, &program.pools, &source, &options.flow);
    let scopes = oxabl_scope::analyze_flow(
        oxabl_flow::FileInput::new(program.statements, &program.pools, &source, &tokens),
        &flow,
        Some(&schema),
        &options,
    );
    let calls = FileCalls::extract(program.statements, &program.pools, &source, &tokens);
    let effects = oxabl_effects::analyze_file(
        program.statements,
        &program.pools,
        &source,
        &tokens,
        &flow,
        &scopes,
        &calls,
        Some(&schema),
        &EffectOptions::default(),
    );
    let mut place = |span: oxabl_ast::Span| {
        let line = source[..span.start as usize].matches('\n').count() as u32 + 1;
        Some(("./fields.p".to_string(), line))
    };
    let fields_of = |t: &oxabl_scope::Table| {
        let table = schema.table(t.name())?;
        Some(
            table
                .fields
                .iter()
                .map(|f| f.display_name.clone())
                .collect(),
        )
    };
    xref::model_fields(&effects, &mut place, &fields_of)
}

#[test]
fn field_rows_are_read_from_access_and_update_rows() {
    let rows = xref::parse(&fixture("fields.xref"));
    let fields = xref::fields(&rows);
    let update: Vec<_> = fields.iter().filter(|f| f.update).collect();
    assert_eq!(fields.len(), 10, "seven ACCESS rows and three UPDATE rows");
    assert_eq!(update.len(), 3);
    assert!(
        fields.iter().any(|f| f.line == 7
            && f.table == "tdb.customer"
            && f.field == "CustName"
            && !f.update),
        "an abbreviated name is a row with the full name"
    );
}

#[test]
fn the_model_has_every_field_row_of_the_compilers_xref() {
    let rows = xref::parse(&fixture("fields.xref"));
    let c = xref::compare_fields(&model_field_rows(), &xref::fields(&rows));
    assert!(c.missed.is_empty(), "{:?}", c.missed);
    assert!(c.extra.is_empty(), "{:?}", c.extra);
    // Lines 2, 3, 4 (access and update), 5 (three fields), 6 (two) and 7.
    assert_eq!(c.matched, 10);
    assert_eq!(c.recall(), 1.0);
    assert_eq!(c.precision(), 1.0);
}

#[test]
fn a_row_one_side_lacks_is_missed_or_extra() {
    let rows = xref::parse(&fixture("fields.xref"));
    let mut model = model_field_rows();
    let before = model.len();
    // The model forgets the update of Region on line 4 and has a field the
    // compiler does not.
    model.retain(|m| !(m.line == 4 && m.update));
    assert_eq!(model.len(), before - 1);
    model.push(xref::ModelField {
        file: "./fields.p".to_string(),
        line: 3,
        table: "customer".to_string(),
        field: "Region".to_string(),
        update: false,
    });
    let c = xref::compare_fields(&model, &xref::fields(&rows));
    let missed: Vec<_> = c
        .missed
        .iter()
        .map(|m| (m.line, m.field.as_str(), m.update))
        .collect();
    assert_eq!(missed, [(4, "Region", true)]);
    let extra: Vec<_> = c.extra.iter().map(|m| (m.line, m.field.as_str())).collect();
    assert_eq!(extra, [(3, "Region")]);
    assert_eq!(c.matched, 9);
    assert!(c.recall() < 1.0 && c.precision() < 1.0);
}

#[test]
fn field_rows_of_another_file_are_ignored() {
    let rows = xref::parse(&fixture("fields.xref"));
    let model = vec![xref::ModelField {
        file: "other.p".to_string(),
        line: 2,
        table: "customer".to_string(),
        field: "CustNum".to_string(),
        update: false,
    }];
    let c = xref::compare_fields(&model, &xref::fields(&rows));
    assert!(c.missed.is_empty(), "the compiler's rows are of fields.p");
    assert_eq!(c.extra.len(), 1);
}

/// OpenEdge 12.8.9 (`R4-10` and `R4-11`): a database source with a list gives
/// an `ACCESS` row for each field that the list leaves in. The names of the
/// list are `REFERENCE` rows, no `ACCESS` rows. The target is a temp-table.
#[test]
fn a_database_source_with_a_list_has_the_access_rows_of_the_fields_it_leaves_in() {
    let program = |list: &str| {
        format!(
            "DEFINE TEMP-TABLE src LIKE customer.\nFIND FIRST customer NO-LOCK.\nBUFFER-COPY customer {list} TO src.\n"
        )
    };
    let access = |list: &str| -> Vec<String> {
        model_rows_of(&program(list))
            .iter()
            .filter(|m| m.line == 3 && !m.update)
            .map(|m| m.field.clone())
            .collect()
    };
    assert_eq!(access("").len(), 3, "{:?}", access(""));
    assert_eq!(access("EXCEPT Region"), ["CustNum", "CustName"]);
    assert_eq!(access("USING Region"), ["Region"]);
}

/// The rows of OpenEdge 12.8.9 for `BUFFER-COMPARE` (`R4-14` to `R4-16`, as the
/// results were recorded): the `ACCESS` rows are the fields that both records
/// have, less the `EXCEPT` names or limited to the `USING` names, on each
/// side, and no other field. `Balance` is a field of `customer` only.
#[test]
fn a_buffer_compare_has_the_access_rows_of_the_common_fields_on_each_side() {
    let df = "ADD TABLE \"customer\"\n\
        ADD FIELD \"CustNum\" OF \"customer\" AS integer\n\
        ADD FIELD \"CustName\" OF \"customer\" AS character\n\
        ADD FIELD \"Region\" OF \"customer\" AS character\n\
        ADD FIELD \"Balance\" OF \"customer\" AS decimal\n\n\
        ADD TABLE \"ordhead\"\n\
        ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n\
        ADD FIELD \"CustNum\" OF \"ordhead\" AS integer\n\
        ADD FIELD \"Region\" OF \"ordhead\" AS character\n";
    let source = "FIND FIRST customer NO-LOCK.\nFIND FIRST ordhead NO-LOCK.\n\
        BUFFER-COMPARE customer TO ordhead.\n\
        BUFFER-COMPARE customer EXCEPT Region TO ordhead.\n\
        BUFFER-COMPARE customer USING CustNum TO ordhead.\n";
    let row = |line: u32, table: &str, field: &str| {
        format!("./fields.p ./fields.p {line} ACCESS tdb.{table} {field} \n")
    };
    let mut compiler = String::new();
    for (line, fields) in [
        (3, vec!["CustNum", "Region"]),
        (4, vec!["CustNum"]),
        (5, vec!["CustNum"]),
    ] {
        for table in ["customer", "ordhead"] {
            for field in &fields {
                compiler.push_str(&row(line, table, field));
            }
        }
    }
    // The `REFERENCE` rows of the names of a list are no field rows.
    compiler.push_str("./fields.p ./fields.p 4 REFERENCE tdb.customer Region\n");
    compiler.push_str("./fields.p ./fields.p 5 REFERENCE tdb.customer CustNum\n");
    let model = model_rows_over(df, source);
    let c = xref::compare_fields(&model, &xref::fields(&xref::parse(&compiler)));
    assert!(c.missed.is_empty(), "{:?}", c.missed);
    assert!(c.extra.is_empty(), "{:?}", c.extra);
    // Line 3: four rows, lines 4 and 5: two each.
    assert_eq!(c.matched, 8);
}

fn scan(table: &str) -> xref::ModelSearch {
    xref::ModelSearch {
        file: "a.p".to_string(),
        line: 1,
        table: table.to_string(),
        access: oxabl_effects::Access::TableScan,
    }
}

fn read_of_k(table: &str) -> xref::ModelField {
    xref::ModelField {
        file: "a.p".to_string(),
        line: 1,
        table: table.to_string(),
        field: "k".to_string(),
        update: false,
    }
}

/// Two databases can each hold a table of one name, on one line.
#[test]
fn a_search_matches_only_the_table_of_its_database() {
    let text = "a.p a.p 1 SEARCH dbb.acct default WHOLE-INDEX\n";
    let compiler = xref::searches(&xref::parse(text));

    let other = xref::compare(&[scan("dba.acct")], &compiler);
    assert_eq!(
        (other.matched, other.model_only, other.xref_only),
        (0, 1, 1)
    );

    let both = xref::compare(&[scan("dba.acct"), scan("dbb.acct")], &compiler);
    assert_eq!((both.matched, both.model_only, both.xref_only), (1, 1, 0));

    let unqualified = xref::compare(&[scan("acct")], &compiler);
    assert_eq!(unqualified.matched, 1);
}

#[test]
fn a_field_matches_only_the_table_of_its_database() {
    let text = "a.p a.p 1 ACCESS dba.acct k \na.p a.p 1 ACCESS dbb.acct k \n";
    let compiler = xref::fields(&xref::parse(text));

    let one = xref::compare_fields(&[read_of_k("dba.acct")], &compiler);
    assert_eq!((one.matched, one.missed.len(), one.extra.len()), (1, 1, 0));
    assert_eq!(one.missed[0].table, "dbb.acct");

    let wrong = xref::compare_fields(&[read_of_k("dbc.acct")], &compiler);
    assert_eq!(
        (wrong.matched, wrong.missed.len(), wrong.extra.len()),
        (0, 2, 1)
    );

    let unqualified = xref::compare_fields(&[read_of_k("acct")], &compiler);
    assert_eq!((unqualified.missed.len(), unqualified.extra.len()), (0, 0));
}
