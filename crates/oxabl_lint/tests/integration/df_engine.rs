//! The `.df` rule engine: a rule with the target `Df` runs in `run_df` and in
//! no run over an ABL file, its severity follows the configuration, an opt-in
//! rule is off until its group is enabled, and the helpers give each object the
//! last directive of the file that names it.

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, FileId, FileSpan, LintSeverityMap, Severity};
use oxabl_lexer::tokenize;
use oxabl_lint::{DfInput, FnRule, Registry, Rule, RuleMeta, RuleTarget, Stability, groups};
use oxabl_parser::Parser;
use oxabl_schema::{DfTree, Schema, SchemaLoader, Verb, parse_df_tree};
use oxabl_semantic::{AnalysisContext, Semantic, SourceContext, analyze_file};

/// A `.df` text read after earlier files, the way the pipeline reads one.
pub(crate) struct Fixture {
    pub tree: DfTree,
    pub folded: Schema,
    pub reads_earlier: bool,
}

pub(crate) fn fixture(earlier: &[&str], text: &str) -> Fixture {
    let mut folded = Schema::empty();
    for (at, file) in earlier.iter().enumerate() {
        let id = FileId::new(u32::try_from(at + 1).unwrap());
        folded = SchemaLoader::load_file_after(file, id, folded).folded;
    }
    let id = FileId::new(u32::try_from(earlier.len() + 1).unwrap());
    let read = SchemaLoader::load_file_after(text, id, folded);
    Fixture {
        tree: parse_df_tree(text, id),
        folded: read.folded,
        reads_earlier: read.needs_earlier,
    }
}

impl Fixture {
    pub(crate) fn input(&self) -> DfInput<'_> {
        DfInput {
            tree: &self.tree,
            file_id: FileId::new(1),
            schema: &self.folded,
            all_databases: &self.folded,
            reads_earlier: self.reads_earlier,
            index: None,
            rcode: None,
            valexp: &[],
            uses: None,
            database: None,
        }
    }
}

/// The severity map with the `schema` group switched on.
pub(crate) fn schema_group_on() -> LintSeverityMap {
    let mut map = LintSeverityMap::new();
    map.base_mut().enable_group("schema");
    map
}

/// The findings of every built-in `.df` rule over `text`, read after `earlier`,
/// with the `schema` group on.
pub(crate) fn lint(earlier: &[&str], text: &str) -> Vec<Diagnostic> {
    let fixture = fixture(earlier, text);
    Registry::builtin().run_df(&fixture.input(), &schema_group_on())
}

/// The text a span covers.
pub(crate) fn at<'t>(text: &'t str, diagnostic: &Diagnostic) -> &'t str {
    let span = diagnostic.span.span;
    &text[span.start as usize..span.end as usize]
}

const TABLES: &str = "\
ADD TABLE \"t\"
  AREA \"Schema Area\"

ADD FIELD \"f\" OF \"t\" AS integer
  POSITION 2

ADD INDEX \"x\" ON \"t\"
  INDEX-FIELD \"f\" ASCENDING

ADD SEQUENCE \"s\"
  INITIAL 0

.
";

/// A `.df` rule that reports each table the file names.
fn flag_tables(input: &DfInput<'_>) -> Vec<Diagnostic> {
    input
        .named_tables()
        .iter()
        .map(|named| {
            input.finding(
                "X100",
                format!("table {}", named.object.display_name),
                input.name_span(named.directive, 0),
            )
        })
        .collect()
}

fn flag_rule(group: &'static str) -> FnRule {
    FnRule::over_df(
        RuleMeta::new("X100", "flag-tables", group, "Flags every table.")
            .with_stability(Stability::Preview),
        flag_tables,
    )
}

/// A consumer rule that implements the trait itself. It reports from its ABL
/// entry too, so a run over an ABL file shows whether it was called.
struct Both(RuleMeta);

impl Rule for Both {
    fn meta(&self) -> &RuleMeta {
        &self.0
    }

    fn run(&self, _: StmtList, _: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
        vec![Diagnostic::error(
            "X101",
            "from the ABL entry".to_string(),
            FileSpan::from((ctx.file_id, Span { start: 0, end: 1 })),
        )]
    }

    fn run_df(&self, input: &DfInput<'_>) -> Vec<Diagnostic> {
        vec![input.finding(
            "X101",
            "from the df entry".to_string(),
            Span { start: 0, end: 1 },
        )]
    }
}

fn run_abl(registry: &Registry, source: &str, severities: LintSeverityMap) -> Vec<&'static str> {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
        .with_lint_severities(severities)
        .with_source_context(SourceContext::CompilationUnit);
    let sem = analyze_file(program.statements, &ctx);
    registry
        .run(program.statements, &sem, &ctx)
        .into_iter()
        .map(|d| d.code.0)
        .collect()
}

fn codes(findings: &[Diagnostic]) -> Vec<&'static str> {
    findings.iter().map(|d| d.code.0).collect()
}

#[test]
fn a_df_rule_runs_in_run_df() {
    let mut registry = Registry::builtin();
    registry.register(flag_rule(groups::DEFAULT)).unwrap();
    let fixture = fixture(&[], TABLES);
    let found = registry.run_df(&fixture.input(), &LintSeverityMap::new());
    assert_eq!(codes(&found), ["X100"]);
    assert_eq!(found[0].message, "table t");
}

#[test]
fn a_df_rule_never_runs_over_an_abl_file() {
    let source = "DEFINE VARIABLE v-unused AS INTEGER NO-UNDO.\n";
    let mut registry = Registry::builtin();
    let mut meta = RuleMeta::new("X101", "both-entries", groups::DEFAULT, "Has both entries.");
    meta.target = RuleTarget::Df;
    registry.register(Both(meta)).unwrap();
    registry.register(flag_rule(groups::DEFAULT)).unwrap();

    let abl = run_abl(&registry, source, LintSeverityMap::new());
    assert_eq!(abl, ["LINT0002"], "no df rule runs over an ABL file");

    let fixture = fixture(&[], TABLES);
    let df = registry.run_df(&fixture.input(), &LintSeverityMap::new());
    assert_eq!(codes(&df), ["X101", "X100"], "in registration order");
    assert_eq!(df[0].message, "from the df entry");
}

#[test]
fn an_abl_rule_never_runs_in_run_df() {
    let registry = Registry::builtin();
    let fixture = fixture(&[], TABLES);
    let found = registry.run_df(&fixture.input(), &LintSeverityMap::new());
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn a_df_rule_reports_at_the_severity_the_configuration_gives() {
    let mut registry = Registry::builtin();
    registry.register(flag_rule(groups::DEFAULT)).unwrap();
    let fixture = fixture(&[], TABLES);
    let severity = |map: LintSeverityMap| -> Vec<Severity> {
        registry
            .run_df(&fixture.input(), &map)
            .iter()
            .map(|d| d.severity)
            .collect()
    };
    assert_eq!(severity(LintSeverityMap::new()), [Severity::Warning]);
    let mut by_name = LintSeverityMap::new();
    by_name.set("flag-tables", Some(Severity::Info));
    assert_eq!(severity(by_name), [Severity::Info]);
    let mut by_code = LintSeverityMap::new();
    by_code.set("X100", Some(Severity::Error));
    assert_eq!(severity(by_code), [Severity::Error]);
    let mut off = LintSeverityMap::new();
    off.set("X100", None);
    assert!(severity(off).is_empty());
}

#[test]
fn an_opt_in_df_rule_is_off_until_its_group_is_enabled() {
    let mut registry = Registry::builtin();
    registry.register(flag_rule(groups::SCHEMA)).unwrap();
    let fixture = fixture(&[], TABLES);
    assert!(
        registry
            .run_df(&fixture.input(), &LintSeverityMap::new())
            .is_empty()
    );
    // DF009 is a built-in rule of the schema group and fires on the fixture's
    // table, which has no unique index. This test is about the registered rule.
    let found = registry.run_df(&fixture.input(), &schema_group_on());
    assert_eq!(
        codes(&found)
            .into_iter()
            .filter(|code| *code == "X100")
            .collect::<Vec<_>>(),
        ["X100"]
    );
    let mut by_rule = LintSeverityMap::new();
    by_rule.set("flag-tables", Some(Severity::Warning));
    assert_eq!(
        codes(&registry.run_df(&fixture.input(), &by_rule)),
        ["X100"]
    );
}

#[test]
fn the_helpers_name_each_object_of_the_file_once() {
    let fixture = fixture(&[], TABLES);
    let input = fixture.input();
    let tables: Vec<_> = input.named_tables();
    let fields = input.named_fields();
    let indexes = input.named_indexes();
    let sequences = input.named_sequences();
    assert_eq!(tables.len(), 1);
    assert_eq!(fields.len(), 1);
    assert_eq!(indexes.len(), 1);
    assert_eq!(sequences.len(), 1);
    assert!(tables[0].table.is_none());
    assert_eq!(fields[0].table.unwrap().display_name, "t");
    assert_eq!(indexes[0].table.unwrap().display_name, "t");
    assert_eq!(sequences[0].object.display_name, "s");
}

#[test]
fn a_field_sits_on_the_last_directive_of_the_file_that_names_it() {
    let text = "\
ADD TABLE \"t\"

ADD FIELD \"f\" OF \"t\" AS integer
  INITIAL \"1\"

UPDATE FIELD \"f\" OF \"t\"
  INITIAL \"2\"

.
";
    let fixture = fixture(&[], text);
    let input = fixture.input();
    let fields = input.named_fields();
    assert_eq!(fields.len(), 1);
    assert_eq!(fields[0].directive.verb, Verb::Update);
    let span = input.value_span(fields[0].directive, "INITIAL");
    assert_eq!(&text[span.start as usize..span.end as usize], "\"2\"");
    assert_eq!(fields[0].object.initial.as_deref(), Some("2"));
}

#[test]
fn a_table_sits_on_its_add_directive_whatever_follows() {
    let text = "\
ADD TABLE \"t\"
  AREA \"a\"

UPDATE TABLE \"t\"
  AREA \"b\"

.
";
    let fixture = fixture(&[], text);
    let input = fixture.input();
    let tables = input.named_tables();
    assert_eq!(tables.len(), 1);
    assert_eq!(tables[0].directive.verb, Verb::Add);
}

#[test]
fn an_object_of_an_earlier_file_is_named_by_the_change_of_this_file() {
    let base = "\
ADD TABLE \"t\"

ADD FIELD \"f\" OF \"t\" AS integer
  POSITION 2

.
";
    let delta = "\
UPDATE FIELD \"f\" OF \"t\"
  INITIAL \"5\"
";
    let fixture = fixture(&[base], delta);
    assert!(fixture.reads_earlier);
    let input = fixture.input();
    let fields = input.named_fields();
    assert_eq!(fields.len(), 1);
    assert_eq!(fields[0].object.initial.as_deref(), Some("5"));
    assert!(
        input.named_tables().is_empty(),
        "the delta names no table directive"
    );
}

#[test]
fn a_renamed_or_dropped_object_gives_no_named_object() {
    let text = "\
ADD TABLE \"t\"

ADD FIELD \"f\" OF \"t\" AS integer
  POSITION 2

ADD FIELD \"g\" OF \"t\" AS integer
  POSITION 3

ADD TABLE \"gone\"

RENAME FIELD \"f\" OF \"t\" TO \"h\"

DROP FIELD \"g\" OF \"t\"

DROP TABLE \"gone\"

.
";
    let fixture = fixture(&[], text);
    let input = fixture.input();
    assert!(input.named_fields().is_empty(), "f was renamed, g dropped");
    let tables: Vec<_> = input
        .named_tables()
        .iter()
        .map(|named| named.object.display_name.clone())
        .collect();
    assert_eq!(tables, ["t"], "gone was dropped");
}

#[test]
fn a_directive_that_names_a_missing_table_gives_no_named_object() {
    let text = "\
ADD FIELD \"f\" OF \"nosuch\" AS integer
  POSITION 2

ADD INDEX \"x\" ON \"nosuch\"
  INDEX-FIELD \"f\" ASCENDING

UPDATE SEQUENCE \"nosuch\"
  INITIAL 1

.
";
    let fixture = fixture(&[], text);
    let input = fixture.input();
    assert!(input.named_fields().is_empty());
    assert!(input.named_indexes().is_empty());
    assert!(input.named_sequences().is_empty());
}

#[test]
fn the_name_and_value_places_are_the_tokens() {
    let text = "\
ADD TABLE \"t\"

ADD FIELD \"f\" OF \"t\" AS character
  FORMAT \"x(8)\"
  POSITION 2

.
";
    let fixture = fixture(&[], text);
    let input = fixture.input();
    let field = &input.named_fields()[0];
    let slice = |span: Span| &text[span.start as usize..span.end as usize];
    assert_eq!(slice(input.name_span(field.directive, 0)), "\"f\"");
    assert_eq!(slice(input.name_span(field.directive, 1)), "\"t\"");
    assert_eq!(
        slice(input.value_span(field.directive, "format")),
        "\"x(8)\""
    );
    assert_eq!(
        slice(input.value_span(field.directive, "MAX-WIDTH")),
        "\"f\"",
        "an attribute the directive lacks is placed at its name"
    );
    assert_eq!(
        slice(input.name_span(field.directive, 9)),
        slice(field.directive.span),
        "a name the header lacks is placed at the directive"
    );
}
