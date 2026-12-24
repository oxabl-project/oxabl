//! End-to-end coverage for the rules over `oxabl_scope`: the `strict.locks`
//! rules `default-lock` (LK001), `lock-outlives-transaction` (LK002) and
//! `lock-upgrade-in-loop` (LK003) and `locked-never-true` (LK004), and the `strict.transactions` rules
//! `implicit-transaction` (TX001), `procedure-wide-transaction` (TX002),
//! `transaction-spans-ui` (TX003), `transaction-spans-call` (TX004) and
//! `scope-widened` (TX005), the `strict.access` rules `find-in-loop`
//! (DB001), `whole-index-scan` (DB002), `find-not-unique` (DB005) and
//! `unknown-use-index` (DB006) over `oxabl_effects`, `break-group-skipped` (DB007), and the `strict.nulls` rule
//! `field-after-failed-find` (NL003) and `nullable-db-field` (NL004) over
//! `oxabl_nulls`.
//!
//! Synthetic ABL runs through the real lexer, parser and semantic pass, with a
//! small schema loaded, then through the rule itself.

mod db001_find_in_loop;
mod db002_whole_index_scan;
mod db005_find_not_unique;
mod db006_unknown_use_index;
mod db007_break_group_skipped;
mod db008_class_buffer_moved;
mod db009_class_buffer_unpositioned;
mod db010_condition_always_false;
mod db011_first_with_by;
mod db012_walked_index_changed;
mod db013_where_fails_early;
mod db014_preselect_never_ends;
mod db015_descending_inherited;
mod db016_for_without_each;
mod db017_not_on_indexed_logical;
mod doc_examples;
mod gate;
mod hd006_memptr_not_resized;
mod lk001_default_lock;
mod lk002_class_buffer;
mod lk002_lock_outlives_transaction;
mod lk003_lock_upgrade_in_loop;
mod lk004_locked_never_true;
mod nl003_field_after_failed_find;
mod nl004_nullable_db_field;
mod pf001_assign_when_order;
mod pf002_json_write_output;
mod pf003_empty_then;
mod pf004_run_surplus_parenthesis;
mod pf005_app_error_without_number;
mod pf006_buffer_compare_mode;
mod pf007_set_parameter_output;
mod pf008_find_next_not_caught;
mod pf009_import_dynamic_extent;
mod pf010_time_format_decimal;
mod registry_run;
mod tx001_implicit_transaction;
mod tx002_procedure_wide_transaction;
mod tx003_transaction_spans_ui;
mod tx004_transaction_spans_call;
mod tx005_scope_widened;
mod value_rules;

use oxabl_common::{Diagnostic, FileId};
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_schema::Schema;
use oxabl_semantic::{AnalysisContext, BuildChoices, SourceContext, analyze_file};

type RuleFn =
    fn(oxabl_ast::StmtList, &oxabl_semantic::Semantic, &AnalysisContext) -> Vec<Diagnostic>;

const SCHEMA: &str = "\
ADD TABLE \"Customer\"
ADD FIELD \"CustNum\" OF \"Customer\" AS integer
ADD FIELD \"Name\" OF \"Customer\" AS character
ADD FIELD \"Balance\" OF \"Customer\" AS decimal

ADD TABLE \"Order\"
ADD FIELD \"OrderNum\" OF \"Order\" AS integer
ADD FIELD \"CustNum\" OF \"Order\" AS integer

ADD TABLE \"Item\"
ADD FIELD \"ItemNum\" OF \"Item\" AS integer
ADD FIELD \"Price\" OF \"Item\" AS decimal

ADD TABLE \"Parcel\"
ADD FIELD \"ShipDate\" OF \"Parcel\" AS date
  INITIAL ?
ADD FIELD \"DueDate\" OF \"Parcel\" AS date
  INITIAL ?
  MANDATORY
ADD FIELD \"Qty\" OF \"Parcel\" AS integer
  INITIAL \"0\"
ADD FIELD \"Weight\" OF \"Parcel\" AS decimal
  INITIAL ?
";

/// A schema with indexes, for the `strict.access` rules, which read them.
/// `Customer` and `Order` have a unique primary index on one field,
/// `OrderLine` one on two fields, `Item` has an inactive index, and `Account`
/// has a logical field with an index.
pub const ACCESS_SCHEMA: &str = "\
ADD TABLE \"Customer\"
ADD FIELD \"CustNum\" OF \"Customer\" AS integer
ADD FIELD \"Name\" OF \"Customer\" AS character
ADD FIELD \"Region\" OF \"Customer\" AS character
ADD INDEX \"CustNum\" ON \"Customer\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING
ADD INDEX \"Region\" ON \"Customer\"
  INDEX-FIELD \"Region\" ASCENDING

ADD TABLE \"Order\"
ADD FIELD \"OrderNum\" OF \"Order\" AS integer
ADD FIELD \"CustNum\" OF \"Order\" AS integer
ADD INDEX \"OrderNum\" ON \"Order\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"OrderNum\" ASCENDING
ADD INDEX \"CustNum\" ON \"Order\"
  INDEX-FIELD \"CustNum\" ASCENDING

ADD TABLE \"OrderLine\"
ADD FIELD \"OrderNum\" OF \"OrderLine\" AS integer
ADD FIELD \"LineNum\" OF \"OrderLine\" AS integer
ADD INDEX \"OrderLine\" ON \"OrderLine\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"OrderNum\" ASCENDING
  INDEX-FIELD \"LineNum\" ASCENDING

ADD TABLE \"Item\"
ADD FIELD \"ItemNum\" OF \"Item\" AS integer
ADD FIELD \"Price\" OF \"Item\" AS decimal
ADD INDEX \"ItemNum\" ON \"Item\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"ItemNum\" ASCENDING
ADD INDEX \"ItemPrice\" ON \"Item\"
  INACTIVE
  INDEX-FIELD \"Price\" ASCENDING
ADD TABLE \"Account\"
ADD FIELD \"AcctNum\" OF \"Account\" AS integer
ADD FIELD \"Active\" OF \"Account\" AS logical
ADD INDEX \"AcctNum\" ON \"Account\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"AcctNum\" ASCENDING
ADD INDEX \"Active\" ON \"Account\"
  INDEX-FIELD \"Active\" ASCENDING
";

pub fn schema() -> Schema {
    oxabl_schema::test_support::schema_from_df(SCHEMA)
}

/// Run one rule over `source` with the test schema, requiring a clean parse.
pub fn check(rule: RuleFn, source: &str) -> Vec<Diagnostic> {
    run(
        rule,
        source,
        Some(&schema()),
        false,
        SourceContext::CompilationUnit,
    )
}

/// [`check`] with the schema text `df` in place of the shared one.
pub fn check_with(rule: RuleFn, df: &str, source: &str) -> Vec<Diagnostic> {
    run(
        rule,
        source,
        Some(&oxabl_schema::test_support::schema_from_df(df)),
        false,
        SourceContext::CompilationUnit,
    )
}

/// [`check_with`] for a file where an include did not arrive at the `@`
/// marker: the preprocessor leaves no text there, and the file records the
/// offset.
pub fn check_lost_include(rule: RuleFn, df: &str, source: &str) -> Vec<Diagnostic> {
    let (text, at) = elide(source);
    run_setup(
        rule,
        &text,
        Setup {
            elided_includes: &at,
            ..setup(Some(&oxabl_schema::test_support::schema_from_df(df)))
        },
    )
}

/// [`check_with`] for a class file, with a workspace index that holds no
/// class: the base class is not read.
pub fn check_indexed(rule: RuleFn, df: &str, source: &str) -> Vec<Diagnostic> {
    run_setup(
        rule,
        source,
        Setup {
            indexed: true,
            ..setup(Some(&oxabl_schema::test_support::schema_from_df(df)))
        },
    )
}

/// `source` with its `@` marker dropped, and the offset where it stood.
pub fn elide(source: &str) -> (String, Vec<u32>) {
    let at = source.find('@').expect("a marker");
    let text = format!("{}{}", &source[..at], &source[at + 1..]);
    (text, vec![u32::try_from(at).unwrap()])
}

/// [`check_with`] for an include file read on its own.
pub fn check_with_fragment(rule: RuleFn, df: &str, source: &str) -> Vec<Diagnostic> {
    run(
        rule,
        source,
        Some(&oxabl_schema::test_support::schema_from_df(df)),
        false,
        SourceContext::IncludeFragment,
    )
}

/// [`check_with`] for a file the parser must recover from.
pub fn check_with_recovered(rule: RuleFn, df: &str, source: &str) -> Vec<Diagnostic> {
    run(
        rule,
        source,
        Some(&oxabl_schema::test_support::schema_from_df(df)),
        true,
        SourceContext::CompilationUnit,
    )
}

/// [`check`] for an include file checked alone.
pub fn check_fragment(rule: RuleFn, source: &str) -> Vec<Diagnostic> {
    run(
        rule,
        source,
        Some(&schema()),
        false,
        SourceContext::IncludeFragment,
    )
}

/// [`check`] with no schema loaded.
pub fn check_no_schema(rule: RuleFn, source: &str) -> Vec<Diagnostic> {
    run(rule, source, None, false, SourceContext::CompilationUnit)
}

/// [`check`] for a file the parser must recover from.
pub fn check_recovered(rule: RuleFn, source: &str) -> Vec<Diagnostic> {
    run(
        rule,
        source,
        Some(&schema()),
        true,
        SourceContext::CompilationUnit,
    )
}

/// What a test says about the file besides its text.
struct Setup<'a> {
    schema: Option<&'a Schema>,
    recovered: bool,
    context: SourceContext,
    /// Where an include did not arrive.
    elided_includes: &'a [u32],
    /// Where a reference gave no text.
    elided: &'a [u32],
    /// A workspace index that holds no class.
    indexed: bool,
    /// An `&IF` chain starts or ends at this offset.
    chain: Option<&'a ChainAt>,
}

/// The preprocessor's record of an `&IF` chain that starts at one offset.
struct ChainAt(u32);

impl BuildChoices for ChainAt {
    fn chosen(&self, _offset: u32) -> bool {
        false
    }

    fn chain_between(&self, after: u32, before: u32) -> bool {
        after < self.0 && self.0 <= before
    }
}

/// [`check_with`] for a file where a reference gave no text at the `@` marker.
pub fn check_elided_reference(rule: RuleFn, df: &str, source: &str) -> Vec<Diagnostic> {
    let (text, at) = elide(source);
    run_setup(
        rule,
        &text,
        Setup {
            elided: &at,
            ..setup(Some(&oxabl_schema::test_support::schema_from_df(df)))
        },
    )
}

/// [`check_with`] for a file where an `&IF` chain starts at the `@` marker, so
/// that another build can have other text there.
pub fn check_with_chain(rule: RuleFn, df: &str, source: &str) -> Vec<Diagnostic> {
    let (text, at) = elide(source);
    let chain = ChainAt(at[0]);
    run_setup(
        rule,
        &text,
        Setup {
            chain: Some(&chain),
            ..setup(Some(&oxabl_schema::test_support::schema_from_df(df)))
        },
    )
}

fn setup(schema: Option<&Schema>) -> Setup<'_> {
    Setup {
        schema,
        recovered: false,
        context: SourceContext::CompilationUnit,
        elided_includes: &[],
        elided: &[],
        indexed: false,
        chain: None,
    }
}

fn run(
    rule: RuleFn,
    source: &str,
    schema: Option<&Schema>,
    recovered: bool,
    context: SourceContext,
) -> Vec<Diagnostic> {
    let case = Setup {
        recovered,
        context,
        ..setup(schema)
    };
    run_setup(rule, source, case)
}

fn run_setup(rule: RuleFn, source: &str, case: Setup) -> Vec<Diagnostic> {
    let Setup {
        schema,
        recovered,
        context,
        elided_includes,
        elided,
        indexed,
        chain,
    } = case;
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert_eq!(
        !program.errors.is_empty(),
        recovered,
        "parse errors: {:?}\n{source}",
        program.errors
    );
    let empty = Schema::empty();
    let fs = oxabl_workspace::InMemoryFileSystem::new();
    let dirs = vec![std::path::PathBuf::from("/src")];
    let index = oxabl_index::BatchIndex::new(&fs, &dirs);
    let mut ctx = AnalysisContext::new(
        FileId::UNKNOWN,
        source,
        schema.unwrap_or(&empty),
        &program.pools,
    )
    .with_parse_recovered(recovered)
    .with_source_context(context);
    ctx.schema_loaded = schema.is_some();
    ctx.elided_includes = elided_includes;
    ctx.elided = elided;
    if let Some(chain) = chain {
        ctx = ctx.with_build_choices(chain);
    }
    if indexed {
        ctx = ctx.with_index(&index);
    }
    let sem = analyze_file(program.statements, &ctx);
    rule(program.statements, &sem, &ctx)
}

/// The 1-based line each diagnostic is anchored on.
pub fn lines(source: &str, diags: &[Diagnostic]) -> Vec<usize> {
    diags
        .iter()
        .map(|d| {
            source[..d.span.span.start as usize]
                .bytes()
                .filter(|&b| b == b'\n')
                .count()
                + 1
        })
        .collect()
}

/// The 1-based line and the message of each label of `d`.
pub fn labels(source: &str, d: &Diagnostic) -> Vec<(usize, String)> {
    d.labels
        .iter()
        .map(|l| {
            let line = source[..l.span.span.start as usize]
                .bytes()
                .filter(|&b| b == b'\n')
                .count()
                + 1;
            (line, l.message.clone())
        })
        .collect()
}

pub fn help(d: &Diagnostic) -> &str {
    d.help.as_deref().unwrap_or("")
}
