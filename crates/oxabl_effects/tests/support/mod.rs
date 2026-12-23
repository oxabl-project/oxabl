//! Shared by the field and join tests: the effects of a source over the
//! schema of `tests/fields/schema.df`.

use std::path::Path;

use oxabl_effects::{Detail, EffectOptions, FileEffects};
use oxabl_index::calls::FileCalls;
use oxabl_scope::{Inherited, ScopeOptions};

pub fn schema_text() -> String {
    std::fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fields/schema.df"))
        .expect("schema.df")
}

/// The effects of `source`; `df` is the schema text, `None` for no schema.
pub fn analyze(source: &str, df: Option<&str>) -> FileEffects {
    analyze_detail(source, df, Detail::Fields)
}

/// [`analyze`] keeping `detail`.
pub fn analyze_detail(source: &str, df: Option<&str>, detail: Detail) -> FileEffects {
    analyze_options(source, df, detail, false)
}

/// [`analyze_detail`] for an include file read on its own when `fragment`.
pub fn analyze_options(
    source: &str,
    df: Option<&str>,
    detail: Detail,
    fragment: bool,
) -> FileEffects {
    analyze_inherited(source, df, detail, fragment, &Inherited::default())
}

/// The effects of `source` as the body of a class whose superclass was not
/// read (`opaque`) or defines the `inherited` records.
pub fn analyze_inherited(
    source: &str,
    df: Option<&str>,
    detail: Detail,
    fragment: bool,
    inherited: &Inherited,
) -> FileEffects {
    let schema = df.map(oxabl_schema::test_support::schema_from_df);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let options = ScopeOptions {
        dropped: Some(&program.dropped_ranges),
        fragment,
        ..ScopeOptions::default()
    };
    let flow =
        oxabl_flow::build_file_with(program.statements, &program.pools, source, &options.flow);
    let scopes = oxabl_scope::analyze_flow_inherited(
        oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
        &flow,
        schema.as_ref(),
        &options,
        inherited,
    );
    let calls = FileCalls::extract(program.statements, &program.pools, source, &tokens);
    oxabl_effects::analyze_file(
        program.statements,
        &program.pools,
        source,
        &tokens,
        &flow,
        &scopes,
        &calls,
        schema.as_ref(),
        &EffectOptions {
            detail,
            fragment,
            ..EffectOptions::default()
        },
    )
}

/// The effects of `source` over the shared schema.
pub fn with_schema(source: &str) -> FileEffects {
    analyze(source, Some(&schema_text()))
}
