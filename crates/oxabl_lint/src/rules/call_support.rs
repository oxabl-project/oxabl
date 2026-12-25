//! What the call rules (CL003 and CL004) share: the static `RUN` statements of
//! a file with the call each one makes.

use oxabl_ast::{AstPools, Span, Statement};
use oxabl_index::calls::{CallSite, FileCalls};
use oxabl_semantic::AnalysisContext;

use super::statement_index::StatementIndex;

/// Call `f` for every `RUN` statement of `program` that the call graph lists,
/// with its call.
pub(super) fn for_each_run(
    statements: &StatementIndex,
    pools: &AstPools,
    calls: &FileCalls,
    mut f: impl FnMut(&Statement, &CallSite),
) {
    for stmt in statements.runs(pools) {
        if let Ok(i) = calls
            .sites
            .binary_search_by_key(&(stmt.span.start, stmt.span.end), |s| {
                (s.at.start, s.at.end)
            })
        {
            f(stmt, &calls.sites[i]);
        }
    }
}

/// Whether the preprocessor left a gap inside `span`: the compiler may see
/// text there.
pub(super) fn holds_elided(ctx: &AnalysisContext, span: Span) -> bool {
    let from = ctx.elided.partition_point(|&at| at < span.start);
    ctx.elided.get(from).is_some_and(|&at| at <= span.end)
}

/// A `RUN` target with no path or extension: it may be an internal procedure
/// that the file's includer or a super procedure supplies.
pub(super) fn is_bare(name: &str) -> bool {
    !name.contains(['.', '/', '\\'])
}

#[cfg(test)]
mod tests {
    use oxabl_common::test_tally;
    use oxabl_index::calls::FileCalls;
    use oxabl_lexer::tokenize;
    use oxabl_parser::Parser;

    use super::for_each_run;
    use crate::rules::statement_index::StatementIndex;

    #[test]
    fn the_runs_of_a_file_are_found_without_a_walk_of_its_expressions() {
        let source = "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n\
                      IF a + 1 > 2 THEN RUN one.p (a + 3).\n\
                      DO WHILE a < 4: RUN two.p. a = a + 5. END.\n";
        let tokens = tokenize(source);
        let program = Parser::new(&tokens, source).parse_program();
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        let calls = FileCalls::extract(program.statements, &program.pools, source, &tokens);
        let label = "the runs of a file";

        let mut found = 0;
        test_tally::within(
            || label.to_string(),
            || {
                let statements = StatementIndex::of(program.statements, &program.pools);
                for_each_run(&statements, &program.pools, &calls, |_, _| found += 1)
            },
        );

        assert_eq!(found, 2);
        let walked: usize = test_tally::counts()
            .expect("a test build counts")
            .into_iter()
            .filter(|(of, event, _)| of == label && *event == "lint.expression_walked")
            .map(|(_, _, n)| n)
            .sum();
        assert_eq!(walked, 0);
    }
}
