//! The databases of the schema files decide what an analysis finds, so a change
//! of the layout makes `oxabl build` analyse the programs again.

use crate::build_support;

use build_support::Workspace;

/// How many analyses one `oxabl build --plan` of a test build makes.
fn analyses(workspace: &Workspace) -> usize {
    let mut command = workspace.command(&["--plan"]);
    command.env("OXABL_TEST_TALLY", "1");
    let run = build_support::run_of(command.output().unwrap());
    run.succeeded();
    run.stderr
        .lines()
        .filter(|line| line.starts_with("oxabl-test: tally build.analysis "))
        .count()
}

fn config(databases: &str, schema_keys: &str) -> String {
    format!(
        "[workspace]\nname = \"t\"\n\n[workspace.sources]\ndirectories = [\"src\"]\n\n\
         [workspace.schema]\nfiles = [\"ledger.df\", \"stock.df\"]\n{schema_keys}\n\n\
         [workspace.preprocessor]\ndatabases = [{databases}]\n"
    )
}

fn project(databases: &str, schema_keys: &str) -> Workspace {
    let workspace = Workspace::with_config(&config(databases, schema_keys));
    for (file, table) in [("ledger.df", "account"), ("stock.df", "item")] {
        workspace.write(
            file,
            &format!(
                "ADD TABLE \"{table}\"\n\nADD FIELD \"id\" OF \"{table}\" AS integer\n  ORDER 10\n"
            ),
        );
    }
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace
}

/// Puts `stock.df` in the database of `ledger.df`.
const ONE_NAME_SPACE: &str = "database = { \"stock.df\" = \"ledger\" }";

#[test]
fn two_databases_give_another_analysis_identity() {
    let both = "\"ledger\", \"stock\"";
    let workspace = project(both, ONE_NAME_SPACE);
    assert_eq!(analyses(&workspace), 1);
    assert_eq!(analyses(&workspace), 0);
    workspace.write("oxabl.toml", &config(both, ""));
    assert_eq!(analyses(&workspace), 1);
    assert_eq!(analyses(&workspace), 0);
}

#[test]
fn one_database_keeps_its_analysis_identity() {
    let workspace = project("\"ledger\"", "");
    assert_eq!(analyses(&workspace), 1);
    workspace.write("oxabl.toml", &config("\"ledger\"", ONE_NAME_SPACE));
    assert_eq!(analyses(&workspace), 0);
}
