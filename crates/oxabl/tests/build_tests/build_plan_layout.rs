//! The databases of the schema files decide what an analysis finds, so a change
//! of the layout makes `oxabl build` analyse the programs again.

use crate::build_support;

use build_support::Workspace;

/// How many analyses one `oxabl build --plan` of a test build makes, with
/// multi-database mode on or off.
fn analyses(workspace: &Workspace, gate: bool) -> usize {
    let mut command = workspace.command(&["--plan"]);
    command
        .env("OXABL_TEST_TALLY", "1")
        .env_remove("OXABL_TEST_MULTI_DATABASE");
    if gate {
        command.env("OXABL_TEST_MULTI_DATABASE", "1");
    }
    let run = build_support::run_of(command.output().unwrap());
    run.succeeded();
    run.stderr
        .lines()
        .filter(|line| line.starts_with("oxabl-test: tally build.analysis "))
        .count()
}

fn project(databases: &str) -> Workspace {
    let workspace = Workspace::with_config(&format!(
        "[workspace]\nname = \"t\"\n\n[workspace.sources]\ndirectories = [\"src\"]\n\n\
         [workspace.schema]\nfiles = [\"ledger.df\", \"stock.df\"]\n\n\
         [workspace.preprocessor]\ndatabases = [{databases}]\n"
    ));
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

#[test]
fn two_databases_give_another_analysis_identity() {
    let workspace = project("\"ledger\", \"stock\"");
    assert_eq!(analyses(&workspace, false), 1);
    assert_eq!(analyses(&workspace, false), 0);
    assert_eq!(analyses(&workspace, true), 1);
    assert_eq!(analyses(&workspace, true), 0);
}

#[test]
fn one_database_keeps_its_analysis_identity() {
    let workspace = project("\"ledger\"");
    assert_eq!(analyses(&workspace, false), 1);
    assert_eq!(analyses(&workspace, true), 0);
}
