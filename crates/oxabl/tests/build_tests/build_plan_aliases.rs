//! `aliases` answers the database functions of an `&IF`, so a change of it
//! makes `oxabl build` analyse the programs again.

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

#[test]
fn a_new_alias_analyses_the_programs_again() {
    let config = |aliases: &str| {
        format!(
            "[workspace]\nname = \"t\"\n\n[workspace.sources]\ndirectories = [\"src\"]\n\n\
             [workspace.preprocessor]\ndatabases = [\"dba\"]\n{aliases}"
        )
    };
    let workspace = Workspace::with_config(&config(""));
    workspace.write(
        "src/a.p",
        "&IF CONNECTED(\"app\") &THEN\nMESSAGE \"yes\".\n&ENDIF\n",
    );
    assert_eq!(analyses(&workspace), 1);
    assert_eq!(analyses(&workspace), 0);

    workspace.write("oxabl.toml", &config("aliases = { app = \"dba\" }\n"));
    assert_eq!(analyses(&workspace), 1);
}
