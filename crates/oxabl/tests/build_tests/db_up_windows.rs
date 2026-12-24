//! `oxabl db up` where there are no scratch databases.

use std::process::Command;

use crate::common::{Workspace, run, stderr};

#[test]
fn up_is_refused_with_the_reason() {
    let workspace = Workspace::new("", &[]);
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command.current_dir(workspace.root()).args(["db", "up"]);

    let output = run(command);

    let err = stderr(&output);
    assert_eq!(output.status.code(), Some(2), "{err}");
    assert!(err.contains("Unix only"), "{err}");
}
