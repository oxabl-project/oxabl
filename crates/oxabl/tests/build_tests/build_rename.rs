//! The renames of the real-AVM case (`build_openedge/rename.rs`) on the fake
//! AVM: the edits and the moved files of each step, and a build after it.

use crate::common::built::Built;
use crate::rename_shapes::{STEPS, files, run};

#[test]
fn each_rename_of_a_small_workspace_edits_every_use_and_the_result_builds() {
    let workspace = Built::new();
    let mut held = files();
    for (path, text) in &held {
        workspace.write(path, text);
    }
    workspace.build().succeeded();
    for step in STEPS {
        held = run(workspace.root(), step, &held);
        workspace.build().succeeded();
    }
}
