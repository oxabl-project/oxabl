//! The state of each branch of an `&IF` chain, as a run with branch tracking
//! reports it: taken, not taken, or undecided when a condition was a guess.
//! All inputs are synthetic.

use oxabl_common::FileId;
use oxabl_preprocessor::{BranchDirective, BranchState, Preprocessor};
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig, StatedEnvironment};

use BranchDirective::{Else, ElseIf, If};
use BranchState::{NotTaken, Taken, Undecided};

fn states(source: &str) -> Vec<(BranchDirective, BranchState)> {
    let fs = InMemoryFileSystem::new();
    let config = PreprocessorConfig {
        stated: StatedEnvironment {
            opsys: true,
            window_system: true,
            batch_mode: true,
            process_architecture: true,
        },
        ..PreprocessorConfig::default()
    };
    let result = Preprocessor::new(&fs, &[])
        .with_predefined(&config)
        .with_branch_tracking(true)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap();
    result
        .branches
        .iter()
        .map(|b| (b.directive, b.state))
        .collect()
}

/// A condition that the run can only guess: it reads the file system.
const GUESS: &str = "SEARCH(\"x\") = ?";

#[test]
fn the_first_condition_that_holds_takes_its_branch() {
    assert_eq!(
        states("&IF FALSE &THEN\nA\n&ELSEIF TRUE &THEN\nB\n&ENDIF\n"),
        [(If, NotTaken), (ElseIf, Taken)]
    );
    assert_eq!(
        states("&IF TRUE &THEN\nA\n&ELSEIF TRUE &THEN\nB\n&ENDIF\n"),
        [(If, Taken), (ElseIf, NotTaken)]
    );
    assert_eq!(
        states("&IF FALSE &THEN\nA\n&ELSEIF FALSE &THEN\nB\n&ELSE\nC\n&ENDIF\n"),
        [(If, NotTaken), (ElseIf, NotTaken), (Else, Taken)]
    );
}

#[test]
fn a_branch_inside_a_branch_that_is_not_taken_is_not_taken() {
    assert_eq!(
        states("&IF FALSE &THEN\n&IF TRUE &THEN\nA\n&ELSEIF TRUE &THEN\nB\n&ENDIF\n&ENDIF\n"),
        [(If, NotTaken), (ElseIf, NotTaken), (If, NotTaken)]
    );
}

#[test]
fn a_guessed_condition_leaves_its_branch_undecided() {
    assert_eq!(
        states(&format!(
            "&IF FALSE &THEN\nA\n&ELSEIF {GUESS} &THEN\nB\n&ENDIF\n"
        )),
        [(If, NotTaken), (ElseIf, Undecided)]
    );
}

#[test]
fn every_branch_after_a_guessed_condition_is_undecided() {
    assert_eq!(
        states(&format!(
            "&IF {GUESS} &THEN\nA\n&ELSEIF TRUE &THEN\nB\n&ELSEIF TRUE &THEN\nC\n&ENDIF\n"
        )),
        [(If, Undecided), (ElseIf, Undecided), (ElseIf, Undecided)]
    );
    assert_eq!(
        states(&format!(
            "&IF FALSE &THEN\nA\n&ELSEIF {GUESS} &THEN\nB\n&ELSEIF TRUE &THEN\nC\n&ELSE\nD\n&ENDIF\n"
        )),
        [
            (If, NotTaken),
            (ElseIf, Undecided),
            (ElseIf, Undecided),
            (Else, Undecided)
        ]
    );
}
