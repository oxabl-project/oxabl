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

/// The text of each `&IF` chain, by the file that holds it.
fn chains(source: &str, include: &str) -> Vec<(FileId, String)> {
    let mut fs = InMemoryFileSystem::new();
    fs.insert("/inc.i".into(), include);
    let main = FileId::new(1);
    let result = Preprocessor::new(&fs, &["/".into()])
        .process_named(main, "main.p", source)
        .unwrap();
    result
        .conditional_chains
        .iter()
        .map(|chain| {
            let text = if chain.file == main { source } else { include };
            let (start, end) = (chain.span.start as usize, chain.span.end as usize);
            (chain.file, text[start..end].to_string())
        })
        .collect()
}

#[test]
fn a_chain_goes_from_its_if_to_the_end_of_its_endif() {
    // The line end after an `&ENDIF` is part of the directive.
    let inner = "&IF TRUE &THEN B &ENDIF\n";
    let outer = format!("&IF FALSE &THEN\nA\n&ELSE\n{inner}&ENDIF\n");
    let found = chains(&format!("x = 1.\n{outer}y = 2.\n"), "");
    let texts: Vec<&str> = found.iter().map(|(_, text)| text.as_str()).collect();
    assert_eq!(texts, [inner, outer.as_str()]);

    let found = chains("x = &IF TRUE &THEN 1 &ENDIF.\n", "");
    assert_eq!(found.len(), 1);
    assert_eq!(found[0].1, "&IF TRUE &THEN 1 &ENDIF");
}

#[test]
fn a_chain_with_no_endif_goes_to_the_end_of_its_file() {
    let include = "a = 1.\n&IF TRUE &THEN\nb = 2.\n";
    let found = chains("{inc.i}\nx = 1.\n", include);
    assert_eq!(found.len(), 1);
    assert_ne!(found[0].0, FileId::new(1));
    assert_eq!(found[0].1, "&IF TRUE &THEN\nb = 2.\n");
}
