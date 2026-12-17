//! Whether an include in a branch that is not taken sits in a branch that the
//! run decided, which is what lets a build ignore it when its file is missing.

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig, StatedEnvironment};

fn preprocess(source: &str, track: bool, stated: bool) -> PreprocessedFile {
    let fs = InMemoryFileSystem::new();
    let config = PreprocessorConfig {
        stated: StatedEnvironment {
            opsys: stated,
            window_system: stated,
            batch_mode: stated,
            process_architecture: stated,
        },
        ..PreprocessorConfig::default()
    };
    Preprocessor::new(&fs, &[])
        .with_predefined(&config)
        .with_branch_tracking(track)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

fn decided(result: &PreprocessedFile) -> Vec<(&str, bool)> {
    result
        .skipped_includes
        .iter()
        .map(|skipped| (skipped.name.as_str(), skipped.decided))
        .collect()
}

#[test]
fn an_include_in_a_branch_that_a_known_name_leaves_is_decided() {
    let source = "&SCOP flag \"no\"\n&IF {&flag} = \"yes\" &THEN\n{gone.i}\n&ENDIF\n";
    assert_eq!(decided(&preprocess(source, true, true)), [("gone.i", true)]);
}

#[test]
fn an_include_in_the_branch_after_a_decided_condition_is_decided() {
    let source = "&IF opsys = 'UNIX' &THEN\nA\n&ELSE\n{gone.i}\n&ENDIF\n";
    assert_eq!(decided(&preprocess(source, true, true)), [("gone.i", true)]);
}

#[test]
fn an_include_in_a_branch_chosen_on_a_guess_is_not_decided() {
    let source = "&IF SEARCH(\"flag.txt\") = ? &THEN\n{gone.i}\n&ENDIF\n";
    assert_eq!(
        decided(&preprocess(source, true, true)),
        [("gone.i", false)]
    );
}

#[test]
fn an_include_below_a_branch_chosen_on_a_guess_is_not_decided() {
    let source = "&IF SEARCH(\"flag.txt\") = ? &THEN\n&IF FALSE &THEN\n{gone.i}\n&ENDIF\n&ENDIF\n";
    assert_eq!(
        decided(&preprocess(source, true, true)),
        [("gone.i", false)]
    );
}

#[test]
fn a_condition_on_a_default_environment_key_is_decided_only_when_the_key_is_stated() {
    let source = "&IF opsys = 'msdos' &THEN\n{gone.i}\n&ENDIF\n";
    assert_eq!(
        decided(&preprocess(source, true, false)),
        [("gone.i", false)]
    );
    assert_eq!(decided(&preprocess(source, true, true)), [("gone.i", true)]);
}

#[test]
fn nothing_is_decided_without_branch_tracking() {
    let source = "&IF FALSE &THEN\n{gone.i}\n&ENDIF\n";
    assert_eq!(
        decided(&preprocess(source, false, true)),
        [("gone.i", false)]
    );
}
