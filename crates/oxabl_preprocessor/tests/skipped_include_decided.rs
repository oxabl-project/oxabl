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

#[test]
fn a_computed_include_name_is_never_decided() {
    let source = "&IF FALSE &THEN\n{{&p}x.i}\n&ENDIF\n";
    assert_eq!(
        decided(&preprocess(source, true, true)),
        [("{&p}x.i", false)]
    );
}

#[test]
fn a_condition_that_reads_a_computed_name_is_not_key_safe() {
    for source in [
        "&IF \"{&FILE-NAME}\" BEGINS \"m\" &THEN\nA\n&ELSE\n{gone.i}\n&ENDIF\n",
        "&IF {&LINE-NUMBER} = 1 &THEN\nA\n&ELSE\n{gone.i}\n&ENDIF\n",
        "&IF {&SEQUENCE} = 0 &THEN\nA\n&ELSE\n{gone.i}\n&ENDIF\n",
        // The chain around it is not safe either.
        "&IF {&SEQUENCE} = 0 &THEN\n&IF FALSE &THEN\n{gone.i}\n&ENDIF\n&ENDIF\n",
        "&IF {&SEQUENCE} = 7 &THEN\nA\n&ELSEIF TRUE &THEN\nB\n&ELSE\n{gone.i}\n&ENDIF\n",
    ] {
        assert_eq!(
            decided(&preprocess(source, true, true)),
            [("gone.i", false)],
            "{source:?}"
        );
    }
}

#[test]
fn a_computed_name_baked_into_a_define_taints_the_conditions_after_it() {
    let source = "&SCOP where {&FILE-NAME}\n&IF \"{&where}\" = \"x\" &THEN\n{gone.i}\n&ENDIF\n";
    assert_eq!(
        decided(&preprocess(source, true, true)),
        [("gone.i", false)]
    );
    // Read in the text only, it changes no decision.
    let source = "MESSAGE \"{&FILE-NAME}\".\n&IF FALSE &THEN\n{gone.i}\n&ENDIF\n";
    assert_eq!(decided(&preprocess(source, true, true)), [("gone.i", true)]);
}

#[test]
fn a_branch_that_an_earlier_safe_condition_skips_stays_safe() {
    let source = "&IF TRUE &THEN\nA\n&ELSEIF {&SEQUENCE} = 5 &THEN\n{gone.i}\n&ENDIF\n";
    assert_eq!(decided(&preprocess(source, true, true)), [("gone.i", true)]);
}

#[test]
fn a_condition_that_orders_two_strings_is_not_key_safe() {
    for condition in [
        "\"a\" < \"b\"",
        "\"a\" LT \"b\"",
        "\"b\" > \"a\"",
        "\"b\" GT \"a\"",
        "\"a\" <= \"b\"",
        "\"a\" LE \"b\"",
        "\"b\" >= \"a\"",
        "\"b\" GE \"a\"",
        "MAXIMUM(\"a\", \"b\") = \"b\"",
        "MINIMUM(\"a\", \"b\") = \"a\"",
        // The value of a name is a string too.
        "\"{&v}\" < \"b\"",
    ] {
        // The editor still gets the branch the evaluator computes.
        let taken = format!("&SCOP v a\n&IF {condition} &THEN\nA\n&ELSE\n{{gone.i}}\n&ENDIF\n");
        let dead =
            format!("&SCOP v a\n&IF NOT ({condition}) &THEN\nA\n&ELSE\n{{gone.i}}\n&ENDIF\n");
        for source in [taken, dead] {
            let result = preprocess(&source, true, true);
            assert!(
                result.skipped_includes.iter().all(|s| !s.decided),
                "{source:?}: {:?}",
                decided(&result)
            );
        }
    }
}

#[test]
fn an_ordering_of_numbers_and_an_equality_of_strings_stay_key_safe() {
    for condition in [
        "1 < 2",
        "\"a\" = \"a\"",
        "\"a\" <> \"b\"",
        "\"a\" BEGINS \"b\"",
        "MAXIMUM(1, 2) = 2",
    ] {
        let source = format!(
            "&IF {condition} &THEN\nA\n&ELSE\n{{gone.i}}\n&ENDIF\n&IF NOT ({condition}) &THEN\n{{gone2.i}}\n&ENDIF\n"
        );
        let result = preprocess(&source, true, true);
        assert!(
            result.skipped_includes.iter().all(|s| s.decided),
            "{condition}: {:?}",
            decided(&result)
        );
    }
}
