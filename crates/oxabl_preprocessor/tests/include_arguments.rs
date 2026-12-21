//! What a run records about the arguments of an include, and whether a
//! condition that reads an argument is decided. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{BranchState, PreprocessedFile, Preprocessor};
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig, StatedEnvironment};

fn run(files: &[(&str, &str)], source: &str) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(*path), (*text).to_string());
    }
    let paths = vec![PathBuf::from("/inc")];
    let config = PreprocessorConfig {
        stated: StatedEnvironment {
            opsys: true,
            window_system: true,
            batch_mode: true,
            process_architecture: true,
        },
        ..PreprocessorConfig::default()
    };
    Preprocessor::new(&fs, &paths)
        .with_predefined(&config)
        .with_branch_tracking(true)
        .with_define_record(true)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

type Recorded = Vec<(Vec<String>, Vec<(String, String)>)>;

fn recorded(result: &PreprocessedFile) -> Recorded {
    result
        .include_arguments
        .iter()
        .map(|a| (a.positional.clone(), a.named.clone()))
        .collect()
}

fn strings(items: &[&str]) -> Vec<String> {
    items.iter().map(|s| (*s).to_string()).collect()
}

#[test]
fn an_include_without_arguments_records_none() {
    assert_eq!(recorded(&run(&[("/inc/a.i", "A")], "{a.i}")), []);
}

#[test]
fn an_include_with_arguments_records_them() {
    let files = [("/inc/a.i", "A")];
    assert_eq!(
        recorded(&run(&files, "{a.i x}")),
        [(strings(&["x"]), vec![])]
    );
    assert_eq!(
        recorded(&run(&files, "{a.i &n=1}")),
        [(strings(&["1"]), vec![("n".to_string(), "1".to_string())])]
    );
    assert_eq!(
        recorded(&run(&files, "{a.i x y &n=1}")),
        [(
            strings(&["x", "y", "1"]),
            vec![("n".to_string(), "1".to_string())]
        )]
    );
}

#[test]
fn an_argument_that_a_decided_call_passes_decides_the_condition_that_reads_it() {
    let files = [(
        "/inc/inc.i",
        "&IF \"{1}\" = \"a\" &THEN\nX\n&ELSE\nY\n&ENDIF\n",
    )];
    let states = |source: &str| -> Vec<BranchState> {
        run(&files, source)
            .branches
            .iter()
            .map(|b| b.state)
            .collect()
    };
    assert_eq!(
        states("{inc.i a}"),
        [BranchState::Taken, BranchState::NotTaken]
    );
    assert_eq!(
        states("{inc.i b}"),
        [BranchState::NotTaken, BranchState::Taken]
    );
}

#[test]
fn an_argument_that_a_guessed_call_passes_decides_nothing() {
    let files = [(
        "/inc/inc.i",
        "&IF \"{1}\" = \"a\" &THEN\nX\n&ELSE\nY\n&ENDIF\n",
    )];
    let result = run(
        &files,
        "&IF SEARCH(\"x\") = ? &THEN\nA\n&ELSE\n{inc.i a}\n&ENDIF\n",
    );
    assert!(
        result
            .branches
            .iter()
            .all(|b| b.state == BranchState::Undecided),
        "{:?}",
        result.branches
    );
}
