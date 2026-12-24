//! What `with_varying_environment` says can differ between two compiles of the
//! same files.

use oxabl_common::FileId;
use oxabl_preprocessor::{BranchState, PreprocessedFile, Preprocessor};
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig, StatedEnvironment};

/// Preprocess `source` with every built-in name stated, next to `acme/m.i`.
fn preprocess(source: &str, varying: bool) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    fs.insert("/r/acme/m.i".into(), "{1}");
    let config = PreprocessorConfig {
        stated: StatedEnvironment {
            opsys: true,
            window_system: true,
            batch_mode: true,
            process_architecture: true,
        },
        proversion: Some("12.8".to_string()),
        databases: Some(vec!["sports".to_string()]),
        ..PreprocessorConfig::default()
    };
    let paths = ["/r".into()];
    Preprocessor::new(&fs, &paths)
        .with_predefined(&config)
        .with_branch_tracking(true)
        .with_varying_environment(varying)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

/// The state of the first branch of `&IF condition`.
fn state(condition: &str, varying: bool) -> BranchState {
    let source = format!("&IF {condition} &THEN\nx\n&ENDIF\n");
    preprocess(&source, varying).branches[0].state
}

#[test]
fn a_branch_that_reads_the_environment_is_undecided() {
    for condition in [
        "OPSYS = \"UNIX\"",
        "PROVERSION >= \"12\"",
        "DBTYPE(\"sports\") = \"PROGRESS\"",
        "CONNECTED(\"sports\")",
        "\"{&OPSYS}\" = \"UNIX\"",
        "\"{&batch-mode}\" = \"yes\"",
        "{&PROCESS-ARCHITECTURE} = 64",
        "\"{&SEQUENCE}\" = \"0\"",
        "\"a\" < \"b\"",
    ] {
        assert_eq!(
            state(condition, true),
            BranchState::Undecided,
            "{condition}"
        );
    }
}

#[test]
fn without_the_mode_a_stated_environment_decides() {
    for condition in ["OPSYS = \"UNIX\"", "\"{&OPSYS}\" = \"UNIX\""] {
        assert_eq!(state(condition, false), BranchState::Taken, "{condition}");
    }
    let plain = preprocess("{&OPSYS}\n", false);
    assert!(plain.varying_sites.is_empty());
}

#[test]
fn the_mode_does_not_change_the_text() {
    let source = "&IF OPSYS = \"UNIX\" &THEN\n{&OPSYS}\n&ELSE\nb\n&ENDIF\n{acme/m.i c}\n";
    assert_eq!(
        preprocess(source, true).to_text(),
        preprocess(source, false).to_text()
    );
}

#[test]
fn each_reference_to_an_unknown_value_is_a_varying_site() {
    for (source, expected) in [
        ("{&OPSYS}", &["{&OPSYS}"][..]),
        ("{&nowhere}", &[]),
        ("&SCOPED-DEFINE a b\n{&a}", &[]),
        ("&SCOPED-DEFINE a {&OPSYS}\n{&a}", &["{&a}"]),
        ("{acme/{&OPSYS}.i}", &["{acme/{&OPSYS}.i}"]),
        ("&SCOPED-DEFINE b {&OPSYS}\n{&a-{&b}}", &["{&a-{&b}}"]),
        ("{acme/m.i c}", &[]),
        ("{acme/m.i {&OPSYS}}", &["{1}"]),
    ] {
        let result = preprocess(source, true);
        let mut found: Vec<&str> = result
            .varying_sites
            .iter()
            .map(|site| {
                let text = result.source(site.file).unwrap();
                &text[site.span.start as usize..site.span.end as usize]
            })
            .collect();
        found.sort_unstable();
        let mut expected = expected.to_vec();
        expected.sort_unstable();
        found.dedup();
        assert_eq!(found, expected, "{source}");
    }
}
