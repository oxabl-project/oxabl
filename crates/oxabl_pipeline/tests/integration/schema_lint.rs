//! The lint of `.df` files through the pipeline: the files before a configured
//! file are folded first, every span is in the root text, and the findings are
//! off when diagnostics are.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_pipeline::schema_lint::{FoldCache, lint_df_files, lint_df_text, lint_df_text_cached};
use oxabl_pipeline::{ConfigOverrides, PipelineConfig, ROOT_FILE_ID};
use oxabl_workspace::RealFileSystem;

const BASE: &str = "ADD TABLE \"for\"\n  AREA \"Schema Area\"\n\n\
                    ADD FIELD \"n\" OF \"for\" AS integer\n  POSITION 2\n\n.\n";

/// A delta that changes the field of `BASE` and names a reserved table of its
/// own.
const DELTA: &str = "UPDATE FIELD \"n\" OF \"for\"\n  FORMAT \">>9\"\n\n\
                     ADD TABLE \"each\"\n  AREA \"Schema Area\"\n\n.\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
    config: PipelineConfig,
}

fn workspace(toml: &str) -> Workspace {
    let dir = tempfile::TempDir::new().unwrap();
    let root = dir.path().to_path_buf();
    fs::create_dir_all(root.join("db")).unwrap();
    fs::write(root.join("db/a.df"), BASE).unwrap();
    fs::write(root.join("db/b.df"), DELTA).unwrap();
    fs::write(
        root.join("oxabl.toml"),
        format!("[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"db/a.df\", \"db/b.df\"]\n{toml}"),
    )
    .unwrap();
    let (config, warnings) = PipelineConfig::resolve(&root, &ConfigOverrides::default());
    assert!(warnings.is_empty(), "{warnings:?}");
    Workspace {
        _dir: dir,
        root,
        config,
    }
}

fn codes(diagnostics: &[oxabl_common::Diagnostic]) -> Vec<&'static str> {
    diagnostics.iter().map(|d| d.code.0).collect()
}

#[test]
fn the_configuration_lists_its_schema_files_in_load_order() {
    let ws = workspace("");
    let names: Vec<_> = ws
        .config
        .schema_files
        .iter()
        .map(|file| file.file_name().unwrap().to_string_lossy().into_owned())
        .collect();
    assert_eq!(names, ["a.df", "b.df"]);
}

#[test]
fn a_delta_reads_the_earlier_files_so_its_update_applies() {
    let ws = workspace("");
    let path = ws.config.schema_files[1].clone();
    let lint = lint_df_text(&ws.config, &RealFileSystem, &path, DELTA);
    assert!(
        !lint.loader.iter().any(|d| d.code.0 == "SCHEMA0020"),
        "the UPDATE finds the field of a.df: {:?}",
        lint.loader
    );
    assert!(lint.file.needs_earlier);
    assert_eq!(
        codes(&lint.findings),
        ["DF001"],
        "the delta's own table `each`"
    );
}

#[test]
fn a_file_linted_alone_has_no_earlier_files() {
    let ws = workspace("");
    let alone = ws.root.join("elsewhere.df");
    let lint = lint_df_text(&ws.config, &RealFileSystem, &alone, DELTA);
    assert!(
        lint.loader.iter().any(|d| d.code.0 == "SCHEMA0020"),
        "with nothing before it the UPDATE has no field to change: {:?}",
        lint.loader
    );
}

#[test]
fn every_span_is_in_the_root_text() {
    let ws = workspace("");
    let path = ws.config.schema_files[1].clone();
    let lint = lint_df_text(&ws.config, &RealFileSystem, &path, DELTA);
    assert!(!lint.findings.is_empty());
    for diagnostic in lint.findings.iter().chain(&lint.loader) {
        assert_eq!(diagnostic.span.file, ROOT_FILE_ID, "{diagnostic:?}");
        for label in &diagnostic.labels {
            assert_eq!(label.span.file, ROOT_FILE_ID, "{diagnostic:?}");
        }
        assert!((diagnostic.span.span.end as usize) <= DELTA.len());
    }
    let finding = &lint.findings[0];
    let span = finding.span.span;
    assert_eq!(&DELTA[span.start as usize..span.end as usize], "\"each\"");
}

#[test]
fn diagnostics_off_gives_no_finding() {
    let ws = workspace("\n[workspace.features]\ndiagnostics = false\n");
    let path = ws.config.schema_files[0].clone();
    let lint = lint_df_text(&ws.config, &RealFileSystem, &path, BASE);
    assert!(lint.findings.is_empty());
}

#[test]
fn a_rule_that_the_configuration_turns_off_gives_no_finding() {
    let ws = workspace("\n[workspace.lint]\nDF001 = \"off\"\n");
    let path = ws.config.schema_files[0].clone();
    let lint = lint_df_text(&ws.config, &RealFileSystem, &path, BASE);
    assert!(lint.findings.is_empty());
}

#[test]
fn the_files_are_linted_with_one_fold_in_load_order() {
    let ws = workspace("");
    let linted = lint_df_files(&ws.config, &RealFileSystem, &|_| true);
    let names: Vec<_> = linted
        .iter()
        .map(|(file, _)| file.file_name().unwrap().to_string_lossy().into_owned())
        .collect();
    assert_eq!(names, ["a.df", "b.df"]);
    let found: Vec<Vec<&str>> = linted
        .iter()
        .map(|(_, outcome)| codes(&outcome.as_ref().unwrap().1.findings))
        .collect();
    assert_eq!(found, [vec!["DF001"], vec!["DF001"]]);
    let delta = &linted[1].1.as_ref().unwrap().1;
    assert!(
        !delta.loader.iter().any(|d| d.code.0 == "SCHEMA0020"),
        "{:?}",
        delta.loader
    );
}

#[test]
fn a_selection_lints_only_the_selected_file_and_still_reads_the_ones_before_it() {
    let ws = workspace("");
    let only_delta = |file: &Path| file.ends_with("b.df");
    let linted = lint_df_files(&ws.config, &RealFileSystem, &only_delta);
    assert_eq!(linted.len(), 1);
    let (_, outcome) = &linted[0];
    let (text, lint) = outcome.as_ref().unwrap();
    assert_eq!(text, DELTA);
    assert!(!lint.loader.iter().any(|d| d.code.0 == "SCHEMA0020"));
    assert!(lint_df_files(&ws.config, &RealFileSystem, &|_| false).is_empty());
}

#[test]
fn a_selected_file_that_cannot_be_read_gives_its_error() {
    let ws = workspace("");
    fs::remove_file(ws.root.join("db/b.df")).unwrap();
    let linted = lint_df_files(&ws.config, &RealFileSystem, &|_| true);
    assert_eq!(linted.len(), 2);
    assert!(linted[0].1.is_ok());
    assert!(linted[1].1.is_err(), "an unread file is not a clean file");
}

#[test]
fn a_label_of_a_loader_diagnostic_is_placed_in_this_text() {
    let ws = workspace("");
    let twice = "ADD TABLE \"x\"\n\nADD TABLE \"x\"\n";
    let path = ws.config.schema_files[1].clone();
    let lint = lint_df_text(&ws.config, &RealFileSystem, &path, twice);
    let duplicate = lint
        .loader
        .iter()
        .find(|d| d.code.0 == "SCHEMA0010")
        .unwrap_or_else(|| {
            panic!(
                "a duplicate table is a loader diagnostic: {:?}",
                lint.loader
            )
        });
    assert_eq!(duplicate.labels.len(), 1);
    let label = &duplicate.labels[0];
    assert_eq!(label.span.file, ROOT_FILE_ID);
    let span = label.span.span;
    assert_eq!(&twice[span.start as usize..span.end as usize], "\"x\"");
}

#[test]
fn a_cached_fold_serves_the_same_files_and_a_changed_file_is_read_again() {
    let ws = workspace("");
    let delta = ws.config.schema_files[1].clone();
    let cache = FoldCache::new();
    let lint =
        |text: &str| lint_df_text_cached(&ws.config, &RealFileSystem, &delta, text, Some(&cache));

    let first = lint(DELTA);
    assert_eq!(first.folded_files, 1, "the first lint folds a.df");
    let second = lint(DELTA);
    assert_eq!(second.folded_files, 0, "the second lint takes the fold");
    assert_eq!(codes(&second.findings), codes(&first.findings));
    assert_eq!(codes(&second.loader), codes(&first.loader));
    assert_eq!(cache.len(), 1);

    // `a.df` names its table `fox` and not `for`, so the delta updates a field of a
    // table that is gone. The text has the same length and the same line count
    // as before, so only its hash tells the fold that it changed. No event is
    // needed: the fold is found by what the file holds.
    let renamed = BASE.replace("\"for\"", "\"fox\"");
    assert_eq!(renamed.len(), BASE.len());
    fs::write(ws.root.join("db/a.df"), &renamed).unwrap();
    let third = lint(DELTA);
    assert_eq!(third.folded_files, 1, "a changed file is folded again");
    assert!(
        third.loader.iter().any(|d| d.code.0 == "SCHEMA0020"),
        "the UPDATE has no table now: {:?}",
        third.loader
    );
    assert_eq!(
        cache.len(),
        2,
        "the old fold is kept until it is pushed out"
    );

    // An event that names the file frees the folds made from it.
    cache.forget(&[ws.root.join("db/a.df")]);
    assert!(cache.is_empty());
    assert_eq!(lint(DELTA).folded_files, 1);
}

#[test]
fn a_cache_keeps_at_most_two_folds() {
    let dir = tempfile::TempDir::new().unwrap();
    let root = dir.path();
    for name in ["a", "b", "c", "d"] {
        fs::write(
            root.join(format!("{name}.df")),
            format!("ADD TABLE \"t{name}\"\n  AREA \"Schema Area\"\n"),
        )
        .unwrap();
    }
    fs::write(
        root.join("oxabl.toml"),
        "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"a.df\", \"b.df\", \"c.df\", \"d.df\"]\n",
    )
    .unwrap();
    let (config, _) = PipelineConfig::resolve(root, &ConfigOverrides::default());
    let cache = FoldCache::new();
    for place in [3, 2, 1] {
        let path = config.schema_files[place].clone();
        let text = fs::read_to_string(&path).unwrap();
        let lint = lint_df_text_cached(&config, &RealFileSystem, &path, &text, Some(&cache));
        assert_eq!(lint.folded_files, place);
    }
    assert_eq!(cache.len(), 2, "the oldest fold went");
    // A document with no file before it needs no fold.
    let first = config.schema_files[0].clone();
    let text = fs::read_to_string(&first).unwrap();
    let lint = lint_df_text_cached(&config, &RealFileSystem, &first, &text, Some(&cache));
    assert_eq!(lint.folded_files, 0);
    assert_eq!(cache.len(), 2);
}
