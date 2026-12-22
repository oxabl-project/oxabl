use std::fs::{self, File};
use std::path::Path;
use std::time::{Duration, SystemTime};

use oxabl_pipeline::{ConfigOverrides, PipelineConfig};

use super::{Ask, Hygiene, judge};
use crate::config::BuildWorkspace;

/// A project in a temporary directory: `ws` is the root, so that a test can
/// put files outside it.
struct Project {
    temp: tempfile::TempDir,
}

const ALL: Ask = Ask {
    hidden: true,
    orphans: true,
    stale: true,
};

/// The time of every file that [`Project::file`] writes, far from the clock.
fn base_time() -> SystemTime {
    SystemTime::UNIX_EPOCH + Duration::from_secs(1_700_000_000)
}

impl Project {
    fn new(sources: &str) -> Self {
        let project = Project {
            temp: tempfile::tempdir().unwrap(),
        };
        project.file(
            "oxabl.toml",
            format!("[workspace]\nname = \"t\"\n\n[workspace.sources]\n{sources}\n"),
        );
        project
    }

    fn root(&self) -> std::path::PathBuf {
        oxabl_common::canonical_path(self.temp.path())
            .unwrap()
            .join("ws")
    }

    fn file(&self, path: &str, text: impl AsRef<[u8]>) {
        let path = self.root().join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(&path, text).unwrap();
        set_time(&path, base_time());
    }

    fn newer(&self, path: &str) {
        set_time(
            &self.root().join(path),
            base_time() + Duration::from_secs(60),
        );
    }

    fn judge(&self) -> Hygiene {
        let root = self.root();
        let workspace = BuildWorkspace::open(Some(&root)).unwrap();
        let (pipeline, _) = PipelineConfig::resolve(&root, &ConfigOverrides::default());
        judge(&workspace, &pipeline, ALL).unwrap()
    }

    fn name(&self, path: &Path) -> String {
        let shown = path.strip_prefix(self.root()).unwrap_or(path);
        shown.to_string_lossy().replace('\\', "/")
    }

    /// Every finding as a line of text, in the order of the lists.
    fn findings(&self) -> Vec<String> {
        let hygiene = self.judge();
        let mut lines = Vec::new();
        for hidden in &hygiene.hidden {
            lines.push(format!(
                "hidden {} by {}",
                self.name(&hidden.path),
                self.name(&hidden.by)
            ));
        }
        for orphan in &hygiene.orphans {
            lines.push(format!("orphan {}", self.name(&orphan.path)));
        }
        for stale in &hygiene.stale {
            lines.push(format!(
                "stale {} older than {}",
                self.name(&stale.path),
                self.name(&stale.input)
            ));
        }
        for file in &hygiene.not_judged {
            lines.push(format!(
                "not-judged {} {}",
                self.name(&file.path),
                file.reason.as_str()
            ));
        }
        lines
    }
}

fn set_time(path: &Path, time: SystemTime) {
    let file = File::options().write(true).open(path).unwrap();
    file.set_modified(time).unwrap();
}

#[test]
fn rcode_with_no_source_is_an_orphan() {
    let project = Project::new("include_paths = [\"src\", \"rcode\"]");
    project.file("rcode/gone.r", "r");
    project.file("rcode/a/kept.r", "r");
    project.file("src/A/Kept.P", "message 1.");
    project.file("src/beside.r", "r");
    project.file("src/beside.w", "message 1.");
    project.file("rcode/pkg/Thing.r", "r");
    project.file("src/pkg/Thing.cls", "class pkg.Thing: end class.");
    assert_eq!(project.findings(), ["orphan rcode/gone.r"]);
}

#[test]
fn a_source_of_a_configured_extension_counts_and_an_include_does_not() {
    let project = Project::new("root_extensions = [\"p\", \"pp\"]");
    project.file("a.r", "r");
    project.file("a.pp", "message 1.");
    project.file("b.r", "r");
    project.file("b.i", "message 1.");
    assert_eq!(project.findings(), ["orphan b.r"]);
}

#[test]
fn a_file_of_an_unknown_extension_keeps_rcode_from_being_judged() {
    let project = Project::new("include_paths = [\"rcode\", \"src\"]");
    project.file("rcode/beside.r", "r");
    project.file("rcode/beside.xyz", "?");
    project.file("rcode/named.r", "r");
    project.file("src/named.abc", "?");
    assert_eq!(
        project.findings(),
        [
            "not-judged rcode/beside.r unknown-source",
            "not-judged rcode/named.r unknown-source"
        ]
    );
}

#[test]
fn rcode_below_no_entry_is_not_judged_unless_its_source_is_beside_it() {
    let project = Project::new("include_paths = [\"src\"]");
    project.file("src/keep.i", "message 1.");
    project.file("saved/a.r", "r");
    project.file("saved/b.r", "r");
    project.file("saved/b.p", "message 1.");
    project.file("saved/c.r", "r");
    project.file("saved/c.xyz", "?");
    assert_eq!(
        project.findings(),
        [
            "not-judged saved/a.r off-propath",
            "not-judged saved/c.r unknown-source"
        ]
    );
}

#[test]
fn delivered_and_owned_rcode_is_not_judged() {
    let project = Project::new("rcode_only = [\"vendor\"]\nexclude = [\"old/**\"]\ndlc = \"oe\"");
    project.file("oe/gui/q.r", "r");
    project.file("vendor/lib/x.r", "r");
    project.file("out/.oxabl-output", "");
    project.file("out/y.r", "r");
    project.file("installed/z.r", "r");
    project.file(".oxabl/build/installed", "{\"path\":\"installed/z.r\"}\n");
    project.file(".oxabl/build/stage/w.r", "r");
    project.file("old/v.r", "r");
    project.file("own/u.r", "r");
    assert_eq!(project.findings(), ["orphan own/u.r"]);
}

#[test]
fn an_excluded_source_is_still_a_source() {
    let project = Project::new("exclude = [\"gen/**\"]\ninclude_paths = [\"rcode\", \"gen\"]");
    project.file("rcode/a.r", "r");
    project.file("gen/a.p", "message 1.");
    assert_eq!(project.findings(), Vec::<String>::new());
}

#[test]
fn a_source_in_a_root_relative_entry_counts() {
    let project =
        Project::new("include_paths = [\"rcode\"]\nroot_relative_include_paths = [\"rf\"]");
    project.file("rcode/x.r", "r");
    project.file("d/main.p", "message 1.");
    project.file("d/rf/x.p", "message 1.");
    assert_eq!(project.findings(), Vec::<String>::new());
}

#[cfg(unix)]
#[test]
fn a_link_is_not_removable_and_an_alias_of_a_folder_counts_once() {
    use std::os::unix::fs::symlink;
    let project = Project::new("");
    project.file("real/a.r", "r");
    project.file("../away/b.r", "r");
    project.file("../away/c.r", "r");
    let root = project.root();
    symlink("real", root.join("alias")).unwrap();
    symlink("../away/b.r", root.join("b.r")).unwrap();
    symlink("../away", root.join("outside")).unwrap();
    assert_eq!(
        project.findings(),
        [
            "orphan real/a.r",
            "not-judged b.r link",
            "not-judged outside/b.r link",
            "not-judged outside/c.r link",
        ]
    );
}

#[cfg(unix)]
#[test]
fn a_link_to_a_source_that_is_gone_keeps_rcode_from_being_judged() {
    let project = Project::new("include_paths = [\"rcode\", \"src\"]");
    project.file("rcode/a.r", "r");
    project.file("rcode/b.r", "r");
    project.file("src/keep.i", "");
    let root = project.root();
    std::os::unix::fs::symlink("nowhere", root.join("src/a.p")).unwrap();
    std::os::unix::fs::symlink("nowhere", root.join("rcode/b.p")).unwrap();
    project.file("saved/c.r", "r");
    std::os::unix::fs::symlink("nowhere", root.join("saved/c.p")).unwrap();
    assert_eq!(
        project.findings(),
        [
            "not-judged rcode/a.r unknown-source",
            "not-judged rcode/b.r unknown-source",
            "not-judged saved/c.r unknown-source"
        ]
    );
}

#[test]
fn rcode_outside_the_root_is_listed_and_never_an_orphan() {
    let project = Project::new("include_paths = [\"../shared\"]");
    project.file("../shared/a.r", "r");
    project.file("../shared/b.p", "message 1.");
    project.file("../shared/b.r", "r");
    project.newer("../shared/b.p");
    let findings = project.findings();
    assert!(
        findings[1].ends_with("shared/b.r outside-root"),
        "{findings:?}"
    );
    assert!(findings.iter().all(|line| line.starts_with("not-judged")));
    fs::remove_file(project.root().join("../shared/b.r")).unwrap();
    assert_eq!(
        project.findings().len(),
        1,
        "one not-judged file: {:?}",
        project.findings()
    );
    assert!(project.findings()[0].ends_with("shared/a.r outside-root"));
}

#[test]
fn rcode_older_than_its_source_or_an_include_is_stale() {
    let project = Project::new("include_paths = [\"src\", \"rcode\"]");
    project.file("src/a.p", "message 1.");
    project.file("rcode/a.r", "r");
    project.newer("src/a.p");
    project.file("src/b.p", "{mid.i}");
    project.file("src/mid.i", "{deep.i}");
    project.file("src/deep.i", "message 1.");
    project.file("rcode/b.r", "r");
    project.newer("src/deep.i");
    project.file("src/c.p", "message 1.");
    project.file("rcode/c.r", "r");
    assert_eq!(
        project.findings(),
        [
            "stale rcode/a.r older than src/a.p",
            "stale rcode/b.r older than src/deep.i",
        ]
    );
}

#[test]
fn the_source_beside_rcode_wins_over_the_one_of_an_entry() {
    let project = Project::new("include_paths = [\"src\", \"other\"]");
    project.file("other/a.p", "message 1.");
    project.file("other/a.r", "r");
    project.file("src/a.p", "message 1.");
    project.newer("src/a.p");
    let findings = project.findings();
    assert!(
        findings.iter().all(|line| !line.starts_with("stale")),
        "{findings:?}"
    );
}

#[test]
fn an_analysis_that_cannot_name_every_input_judges_nothing() {
    let project = Project::new("");
    let encrypted: Vec<u8> = std::iter::once(0x11)
        .chain((1..64).map(|b| b | 0x80))
        .collect();
    let cases: [(&str, &[u8], &str); 7] = [
        (
            "panics",
            b"/* OXABL-TEST-PANIC:analyze */",
            "incomplete-preprocessing",
        ),
        (
            "lost",
            b"&IF TRUE &THEN\nmessage 1.",
            "incomplete-preprocessing",
        ),
        ("missing", b"{gone.i}", "unresolved-include"),
        ("nested", b"{has-gone.i}", "unresolved-include"),
        ("broken", b"procedure : . end end.", "parse-recovered"),
        ("secret", &encrypted, "unknown-source"),
        ("hidden-include", b"{secret.i}", "unresolved-include"),
    ];
    project.file("has-gone.i", "{gone.i}");
    project.file("secret.i", &encrypted);
    let mut expected = Vec::new();
    for (name, text, reason) in cases {
        project.file(&format!("{name}.p"), text);
        project.file(&format!("{name}.r"), "r");
        project.newer(&format!("{name}.p"));
        expected.push(format!("not-judged {name}.r {reason}"));
    }
    project.file("two.p", "message 1.");
    project.file("two.w", "message 1.");
    project.file("two.r", "r");
    project.newer("two.p");
    expected.push("not-judged two.r unknown-source".to_string());
    expected.sort();
    assert_eq!(project.findings(), expected);
}

#[test]
fn a_file_of_a_later_entry_with_other_bytes_is_hidden() {
    let project = Project::new("include_paths = [\"first\", \"second\"]");
    project.file("first/a.p", "message 1.");
    project.file("second/a.p", "message 2.");
    project.file("first/b.i", "message 1.");
    project.file("second/b.i", "message 2.");
    project.file("first/same.p", "message 1.");
    project.file("second/same.p", "message 1.");
    project.file("first/c.r", "r");
    project.file("second/c.p", "message 1.");
    project.file("first/d.r", "r");
    project.file("second/d.i", "message 1.");
    project.file("second/e.r", "r");
    project.file("second/e.p", "message 1.");
    let findings = project.findings();
    let hidden: Vec<&String> = findings
        .iter()
        .filter(|l| l.starts_with("hidden"))
        .collect();
    assert_eq!(
        hidden,
        [
            "hidden second/a.p by first/a.p",
            "hidden second/b.i by first/b.i",
            "hidden second/c.p by first/c.r",
        ]
    );
}

#[test]
fn names_are_compared_as_the_project_finds_files() {
    let exact = Project::new("include_paths = [\"first\", \"second\"]");
    let folded =
        Project::new("include_paths = [\"first\", \"second\"]\ncase_insensitive_lookup = true");
    for project in [&exact, &folded] {
        project.file("first/Sub/A.p", "message 1.");
        project.file("second/sub/a.p", "message 2.");
    }
    if !cfg!(windows) {
        assert_eq!(exact.findings(), Vec::<String>::new());
    }
    assert_eq!(
        folded.findings(),
        ["hidden second/sub/a.p by first/Sub/A.p"]
    );
}

#[test]
fn what_hides_on_purpose_is_not_reported() {
    // The r-code that the build installed, and a directory of the root-relative paths.
    let project = Project::new(
        "include_paths = [\"rcode\", \"src\"]\nroot_relative_include_paths = [\"over\"]\nexclude = [\"src/gen/**\"]",
    );
    project.file("rcode/.oxabl-output", "");
    project.file("rcode/a.r", "r");
    project.file("src/a.p", "message 1.");
    project.file("src/b.p", "message 1.");
    project.file("src/over/b.p", "message 2.");
    project.file("rcode/gen/c.p", "message 1.");
    project.file("src/gen/c.p", "message 2.");
    assert_eq!(project.findings(), Vec::<String>::new());
}

#[cfg(unix)]
#[test]
fn a_delivered_directory_protects_its_rcode_by_any_spelling() {
    let project = Project::new("rcode_only = [\"Vendor\", \"linked\"]");
    project.file("vendor/a.r", "r");
    project.file("real/b.r", "r");
    std::os::unix::fs::symlink("real", project.root().join("linked")).unwrap();
    project.file("own/c.r", "r");
    assert_eq!(project.findings(), ["orphan own/c.r"]);
}

#[test]
fn an_entry_that_is_not_there_or_is_empty_can_hold_any_source() {
    let project = Project::new("include_paths = [\".\", \"../share\"]");
    project.file("foo.r", "r");
    project.file("other.p", "message 1.");
    assert_eq!(project.findings(), ["not-judged foo.r empty-entry"]);
    fs::create_dir(project.root().join("../share")).unwrap();
    assert_eq!(project.findings(), ["not-judged foo.r empty-entry"]);
    project.file("../share/other.p", "message 1.");
    assert_eq!(project.findings(), ["orphan foo.r"]);
}

#[test]
fn rcode_of_an_output_directory_that_no_entry_names_is_not_an_orphan() {
    let project = Project::new("");
    project.file("src/a/foo.p", "message 1.");
    project.file("src/a/gone.p", "message 1.");
    project.file("bin/a/foo.r", "r");
    // A source that moved leaves its r-code beside other sources.
    project.file("src/b/gone.r", "r");
    project.file("src/b/more.p", "message 1.");
    assert_eq!(
        project.findings(),
        [
            "orphan src/b/gone.r",
            "not-judged bin/a/foo.r source-elsewhere"
        ]
    );
}
