//! Black-box tests of `cargo xtask ci --is-version-only` on synthetic repositories.

use std::path::PathBuf;
use std::process::Command;

const TOML: &str = "[package]\nname = \"alpha\"\nversion = \"1.0.0\"\n\n[dependencies]\nbeta = { path = \"../beta\", version = \"1.0.0\" }\nserde = { version = \"1\" }\n";
const LOCK: &str = "version = 4\n\n[[package]]\nname = \"alpha\"\nversion = \"1.0.0\"\ndependencies = [\n \"beta\",\n]\n\n[[package]]\nname = \"serde\"\nversion = \"1.0.1\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"abc\"\n";
const JSON: &str = "{\n  \"name\": \"ext\",\n  \"version\": \"1.0.0\",\n  \"main\": \"a.js\",\n  \"tomlValidation\": [\n    {\n      \"fileMatch\": \"oxabl.toml\",\n      \"url\": \"https://github.com/oxabl-project/oxabl/releases/download/oxabl-v1.0.0/oxabl.schema.json\"\n    }\n  ]\n}\n";

struct Repo(PathBuf);

impl Repo {
    fn new(name: &str) -> Repo {
        let dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join(name);
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(dir.join("crates/alpha")).expect("create dirs");
        std::fs::create_dir_all(dir.join("clients/vscode")).expect("create dirs");
        let repo = Repo(dir);
        repo.git(&["init", "-q", "-b", "master"]);
        repo.git(&["config", "user.email", "t@example.com"]);
        repo.git(&["config", "user.name", "t"]);
        repo.git(&["config", "commit.gpgsign", "false"]);
        repo.write("crates/alpha/Cargo.toml", TOML);
        repo.write("crates/alpha/src.rs", "fn main() {}\n");
        repo.write("Cargo.lock", LOCK);
        repo.write("clients/vscode/package.json", JSON);
        repo.write("crates/alpha/CHANGELOG.md", "# Changelog\n");
        repo.write(".release-please-manifest.json", "{\"a\": \"1.0.0\"}\n");
        repo.git(&["add", "."]);
        repo.git(&["commit", "-q", "-m", "base"]);
        repo.git(&["branch", "base"]);
        repo
    }

    fn git(&self, arguments: &[&str]) {
        let output = Command::new("git")
            .args(arguments)
            .current_dir(&self.0)
            .output()
            .expect("run git");
        assert!(
            output.status.success(),
            "git {arguments:?}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    fn write(&self, file: &str, text: &str) {
        let path = self.0.join(file);
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent).expect("create directory");
        }
        std::fs::write(path, text).expect("write file");
    }

    fn edit(&self, file: &str, from: &str, to: &str) {
        let text = std::fs::read_to_string(self.0.join(file)).expect("read file");
        assert!(text.contains(from), "{file} has no {from}");
        self.write(file, &text.replace(from, to));
    }

    /// Commit the working tree on a branch, and ask the binary.
    fn is_version_only(&self) -> bool {
        self.git(&["add", "-A"]);
        self.git(&["commit", "-q", "--allow-empty", "-m", "change"]);
        Command::new(env!("CARGO_BIN_EXE_xtask"))
            .args(["ci", "--is-version-only", "--base", "base"])
            .current_dir(&self.0)
            .status()
            .expect("run xtask")
            .success()
    }

    fn bump(&self) {
        self.edit(
            "crates/alpha/Cargo.toml",
            "version = \"1.0.0\"",
            "version = \"1.1.0\"",
        );
        self.edit(
            "Cargo.lock",
            "name = \"alpha\"\nversion = \"1.0.0\"",
            "name = \"alpha\"\nversion = \"1.1.0\"",
        );
        self.edit(
            "clients/vscode/package.json",
            "\"version\": \"1.0.0\"",
            "\"version\": \"1.1.0\"",
        );
        self.edit(
            "clients/vscode/package.json",
            "download/oxabl-v1.0.0/",
            "download/oxabl-v1.1.0/",
        );
        self.edit(
            "crates/alpha/CHANGELOG.md",
            "# Changelog",
            "# Changelog\n\n## 1.1.0\n- things",
        );
        self.edit(".release-please-manifest.json", "1.0.0", "1.1.0");
    }
}

impl Drop for Repo {
    fn drop(&mut self) {
        std::fs::remove_dir_all(&self.0).ok();
    }
}

#[test]
fn a_release_bump_is_version_only() {
    let repo = Repo::new("vo-release");
    repo.bump();
    assert!(repo.is_version_only());
}

#[test]
fn a_first_release_that_adds_a_changelog_is_version_only() {
    let repo = Repo::new("vo-first-changelog");
    repo.bump();
    repo.write("crates/beta/CHANGELOG.md", "# Changelog\n\n## 0.1.0\n");
    assert!(repo.is_version_only());
}

#[test]
fn a_new_crate_with_its_changelog_is_not_version_only() {
    let repo = Repo::new("vo-new-crate");
    repo.bump();
    repo.write("crates/beta/CHANGELOG.md", "# Changelog\n");
    repo.write(
        "crates/beta/Cargo.toml",
        "[package]\nname = \"beta\"\nversion = \"0.1.0\"\n",
    );
    assert!(!repo.is_version_only());
}

#[test]
fn an_empty_diff_is_not_version_only() {
    assert!(!Repo::new("vo-empty").is_version_only());
}

#[test]
fn a_code_line_is_not_version_only() {
    let repo = Repo::new("vo-code");
    repo.bump();
    repo.edit("crates/alpha/src.rs", "main", "other");
    assert!(!repo.is_version_only());
}

#[test]
fn a_new_untracked_file_is_not_version_only() {
    let repo = Repo::new("vo-untracked");
    repo.bump();
    repo.write("crates/alpha/new.rs", "x\n");
    // `is_version_only` stages everything; check the untracked case before that.
    let status = Command::new(env!("CARGO_BIN_EXE_xtask"))
        .args(["ci", "--is-version-only", "--base", "base"])
        .current_dir(&repo.0)
        .status()
        .expect("run xtask");
    assert!(!status.success());
}

#[test]
fn a_non_version_line_of_a_cargo_toml_is_not_version_only() {
    for (from, to) in [
        ("[dependencies]\n", "[dependencies]\ngamma = \"1\"\n"),
        ("[dependencies]\n", "[features]\nx = []\n\n[dependencies]\n"),
        (
            "path = \"../beta\", version = \"1.0.0\"",
            "path = \"../beta\", version = \"1.0.0\", optional = true",
        ),
        ("serde = { version = \"1\" }", "serde = { version = \"2\" }"),
    ] {
        let repo = Repo::new("vo-toml");
        repo.edit("crates/alpha/Cargo.toml", from, to);
        assert!(!repo.is_version_only(), "{from} -> {to}");
    }
}

#[test]
fn a_dependency_line_that_changes_more_than_its_version_is_not_version_only() {
    for to in [
        "beta = { path = \"../gamma\", version = \"1.1.0\" }",
        "delta = { path = \"../beta\", version = \"1.1.0\" }",
    ] {
        let repo = Repo::new("vo-dep");
        repo.edit(
            "crates/alpha/Cargo.toml",
            "beta = { path = \"../beta\", version = \"1.0.0\" }",
            to,
        );
        assert!(!repo.is_version_only(), "{to}");
    }
}

#[test]
fn a_cargo_lock_change_other_than_a_workspace_version_is_not_version_only() {
    for (from, to) in [
        ("checksum = \"abc\"", "checksum = \"def\""),
        ("\"beta\",", "\"gamma\","),
        (
            "name = \"serde\"\nversion = \"1.0.1\"",
            "name = \"serde\"\nversion = \"1.0.2\"",
        ),
    ] {
        let repo = Repo::new("vo-lock");
        repo.edit("Cargo.lock", from, to);
        assert!(!repo.is_version_only(), "{from} -> {to}");
    }
}

#[test]
fn a_package_json_change_other_than_the_version_is_not_version_only() {
    let repo = Repo::new("vo-json");
    repo.edit("clients/vscode/package.json", "a.js", "b.js");
    assert!(!repo.is_version_only());
}

#[test]
fn a_schema_address_that_changes_more_than_its_version_is_not_version_only() {
    for (from, to) in [
        ("oxabl-v1.0.0/oxabl.schema.json", "oxabl-v1.1.0/other.json"),
        ("github.com/oxabl-project", "example.com/oxabl-project"),
        ("oxabl-v1.0.0", "oxabl-v1.1.0/../x"),
        ("oxabl-v1.0.0", "main"),
    ] {
        let repo = Repo::new("vo-schema-url");
        repo.edit("clients/vscode/package.json", from, to);
        assert!(!repo.is_version_only(), "{from} -> {to}");
    }
}

#[test]
fn a_deleted_or_renamed_changelog_is_not_version_only() {
    let repo = Repo::new("vo-deleted");
    repo.bump();
    std::fs::remove_file(repo.0.join("crates/alpha/CHANGELOG.md")).expect("remove");
    assert!(!repo.is_version_only());

    let repo = Repo::new("vo-renamed");
    repo.bump();
    repo.git(&["mv", "crates/alpha/CHANGELOG.md", "crates/alpha/HISTORY.md"]);
    assert!(!repo.is_version_only());
}
