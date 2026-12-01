//! A workspace on disk and `oxabl build --plan` run over it.

#![allow(dead_code)]

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use tempfile::TempDir;

#[path = "../common/fake_binary.rs"]
mod fake_binary;

pub struct Workspace {
    dir: TempDir,
    /// The files of the fake AVM, outside the root so that no file of the
    /// workspace changes while a build runs.
    fake: std::cell::OnceCell<TempDir>,
}

/// The answer of one `oxabl build` run.
pub struct Run {
    pub code: i32,
    pub stdout: String,
    pub stderr: String,
}

impl Run {
    /// The lines that name a unit to rebuild, with runs of spaces made one.
    pub fn rebuild(&self) -> Vec<String> {
        self.lines_starting("rebuild")
    }

    /// The lines that start with `word`, with runs of spaces made one.
    pub fn lines_starting(&self, word: &str) -> Vec<String> {
        self.stdout
            .lines()
            .map(|line| line.split_whitespace().collect::<Vec<_>>().join(" "))
            .filter(|line| line.starts_with(word))
            .collect()
    }

    /// The last line: the counts and the store generation.
    pub fn summary(&self) -> &str {
        self.stdout.lines().last().unwrap_or_default()
    }

    /// The generation the summary line names.
    pub fn generation(&self) -> u64 {
        let tail = self
            .summary()
            .split("store generation ")
            .nth(1)
            .unwrap_or_else(|| panic!("no generation in {:?}", self.summary()));
        tail.split(|c: char| !c.is_ascii_digit())
            .next()
            .unwrap()
            .parse()
            .unwrap()
    }

    /// The `--json` document of a run that succeeded.
    pub fn json(&self) -> serde_json::Value {
        self.succeeded();
        serde_json::from_str(&self.stdout).unwrap_or_else(|e| panic!("{e}: {}", self.stdout))
    }

    /// The reasons that a `--json` plan gives for `unit`; none when the
    /// unit is not in its list.
    pub fn reasons(&self, unit: &str) -> Vec<serde_json::Value> {
        let doc = self.json();
        let row = doc["units"]
            .as_array()
            .unwrap()
            .iter()
            .find(|row| row["path"] == unit);
        row.map_or_else(Vec::new, |row| row["reasons"].as_array().unwrap().clone())
    }

    pub fn succeeded(&self) -> &Self {
        assert_eq!(
            self.code, 0,
            "stdout:\n{}\nstderr:\n{}",
            self.stdout, self.stderr
        );
        self
    }
}

impl Workspace {
    /// A workspace whose `oxabl.toml` names `src` as the unit directory and has
    /// `sources` as further `[workspace.sources]` keys.
    pub fn with_sources(sources: &str) -> Self {
        Self::with_config(&format!(
            "[workspace]\nname = \"t\"\n\n[workspace.sources]\ndirectories = [\"src\"]\n{sources}\n"
        ))
    }

    /// A workspace with `config` as its whole `oxabl.toml`.
    pub fn with_config(config: &str) -> Self {
        let workspace = Workspace {
            dir: TempDir::new().unwrap(),
            fake: std::cell::OnceCell::new(),
        };
        workspace.write("oxabl.toml", config);
        workspace
    }

    pub fn root(&self) -> &Path {
        self.dir.path()
    }

    pub fn path(&self, relative: &str) -> PathBuf {
        self.root().join(relative)
    }

    pub fn write(&self, relative: &str, text: &str) {
        let path = self.path(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    pub fn remove(&self, relative: &str) {
        fs::remove_file(self.path(relative)).unwrap();
    }

    pub fn state_dir(&self) -> PathBuf {
        self.path(".oxabl/build")
    }

    pub fn command(&self, arguments: &[&str]) -> Command {
        self.command_of(Path::new(env!("CARGO_BIN_EXE_oxabl")), arguments)
    }

    /// `arguments` for `oxabl build`, run by the executable at `program`.
    pub fn command_of(&self, program: &Path, arguments: &[&str]) -> Command {
        let mut command = Command::new(program);
        command
            .arg("build")
            .arg("--root")
            .arg(self.root())
            .args(arguments)
            .current_dir(self.root())
            .env_remove("OXABL_DLC_SOURCES");
        // The overlay stays on every later run: its `proversion` is a source
        // setting, and a run without it would analyse every file again.
        if let Some(overlay) = self.overlay() {
            command.arg("--config-overlay").arg(overlay);
        }
        command
    }

    pub fn run(&self, arguments: &[&str]) -> Run {
        run_of(self.command(arguments).output().unwrap())
    }

    /// `oxabl build --plan`.
    pub fn plan(&self) -> Run {
        self.run(&["--plan"])
    }

    /// [`Workspace::baseline_build_any`] that must succeed.
    pub fn baseline_build(&self) {
        self.baseline_build_any().succeeded();
    }

    fn overlay(&self) -> Option<PathBuf> {
        let overlay = self.fake.get()?.path().join("overlay.toml");
        overlay.exists().then_some(overlay)
    }

    /// Run `oxabl build` over the units with the fake AVM as the worker, so
    /// that the store holds a result for each unit: a plan then lists what
    /// changed since. The exit code is the caller's to check. The worker
    /// comes from an overlay file outside the root, so `oxabl.toml` and the
    /// root stay as the test wrote them.
    pub fn baseline_build_any(&self) -> Run {
        self.baseline_build_with(&[], None)
    }

    /// Write the overlay file that names the fake AVM as the worker, and
    /// give its path. `dlc` is the `$DLC` of the fake worker.
    pub fn fake_overlay(&self, dlc: Option<&Path>) -> PathBuf {
        let aside = self
            .fake
            .get_or_init(|| TempDir::new().expect("a temporary directory"));
        fs::write(aside.path().join("env.json"), "{}").unwrap();
        fs::create_dir_all(aside.path().join("state")).unwrap();
        let command = [
            fake_binary::fake_avm().to_string_lossy().into_owned(),
            "{program}".to_string(),
            "--env".to_string(),
            aside.path().join("env.json").to_string_lossy().into_owned(),
        ];
        let quoted: Vec<String> = command.iter().map(|arg| format!("{arg:?}")).collect();
        let dlc = dlc
            .map(|dlc| format!(", FAKE_AVM_DLC = {:?}", dlc.to_string_lossy()))
            .unwrap_or_default();
        fs::write(
            aside.path().join("overlay.toml"),
            format!(
                "[workspace.preprocessor]\nproversion = \"12.8\"\n\n[build]\noutput = \"build/r\"\n\n[build.workers]\ncommand = [{}]\ncount = 1\nenv = {{ FAKE_AVM_LOG = {:?}, FAKE_AVM_STATE = {:?}{dlc} }}\n",
                quoted.join(", "),
                aside.path().join("log").to_string_lossy(),
                aside.path().join("state").to_string_lossy(),
            ),
        )
        .unwrap();
        aside.path().join("overlay.toml")
    }

    /// [`Workspace::baseline_build_any`] with environment variables for
    /// `oxabl`, and `dlc` as the `$DLC` of the fake worker.
    pub fn baseline_build_with(&self, environment: &[(&str, &Path)], dlc: Option<&Path>) -> Run {
        self.fake_overlay(dlc);
        let mut command = self.command(&[]);
        command
            .env("OXABL_CACHE_MODE", "ci")
            .env_remove("OXABL_BUILD_CACHE_DIR")
            .env_remove("CI")
            .envs(environment.iter().copied());
        run_of(command.output().unwrap())
    }
}

pub fn run_of(output: Output) -> Run {
    Run {
        code: output.status.code().unwrap_or(-1),
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

impl Workspace {
    /// Run `git` in the workspace with a fixed identity and no global config.
    pub fn git(&self, arguments: &[&str]) {
        let output = Command::new("git")
            .args(["-c", "user.name=t", "-c", "user.email=t@example.com"])
            .args([
                "-c",
                "commit.gpgsign=false",
                "-c",
                "init.defaultBranch=main",
            ])
            .args(arguments)
            .current_dir(self.root())
            .env("GIT_CONFIG_GLOBAL", "/dev/null")
            .env("GIT_CONFIG_SYSTEM", "/dev/null")
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "git {arguments:?}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    /// Make the workspace a git repository with everything committed.
    pub fn commit_all(&self, message: &str) {
        if !self.path(".git").exists() {
            self.git(&["init", "--quiet"]);
        }
        self.write(".gitignore", ".oxabl/\n");
        self.git(&["add", "-A"]);
        self.git(&["commit", "--quiet", "-m", message]);
    }
}
