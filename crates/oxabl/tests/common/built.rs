//! A workspace whose worker is the fake AVM and whose build output lands in
//! `build/r`: `oxabl build` run over it.

#![allow(dead_code)]

use std::cell::RefCell;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};

use serde_json::Value;
use tempfile::TempDir;

use super::{fake_avm, run, stderr, stdout};

/// One workspace: sources under `src/`, the fake worker and an environment
/// file the tests edit.
pub struct Built {
    dir: TempDir,
    sources: RefCell<String>,
    build_keys: RefCell<String>,
    output: RefCell<String>,
    /// `[build].rcode`, unset when `None`.
    rcode: RefCell<Option<String>>,
    extra: RefCell<String>,
    workers: RefCell<String>,
    /// Environment changes for every `oxabl build` run: `None` removes.
    envs: RefCell<Vec<(String, Option<String>)>>,
    /// Each worker reads `env-<worker>.json` instead of `env.json`.
    per_worker: std::cell::Cell<bool>,
    /// Further lines of `[workspace.preprocessor]`.
    preprocessor: RefCell<String>,
    /// Further entries of `[build.workers].env`.
    worker_envs: RefCell<Vec<(String, String)>>,
    /// Where the fake's log, state and environment files are, when not in
    /// the root: a workspace whose key reads every file below its root must
    /// not see them change.
    aside: RefCell<Option<TempDir>>,
}

/// The answer of one `oxabl build` run.
pub struct Run {
    pub code: i32,
    pub stdout: String,
    pub stderr: String,
}

impl Run {
    pub fn of(output: Output) -> Run {
        Run {
            code: output.status.code().unwrap_or(-1),
            stdout: stdout(&output),
            stderr: stderr(&output),
        }
    }

    pub fn succeeded(&self) -> &Self {
        assert_eq!(
            self.code, 0,
            "stdout:\n{}\nstderr:\n{}",
            self.stdout, self.stderr
        );
        self
    }

    /// The JSON events of `--events`, in order.
    pub fn events(&self) -> Vec<Value> {
        self.stdout
            .lines()
            .map(|line| serde_json::from_str(line).unwrap_or_else(|e| panic!("{line}: {e}")))
            .collect()
    }
}

/// The events of `kind`.
pub fn of_kind<'a>(events: &'a [Value], kind: &str) -> Vec<&'a Value> {
    events
        .iter()
        .filter(|event| event["event"] == kind)
        .collect()
}

impl Built {
    /// Procedures and classes under `src/`, found through
    /// `include_paths = ["src"]`, one worker.
    pub fn new() -> Built {
        Built::with("include_paths = [\"src\"]", "")
    }

    /// `sources` are `[workspace.sources]` keys, `extra` further tables.
    pub fn with(sources: &str, extra: &str) -> Built {
        Built::with_dir(
            TempDir::new().expect("a temporary directory"),
            sources,
            extra,
        )
    }

    /// Like [`Built::new`], in a new directory below `parent`.
    pub fn new_in(parent: &Path) -> Built {
        Built::with_dir(
            TempDir::new_in(parent).expect("a temporary directory"),
            "include_paths = [\"src\"]",
            "",
        )
    }

    fn with_dir(dir: TempDir, sources: &str, extra: &str) -> Built {
        let workspace = Built {
            dir,
            sources: RefCell::new(sources.to_string()),
            build_keys: RefCell::new(String::new()),
            output: RefCell::new("build/r".to_string()),
            rcode: RefCell::new(None),
            extra: RefCell::new(extra.to_string()),
            workers: RefCell::new("count = 1".to_string()),
            per_worker: std::cell::Cell::new(false),
            preprocessor: RefCell::new(String::new()),
            worker_envs: RefCell::new(Vec::new()),
            envs: RefCell::new(vec![
                ("OXABL_CACHE_MODE".to_string(), Some("ci".to_string())),
                ("OXABL_BUILD_CACHE_DIR".to_string(), None),
                ("CI".to_string(), None),
            ]),
            aside: RefCell::new(None),
        };
        workspace.write_config();
        workspace.write("env.json", "{}");
        fs::create_dir_all(workspace.path("fake-state")).unwrap();
        workspace
    }

    /// Where the fake keeps its files: the root, or the directory of
    /// [`Built::aside`].
    fn fake_path(&self, name: &str) -> PathBuf {
        match self.aside.borrow().as_ref() {
            Some(aside) => aside.path().join(name),
            None => self.path(name),
        }
    }

    /// Moves the fake's log, state and environment files out of the root,
    /// so that no file below the root changes while a build runs.
    pub fn aside(&self) {
        let environment = self.read("env.json");
        fs::remove_file(self.path("env.json")).unwrap();
        fs::remove_dir_all(self.path("fake-state")).unwrap();
        *self.aside.borrow_mut() = Some(TempDir::new().expect("a temporary directory"));
        fs::write(self.fake_path("env.json"), environment).unwrap();
        fs::create_dir_all(self.fake_path("fake-state")).unwrap();
        self.write_config();
    }

    fn write_config(&self) {
        let command = [
            fake_avm().to_string_lossy().into_owned(),
            "{program}".to_string(),
            "--env".to_string(),
            match (self.per_worker.get(), self.aside.borrow().as_ref()) {
                (true, None) => "{root}/env-{worker}.json".to_string(),
                (false, None) => "{root}/env.json".to_string(),
                (true, Some(aside)) => format!("{}/env-{{worker}}.json", aside.path().display()),
                (false, Some(aside)) => format!("{}/env.json", aside.path().display()),
            },
        ];
        let quoted: Vec<String> = command.iter().map(|arg| format!("{arg:?}")).collect();
        let sources = self.sources.borrow();
        let directories = match sources.contains("directories") {
            true => "",
            false => "directories = [\"src\"]",
        };
        let mut place = String::new();
        if !self.output.borrow().is_empty() {
            place.push_str(&format!("output = {:?}\n", self.output.borrow()));
        }
        if let Some(rcode) = self.rcode.borrow().as_deref() {
            place.push_str(&format!("rcode = {rcode:?}\n"));
        }
        self.write(
            "oxabl.toml",
            &format!(
                "[workspace]\nname = \"built\"\n\n[workspace.preprocessor]\nproversion = \"12.8\"\n{}\n\n[workspace.sources]\n{directories}\n{sources}\n\n[build]\n{place}{}\n\n{}\n\n[build.workers]\ncommand = [{}]\n{}\nenv = {{ FAKE_AVM_LOG = {:?}, FAKE_AVM_STATE = {:?}{} }}\n",
                self.preprocessor.borrow(),
                self.build_keys.borrow(),
                self.extra.borrow(),
                quoted.join(", "),
                self.workers.borrow(),
                self.log().to_string_lossy(),
                self.fake_path("fake-state").to_string_lossy(),
                self.worker_envs
                    .borrow()
                    .iter()
                    .map(|(name, value)| format!(", {name} = {value:?}"))
                    .collect::<String>()
            ),
        );
    }

    /// Replaces the `[workspace.sources]` keys and the further tables.
    pub fn reconfigure(&self, sources: &str, extra: &str) {
        *self.sources.borrow_mut() = sources.to_string();
        *self.extra.borrow_mut() = extra.to_string();
        self.write_config();
    }

    /// Replaces the lines of `[build.workers]` after `command`.
    pub fn workers(&self, lines: &str) {
        *self.workers.borrow_mut() = lines.to_string();
        self.write_config();
    }

    /// Replaces the output directory `[build].output`, `build/r` at first;
    /// empty leaves the key out.
    pub fn output(&self, directory: &str) {
        *self.output.borrow_mut() = directory.to_string();
        self.write_config();
    }

    /// Sets `[build].rcode`, unset at first.
    pub fn rcode(&self, place: &str) {
        *self.rcode.borrow_mut() = Some(place.to_string());
        self.write_config();
    }

    /// The r-code beside the source: `[build].rcode = "beside-source"` and no
    /// `[build].output`.
    pub fn beside_source(&self) {
        *self.output.borrow_mut() = String::new();
        self.rcode("beside-source");
    }

    /// Replaces the keys of `[build]` after `output`.
    pub fn build_keys(&self, lines: &str) {
        *self.build_keys.borrow_mut() = lines.to_string();
        self.write_config();
    }

    /// Sets `[build.workers].env`'s `name`, which the worker sees.
    pub fn worker_env(&self, name: &str, value: &str) {
        self.worker_envs
            .borrow_mut()
            .push((name.to_string(), value.to_string()));
        self.write_config();
    }

    /// The databases the worker connects: `[workspace.preprocessor] databases`.
    pub fn databases(&self, names: &[&str]) {
        let quoted: Vec<String> = names.iter().map(|name| format!("{name:?}")).collect();
        *self.preprocessor.borrow_mut() = format!("databases = [{}]", quoted.join(", "));
        self.write_config();
    }

    /// Replaces the further lines of `[workspace.preprocessor]`.
    pub fn preprocessor(&self, lines: &str) {
        *self.preprocessor.borrow_mut() = lines.to_string();
        self.write_config();
    }

    /// Gives each worker an environment file of its own, `env-<n>.json`.
    pub fn per_worker_environments(&self, environments: &[Value]) {
        self.per_worker.set(true);
        for (at, environment) in environments.iter().enumerate() {
            let file = self.fake_path(&format!("env-{}.json", at + 1));
            fs::write(file, environment.to_string()).unwrap();
        }
        self.write_config();
    }

    /// Sets (`Some`) or removes (`None`) an environment variable of every
    /// later run.
    pub fn env(&self, name: &str, value: Option<&str>) {
        let mut envs = self.envs.borrow_mut();
        envs.retain(|(known, _)| known != name);
        envs.push((name.to_string(), value.map(str::to_string)));
    }

    /// Turns the local cache on in `directory`, in developer mode.
    pub fn cache_in(&self, directory: &Path) {
        self.env("OXABL_CACHE_MODE", Some("developer"));
        self.env("OXABL_BUILD_CACHE_DIR", Some(&directory.to_string_lossy()));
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

    pub fn read(&self, relative: &str) -> String {
        fs::read_to_string(self.path(relative))
            .unwrap_or_else(|e| panic!("cannot read {relative}: {e}"))
    }

    pub fn exists(&self, relative: &str) -> bool {
        self.path(relative).exists()
    }

    /// Replaces the fake AVM's environment file.
    pub fn set_environment(&self, environment: &Value) {
        fs::write(self.fake_path("env.json"), environment.to_string()).unwrap();
    }

    pub fn log(&self) -> PathBuf {
        self.fake_path("fake.log")
    }

    /// `oxabl build` with `args`, the fake AVM logging to `fake.log`.
    pub fn command(&self, args: &[&str]) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
        command
            .current_dir(self.root())
            .env_remove("OXABL_DLC_SOURCES")
            .env_remove("OXABL_BUILD_OVERLAY")
            .env("FAKE_AVM_LOG", self.log())
            .env("FAKE_AVM_STATE", self.fake_path("fake-state"))
            .arg("build")
            .args(args);
        for (name, value) in self.envs.borrow().iter() {
            match value {
                Some(value) => command.env(name, value),
                None => command.env_remove(name),
            };
        }
        command
    }

    pub fn build_with(&self, args: &[&str]) -> Run {
        Run::of(run(self.command(args)))
    }

    pub fn build(&self) -> Run {
        self.build_with(&[])
    }

    /// Starts `oxabl build` without waiting.
    pub fn spawn(&self, args: &[&str]) -> Child {
        self.command(args)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("oxabl starts")
    }

    /// `oxabl build --plan --probe --json --all` with `extra` arguments.
    pub fn plan(&self) -> Value {
        let output = run(self.command(&["--plan", "--probe", "--json", "--all"]));
        assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
        serde_json::from_str(&stdout(&output)).expect("one JSON document")
    }

    /// `oxabl build --plan --json --all`, with no probe.
    pub fn plan_unkeyed(&self) -> Value {
        let output = run(self.command(&["--plan", "--json", "--all"]));
        assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
        serde_json::from_str(&stdout(&output)).expect("one JSON document")
    }

    /// Every line of the fake log: the worker process and what it logged.
    pub fn log_lines(&self) -> Vec<(u32, String)> {
        fs::read_to_string(self.log())
            .unwrap_or_default()
            .lines()
            .filter_map(|line| {
                let (pid, what) = line.split_once(' ')?;
                Some((pid.parse().ok()?, what.to_string()))
            })
            .collect()
    }

    /// The compile names the fake compiled, in log order.
    pub fn compiled(&self) -> Vec<String> {
        self.log_lines()
            .into_iter()
            .map(|(_, what)| what)
            .filter(|what| {
                what != "start"
                    && what != "exit"
                    && !what.starts_with("startup ")
                    && !what.starts_with("schema ")
                    && !what.starts_with("raw ")
            })
            .collect()
    }

    pub fn clear_log(&self) {
        let _ = fs::remove_file(self.log());
    }

    /// The `read <path> <sha256>` lines of an r-code file of the fake.
    pub fn reads(&self, relative: &str) -> Vec<(String, String)> {
        self.read(relative)
            .lines()
            .filter_map(|line| {
                let mut parts = line.strip_prefix("read ")?.split(' ');
                Some((parts.next()?.to_string(), parts.next()?.to_string()))
            })
            .collect()
    }

    /// The SHA-256 the fake records for the file at `relative`.
    pub fn sha256(&self, relative: &str) -> String {
        use sha2::{Digest, Sha256};
        Sha256::digest(fs::read(self.path(relative)).unwrap())
            .iter()
            .map(|byte| format!("{byte:02x}"))
            .collect()
    }

    /// The reasons of a unit in a plan, by kind.
    pub fn reasons(plan: &Value, path: &str) -> Vec<String> {
        plan["units"]
            .as_array()
            .unwrap()
            .iter()
            .find(|unit| unit["path"] == path)
            .unwrap_or_else(|| panic!("no unit {path} in {plan}"))["reasons"]
            .as_array()
            .unwrap()
            .iter()
            .map(|reason| reason["kind"].as_str().unwrap().to_string())
            .collect()
    }
}

/// The unit of a plan or a report at `path`.
pub fn unit<'a>(document: &'a Value, path: &str) -> &'a Value {
    document["units"]
        .as_array()
        .unwrap()
        .iter()
        .find(|unit| unit["path"] == path)
        .unwrap_or_else(|| panic!("no unit {path} in {document}"))
}
