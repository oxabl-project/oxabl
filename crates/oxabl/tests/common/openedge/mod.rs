//! Probing and compiling on a real AVM from the opt-in OpenEdge tests.

pub mod compile;
pub mod oracle;
pub mod worker;

use std::fs;
use std::path::PathBuf;
use std::process::Command;

use serde_json::Value;

use super::path_text::PathRule;

/// A worker command and the workspace it runs in.
#[derive(Clone)]
pub struct Target {
    /// The worker command, with the placeholders `{program}` and `{root}`.
    pub command: Vec<String>,
    /// A host directory that the worker sees; each probe makes a directory in it.
    pub workspace: PathBuf,
    /// Where the worker sees `workspace`.
    pub worker_root: String,
    pub proversion: String,
    /// The logical names the command connects, in connection order.
    pub databases: Vec<String>,
}

impl Target {
    /// How the AVM names its files: a worker root with a drive letter is a Windows AVM.
    pub fn rule(&self) -> PathRule {
        PathRule::of(&self.worker_root)
    }

    /// The lines of `[workspace.preprocessor]` that follow from the system of the AVM. oxabl
    /// takes `opsys = "UNIX"` when the key is not set, and a build stops when the worker says
    /// otherwise, so a Windows AVM needs `opsys = "WIN32"`.
    pub fn system_lines(&self) -> &'static str {
        match self.rule().is_windows() {
            true => "opsys = \"WIN32\"\n",
            false => "",
        }
    }
}

/// The index of the AVM executable (`_progres`, `pro`, `mpro` or `bpro`, with `.exe` on
/// Windows) in a command line.
pub fn avm_position(argv: &[String]) -> Option<usize> {
    argv.iter().position(|arg| {
        let name = arg.rsplit(['/', '\\']).next().unwrap_or(arg);
        // Compared as bytes: the last 4 bytes of a name with a non-ASCII end can start inside a
        // character. A match is four ASCII bytes, so the cut is at a character start.
        let bytes = name.as_bytes();
        let name = match bytes.len() > 4 && bytes[bytes.len() - 4..].eq_ignore_ascii_case(b".exe") {
            true => &name[..name.len() - 4],
            false => name,
        };
        matches!(name, "_progres" | "pro" | "mpro" | "bpro")
    })
}

/// The text of an ini file that gives a Windows AVM `entries` as its PROPATH, as `oxabl run`
/// writes it. `_progres.exe` ignores the `PROPATH` variable and reads the file with `-basekey INI
/// -ininame <file>`; the batch client reads `[WinChar Startup]`.
pub fn propath_ini(entries: &[String]) -> String {
    let propath = entries.join(",");
    format!("[Startup]\r\nPROPATH={propath}\r\n[WinChar Startup]\r\nPROPATH={propath}\r\n")
}

/// The files below `root` that a `FileID` log of `LOG-MANAGER` names as opened, as keys of
/// `rule` relative to `root`.
pub fn opened_below(log: &str, root: &str, rule: PathRule) -> Opened {
    let names = log
        .lines()
        .filter_map(|line| line.split_once("FILEID").map(|(_, rest)| rest.trim()))
        .filter_map(|rest| rest.strip_prefix("Open "))
        .filter_map(|rest| rest.rsplit_once(" ID=").map(|(path, _)| path))
        .filter_map(|path| rule.below(path, root))
        .collect();
    Opened { names, rule }
}

/// The files that a compile opened, as names relative to the workspace.
pub struct Opened {
    names: Vec<String>,
    rule: PathRule,
}

impl Opened {
    /// Whether the compile opened the file `name` (relative, with `/`).
    pub fn contains(&self, name: &str) -> bool {
        self.names.contains(&self.rule.key(name))
    }

    pub fn iter(&self) -> impl Iterator<Item = &String> {
        self.names.iter()
    }
}

impl std::fmt::Debug for Opened {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.names.fmt(formatter)
    }
}

/// A directory name that no other test run uses.
pub fn unique_name(prefix: &str) -> String {
    format!(
        "{prefix}-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    )
}

/// A probe workspace that the worker sees, removed on drop.
pub struct Probe {
    root: PathBuf,
}

impl Drop for Probe {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.root);
    }
}

/// Runs `oxabl build --probe --json` with `workers` workers and prints the report.
pub fn probe(target: &Target, workers: usize) -> (Value, Probe) {
    let name = unique_name("oxabl-probe");
    let root = target.workspace.join(&name);
    fs::create_dir_all(&root).unwrap();
    let guard = Probe { root: root.clone() };
    let command: Vec<String> = target
        .command
        .iter()
        .map(|arg| format!("{arg:?}"))
        .collect();
    let databases: Vec<String> = target
        .databases
        .iter()
        .map(|name| format!("{name:?}"))
        .collect();
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"openedge\"\n\n[workspace.preprocessor]\nproversion = {:?}\ndatabases = [{}]\n{}\n[build.workers]\ncommand = [{}]\nroot = {:?}\ncount = {workers}\nstart_timeout = \"10m\"\nunit_timeout = \"30m\"\n",
            target.proversion,
            databases.join(", "),
            target.system_lines(),
            command.join(", "),
            format!("{}/{name}", target.worker_root.trim_end_matches('/')),
        ),
    )
    .unwrap();
    let started = std::time::Instant::now();
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(&root)
        .args(["build", "--probe", "--json"])
        .output()
        .expect("oxabl runs");
    assert_eq!(
        output.status.code(),
        Some(0),
        "probe failed:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let report: Value = serde_json::from_slice(&output.stdout).expect("one JSON document");
    eprintln!("probe took {:.1}s", started.elapsed().as_secs_f64());
    eprintln!("{}", serde_json::to_string_pretty(&report).unwrap());
    (report, guard)
}

pub fn is_hex64(value: &Value) -> bool {
    value
        .as_str()
        .is_some_and(|text| text.len() == 64 && text.bytes().all(|b| b.is_ascii_hexdigit()))
}
