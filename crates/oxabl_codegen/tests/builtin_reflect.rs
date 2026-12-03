//! `oxabl-codegen builtin-reflect`, through the binary, with a fake installation that each test
//! writes into its own directory: a `prolib` that prints the file it is given and a batch client
//! that copies a dump and records what it got. No OpenEdge is needed. The real installation is
//! the opt-in test of the real-AVM suite.
#![cfg(unix)]

use serde_json::Value;
use std::fs;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};
use std::process::Command;

const BIN: &str = env!("CARGO_BIN_EXE_oxabl-codegen");

/// The libraries that the command expects, as it lists them: one with the package separator of
/// Windows and a leading blank, to show that the listing is read as `prolib` prints it.
const LIBRARIES: [(&str, &str); 8] = [
    (
        "OpenEdge.BusinessLogic.pl",
        "OpenEdge/BusinessLogic/Entity.r\n",
    ),
    (
        "OpenEdge.Core.pl",
        "OpenEdge/Core/String.r\nCcs/Common/Application.r\n",
    ),
    ("OpenEdge.ServerAdmin.pl", "OpenEdge/ServerAdmin/Admin.r\n"),
    ("ablunit.pl", "  OpenEdge\\ABLUnit\\Runner\\Test.r\n"),
    ("dataadmin.pl", "Progress/DataAdmin/Table.r\n"),
    (
        "messaging/OpenEdge.Messaging.pl",
        "OpenEdge/Messaging/Client.r\n",
    ),
    ("netlib/OpenEdge.Net.pl", "OpenEdge/Net/HTTP/HttpClient.r\n"),
    (
        "rules/OpenEdge.BusinessRules.pl",
        "OpenEdge/BusinessRules/Rule.r\n",
    ),
];

fn manifest(path: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join(path)
}

fn fixture_dump() -> String {
    let path = manifest("tests/fixtures/reflect/types.dump");
    fs::read_to_string(&path).unwrap_or_else(|e| panic!("reading {}: {e}", path.display()))
}

/// What the fake batch client does.
enum Client {
    /// Copy this dump to the file that `OXABL_REFLECT_OUT` names, and exit 0.
    Dump(String),
    /// Write no dump and exit with this code.
    Exit(i32),
    /// Write no dump and exit 0.
    NoDump,
}

struct Fake {
    dlc: PathBuf,
    /// `TMPDIR` of a local run.
    tmp: PathBuf,
    /// The scratch directory of a run through a prefix.
    scratch: PathBuf,
    /// What the batch client records.
    record: PathBuf,
    dir: PathBuf,
}

fn script(path: &Path, text: &str) {
    fs::write(path, text).expect("write the script");
    fs::set_permissions(path, fs::Permissions::from_mode(0o755)).expect("make it executable");
}

impl Fake {
    fn new(test: &str, client: &Client) -> Fake {
        let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
            .join("builtin_reflect")
            .join(test);
        if dir.exists() {
            fs::remove_dir_all(&dir).expect("clean the test directory");
        }
        let fake = Fake {
            dlc: dir.join("dlc"),
            tmp: dir.join("tmp"),
            scratch: dir.join("scratch"),
            record: dir.join("record"),
            dir,
        };
        for path in [
            &fake.tmp,
            &fake.scratch,
            &fake.record,
            &fake.dlc.join("bin"),
        ] {
            fs::create_dir_all(path).expect("make a directory");
        }
        for (library, units) in LIBRARIES {
            fake.library(library, units);
        }
        // A library of other r-code is no class library.
        fake.library("vendor.pl", "Vendor/Thing.r\n");
        fake.write_prolib();
        fake.write_client(client);
        fake
    }

    fn library(&self, name: &str, units: &str) {
        let path = self.dlc.join("tty").join(name);
        fs::create_dir_all(path.parent().expect("a parent")).expect("make the directory");
        fs::write(path, units).expect("write the library");
    }

    fn remove_library(&self, name: &str) {
        fs::remove_file(self.dlc.join("tty").join(name)).expect("remove the library");
    }

    fn write_prolib(&self) {
        script(
            &self.dlc.join("bin/prolib"),
            "#!/bin/sh\n\
             [ \"$2\" = -list ] || exit 3\n\
             [ -n \"$PROMSGS\" ] || exit 4\n\
             case \"$1\" in *broken.pl) echo 'cannot read the library' >&2; exit 2;; esac\n\
             cat \"$1\"\n",
        );
    }

    fn write_client(&self, client: &Client) {
        let record = self.record.display();
        let action = match client {
            Client::Dump(dump) => {
                let source = self.dir.join("dump.source");
                fs::write(&source, dump).expect("write the dump source");
                format!("cp '{}' \"$OXABL_REFLECT_OUT\"\nexit 0\n", source.display())
            }
            Client::Exit(code) => format!("exit {code}\n"),
            Client::NoDump => "exit 0\n".to_string(),
        };
        script(
            &self.dlc.join("bin/_progres"),
            &format!(
                "#!/bin/sh\n\
                 [ \"$1\" = -b ] && [ \"$2\" = -p ] || exit 3\n\
                 cp \"$3\" '{record}/program' || exit 4\n\
                 printf '%s' \"$PROPATH\" > '{record}/propath'\n\
                 cp \"$OXABL_REFLECT_LIST\" '{record}/list' || exit 5\n\
                 pwd > '{record}/cwd'\n\
                 echo 'the client ran' >&2\n\
                 {action}"
            ),
        );
    }

    /// The command with the environment of a local run (`DLC`).
    fn local(&self, args: &[&str]) -> Command {
        let mut command = self.command(args);
        command.env("DLC", &self.dlc).env("TMPDIR", &self.tmp);
        command
    }

    /// The command with the environment of a run through a prefix.
    fn remote(&self, prefix: &str, args: &[&str]) -> Command {
        let mut command = self.command(args);
        command
            .env("OXABL_OPENEDGE_EXEC", prefix)
            .env("OXABL_OPENEDGE_DLC", &self.dlc)
            .env("OXABL_OPENEDGE_SCRATCH", &self.scratch);
        command
    }

    fn command(&self, args: &[&str]) -> Command {
        let mut command = Command::new(BIN);
        command
            .arg("builtin-reflect")
            .args(args)
            // A relative `--dump` or `--out` must land in the test directory.
            .current_dir(&self.dir)
            .env_remove("DLC")
            .env_remove("OXABL_OPENEDGE_EXEC")
            .env_remove("OXABL_OPENEDGE_DLC")
            .env_remove("OXABL_OPENEDGE_SCRATCH");
        command
    }

    fn recorded(&self, name: &str) -> String {
        let path = self.record.join(name);
        fs::read_to_string(&path).unwrap_or_else(|e| panic!("reading {}: {e}", path.display()))
    }

    /// No work directory is left in either place a run can make one.
    fn assert_no_work_directory(&self) {
        for place in [&self.tmp, &self.scratch] {
            let left: Vec<_> = fs::read_dir(place)
                .expect("read the directory")
                .map(|e| e.expect("an entry").path())
                .collect();
            assert!(left.is_empty(), "left in {}: {left:?}", place.display());
        }
    }
}

struct Run {
    code: Option<i32>,
    stderr: String,
}

fn run(mut command: Command) -> Run {
    let output = command.output().expect("run oxabl-codegen");
    Run {
        code: output.status.code(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

impl Run {
    fn assert_failed(&self, fragment: &str) {
        assert_eq!(self.code, Some(1), "exit code; stderr: {}", self.stderr);
        assert!(
            self.stderr.contains("builtin-reflect: "),
            "no `builtin-reflect: ` in: {}",
            self.stderr
        );
        assert!(
            self.stderr.contains(fragment),
            "no `{fragment}` in: {}",
            self.stderr
        );
    }

    fn assert_ok(&self) {
        assert_eq!(self.code, Some(0), "exit code; stderr: {}", self.stderr);
    }
}

/// The names of the crawl, as the command sends them to the program.
fn crawl_names() -> Vec<String> {
    let text = fs::read_to_string(manifest("../../resources/progress_builtin_classes.json"))
        .expect("read the crawl");
    let value: Value = serde_json::from_str(&text).expect("the crawl is JSON");
    value["types"]
        .as_object()
        .expect("types is an object")
        .keys()
        .cloned()
        .collect()
}

/// The catalog that the importer writes for `dump`, the reference for the catalog of a run.
fn imported(fake: &Fake, dump: &str) -> String {
    let dump_path = fake.dir.join("reference.dump");
    let out = fake.dir.join("reference.json");
    fs::write(&dump_path, dump).expect("write the dump");
    let result = Command::new(BIN)
        .arg("builtin-catalog")
        .arg(&dump_path)
        .arg("--out")
        .arg(&out)
        .output()
        .expect("run the importer");
    assert!(result.status.success(), "the importer failed");
    fs::read_to_string(out).expect("read the reference catalog")
}

/// What a good run does, in either mode: the catalog is the importer's, the dump is kept as the
/// program wrote it, the client got the program, the names and the PROPATH, and nothing stays.
fn assert_good_run(fake: &Fake, dump: &str, out: &Path, kept: &Path) {
    assert_eq!(
        fs::read_to_string(out).expect("the run wrote no catalog"),
        imported(fake, dump),
        "the catalog differs from the importer's"
    );
    assert_eq!(fs::read_to_string(kept).expect("no kept dump"), dump);
    assert_eq!(
        fake.recorded("program"),
        fs::read_to_string(manifest("resources/dump-builtin-classes.p")).expect("the program"),
        "the client did not get the program"
    );
    let names = crawl_names();
    assert!(names.len() > 1000, "the crawl has {} types", names.len());
    assert_eq!(fake.recorded("list"), format!("{}\n", names.join("\n")));
    let dlc = fake.dlc.display();
    let mut propath = format!("{dlc}/tty");
    for (library, _) in LIBRARIES {
        propath.push_str(&format!(",{dlc}/tty/{library}"));
    }
    assert_eq!(fake.recorded("propath"), propath);
    let cwd = fake.recorded("cwd");
    assert!(
        cwd.contains("/oxabl-reflect."),
        "the client did not run in the work directory: {cwd}"
    );
    fake.assert_no_work_directory();
}

#[test]
fn a_local_run_writes_the_catalog_of_the_dump() {
    let dump = fixture_dump();
    let fake = Fake::new("local_run", &Client::Dump(dump.clone()));
    let (out, kept) = (fake.dir.join("catalog.json"), fake.dir.join("kept.dump"));
    let result = run(fake.local(&[
        "--dump",
        kept.to_str().expect("UTF-8"),
        "--out",
        out.to_str().expect("UTF-8"),
    ]));
    result.assert_ok();
    assert_good_run(&fake, &dump, &out, &kept);
}

#[test]
fn a_run_through_a_prefix_writes_the_same_catalog() {
    let dump = fixture_dump();
    let fake = Fake::new("prefix_run", &Client::Dump(dump.clone()));
    let (out, kept) = (fake.dir.join("catalog.json"), fake.dir.join("kept.dump"));
    // `{root}` must be replaced: `env -C` cannot enter a directory of that name.
    let result = run(fake.remote(
        r#"["env","-C","{root}"]"#,
        &[
            "--dump",
            kept.to_str().expect("UTF-8"),
            "--out",
            out.to_str().expect("UTF-8"),
        ],
    ));
    result.assert_ok();
    assert_good_run(&fake, &dump, &out, &kept);
}

#[test]
fn a_prefix_without_a_directory_still_runs_the_client_in_the_work_directory() {
    let dump = fixture_dump();
    let fake = Fake::new("prefix_no_root", &Client::Dump(dump));
    let kept = fake.dir.join("kept.dump");
    let result = run(fake.remote(
        r#"["env"]"#,
        &["--dump", kept.to_str().expect("UTF-8"), "--dump-only"],
    ));
    result.assert_ok();
    let cwd = fake.recorded("cwd");
    assert!(
        cwd.starts_with(&fake.scratch.display().to_string()) && cwd.contains("/oxabl-reflect."),
        "the client ran in {cwd}"
    );
    fake.assert_no_work_directory();
}

#[test]
fn dump_only_writes_the_dump_and_no_catalog() {
    let dump = fixture_dump();
    let fake = Fake::new("dump_only", &Client::Dump(dump.clone()));
    let kept = fake.dir.join("kept.dump");
    let result = run(fake.local(&["--dump", kept.to_str().expect("UTF-8"), "--dump-only"]));
    result.assert_ok();
    assert_eq!(fs::read_to_string(&kept).expect("no kept dump"), dump);
    assert!(
        result.stderr.contains("wrote ") && !result.stderr.contains("types,"),
        "stderr: {}",
        result.stderr
    );
    fake.assert_no_work_directory();
}

#[test]
fn a_library_with_class_code_that_is_not_listed_fails_and_names_it() {
    let fake = Fake::new("unlisted_library", &Client::Dump(fixture_dump()));
    fake.library("extra/OpenEdge.Extra.pl", "OpenEdge/Extra/Thing.r\n");
    let kept = fake.dir.join("kept.dump");
    let result = run(fake.local(&["--dump", kept.to_str().expect("UTF-8"), "--dump-only"]));
    result.assert_failed("extra/OpenEdge.Extra.pl");
    assert!(
        result.stderr.contains("not in the library list"),
        "{}",
        result.stderr
    );
    assert!(!kept.exists(), "a failed run wrote a dump");
    assert!(!fake.record.join("program").exists(), "the client ran");
    fake.assert_no_work_directory();
}

#[test]
fn a_listed_library_that_is_absent_fails_and_names_it() {
    let fake = Fake::new("absent_library", &Client::Dump(fixture_dump()));
    fake.remove_library("netlib/OpenEdge.Net.pl");
    let kept = fake.dir.join("kept.dump");
    let result = run(fake.local(&["--dump", kept.to_str().expect("UTF-8"), "--dump-only"]));
    result.assert_failed(
        "netlib/OpenEdge.Net.pl is in the library list and is not in the installation",
    );
    assert!(!kept.exists(), "a failed run wrote a dump");
    fake.assert_no_work_directory();
}

#[test]
fn a_listed_library_without_class_code_fails_and_names_it() {
    let fake = Fake::new("hollow_library", &Client::Dump(fixture_dump()));
    fake.library("dataadmin.pl", "Vendor/Thing.r\n");
    let result = run(fake.local(&["--dump", "unused", "--dump-only"]));
    result.assert_failed("dataadmin.pl is in the library list and holds no");
}

#[test]
fn a_library_that_cannot_be_listed_fails_and_names_it() {
    let fake = Fake::new("broken_library", &Client::Dump(fixture_dump()));
    fake.library("broken.pl", "OpenEdge/Hidden/Thing.r\n");
    let result = run(fake.local(&["--dump", "unused", "--dump-only"]));
    result.assert_failed("could not list the library");
    assert!(result.stderr.contains("broken.pl"), "{}", result.stderr);
    assert!(
        result.stderr.contains("cannot read the library"),
        "{}",
        result.stderr
    );
}

/// The dump of the fixture with its last line (`END <n>`) changed by `change`.
fn with_end(change: impl Fn(&str) -> Option<String>) -> String {
    let dump = fixture_dump();
    let body = dump.trim_end_matches('\n');
    let (head, last) = body.rsplit_once('\n').expect("a dump has lines");
    assert!(
        last.starts_with("END\t"),
        "the fixture ends with END: {last}"
    );
    match change(last) {
        Some(line) => format!("{head}\n{line}\n"),
        None => format!("{head}\n"),
    }
}

#[test]
fn a_dump_with_no_end_line_writes_no_dump_and_no_catalog() {
    let fake = Fake::new("no_end", &Client::Dump(with_end(|_| None)));
    let kept = fake.dir.join("kept.dump");
    let result = run(fake.local(&["--dump", kept.to_str().expect("UTF-8"), "--dump-only"]));
    result.assert_failed("the dump has no END line");
    assert!(
        result.stderr.contains("the client ran"),
        "the log of the client is missing"
    );
    assert!(!kept.exists(), "a failed run wrote a dump");
    fake.assert_no_work_directory();
}

#[test]
fn a_dump_with_a_wrong_count_writes_no_dump_and_no_catalog() {
    let wrong = with_end(|_| Some("END\t999".to_string()));
    let fake = Fake::new("wrong_count", &Client::Dump(wrong));
    let (kept, out) = (fake.dir.join("kept.dump"), fake.dir.join("catalog.json"));
    let result = run(fake.local(&[
        "--dump",
        kept.to_str().expect("UTF-8"),
        "--out",
        out.to_str().expect("UTF-8"),
    ]));
    result.assert_failed("END says 999 types");
    assert!(!kept.exists(), "a failed run wrote a dump");
    assert!(!out.exists(), "a failed run wrote a catalog");
    fake.assert_no_work_directory();
}

#[test]
fn a_dump_that_is_not_a_dump_writes_no_catalog() {
    let fake = Fake::new("not_a_dump", &Client::Dump("hello\n".to_string()));
    let out = fake.dir.join("catalog.json");
    let result = run(fake.local(&["--out", out.to_str().expect("UTF-8")]));
    result.assert_failed("the dump does not start with");
    assert!(!out.exists(), "a failed run wrote a catalog");
    fake.assert_no_work_directory();
}

#[test]
fn a_batch_client_that_fails_shows_its_output_and_leaves_nothing() {
    let fake = Fake::new("client_fails", &Client::Exit(7));
    let kept = fake.dir.join("kept.dump");
    let result = run(fake.local(&["--dump", kept.to_str().expect("UTF-8"), "--dump-only"]));
    result.assert_failed("the batch client exited with status");
    assert!(
        result.stderr.contains("avm: the client ran"),
        "{}",
        result.stderr
    );
    assert!(!kept.exists(), "a failed run wrote a dump");
    fake.assert_no_work_directory();
}

#[test]
fn a_batch_client_that_writes_no_dump_fails() {
    let fake = Fake::new("client_no_dump", &Client::NoDump);
    let kept = fake.dir.join("kept.dump");
    let result = run(fake.remote(
        r#"["env"]"#,
        &["--dump", kept.to_str().expect("UTF-8"), "--dump-only"],
    ));
    result.assert_failed("the program wrote no dump");
    assert!(
        result.stderr.contains("avm: the client ran"),
        "{}",
        result.stderr
    );
    assert!(!kept.exists(), "a failed run wrote a dump");
    fake.assert_no_work_directory();
}

#[test]
fn the_arguments_and_the_environment_are_checked() {
    let fake = Fake::new("arguments", &Client::Dump(fixture_dump()));
    run(fake.local(&["--dump-only"])).assert_failed("`--dump-only` needs `--dump FILE`");
    run(fake.local(&["--bogus"])).assert_failed("unknown argument `--bogus`");
    run(fake.local(&["--out"])).assert_failed("`--out` needs a file");
    run(fake.local(&["--dump"])).assert_failed("`--dump` needs a file");
    run(fake.command(&[])).assert_failed("set DLC to an OpenEdge installation directory");
    let mut no_scratch = fake.command(&[]);
    no_scratch.env("OXABL_OPENEDGE_EXEC", r#"["env"]"#);
    run(no_scratch).assert_failed("set OXABL_OPENEDGE_SCRATCH");
    run(fake.remote("env", &[])).assert_failed("must be a JSON array of strings");
    run(fake.remote("[]", &[])).assert_failed("empty array");
    run(fake.remote(r#"[1]"#, &[])).assert_failed("must be a JSON array of strings");
}
