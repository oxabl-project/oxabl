//! Black-box tests of `cargo xtask mutants --check-baseline` on synthetic
//! `mutants.out` directories.

use std::path::PathBuf;
use std::process::{Command, Output};

const BASELINE: &str = "\
# Known survivors.

crates/alpha/src/lib.rs: replace == with != in check
crates/alpha/src/lib.rs:40:9: replace size -> usize with 0
";

struct Run {
    dir: PathBuf,
}

impl Run {
    /// A finished run: every outcome file, with `missed` as given.
    fn new(name: &str, missed: &str) -> Run {
        let dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join(name);
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(dir.join("mutants.out")).expect("create mutants.out");
        let run = Run { dir };
        run.write(
            "mutants.out/caught.txt",
            "crates/alpha/src/lib.rs:3:5: replace f -> bool with true\n",
        );
        run.write("mutants.out/missed.txt", missed);
        run.write("mutants.out/timeout.txt", "");
        run.write("mutants.out/unviable.txt", "");
        run.write("baseline.txt", BASELINE);
        run
    }

    fn write(&self, file: &str, text: &str) {
        std::fs::write(self.dir.join(file), text).expect("write file");
    }

    fn check(&self) -> Output {
        Command::new(env!("CARGO_BIN_EXE_xtask"))
            .args([
                "mutants",
                "--check-baseline",
                "mutants.out",
                "--baseline",
                "baseline.txt",
            ])
            .current_dir(&self.dir)
            .output()
            .expect("run xtask")
    }
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

#[test]
fn known_survivors_pass_also_when_their_lines_moved() {
    let run = Run::new(
        "mutants-known",
        "crates/alpha/src/lib.rs:12:14: replace == with != in check\n\
         crates/alpha/src/lib.rs:57:9: replace size -> usize with 0\n",
    );
    let output = run.check();
    assert!(output.status.success(), "{}", stdout(&output));
    assert!(
        stdout(&output).contains("| missed | 2 |"),
        "{}",
        stdout(&output)
    );
    assert!(
        stdout(&output).contains("| caught | 1 |"),
        "{}",
        stdout(&output)
    );
}

#[test]
fn a_new_survivor_fails_and_is_named_without_its_position() {
    let run = Run::new(
        "mutants-new",
        "crates/alpha/src/lib.rs:12:14: replace == with != in check\n\
         crates/alpha/src/lib.rs:70:5: delete ! in other\n",
    );
    let output = run.check();
    assert!(!output.status.success(), "{}", stdout(&output));
    let text = stdout(&output);
    assert!(
        text.contains("\ncrates/alpha/src/lib.rs: delete ! in other\n"),
        "{text}"
    );
    assert!(!text.contains("replace == with != in check\n```"), "{text}");
}

#[test]
fn a_second_occurrence_of_a_known_survivor_is_new() {
    let run = Run::new(
        "mutants-twice",
        "crates/alpha/src/lib.rs:12:14: replace == with != in check\n\
         crates/alpha/src/lib.rs:15:20: replace == with != in check\n",
    );
    let output = run.check();
    assert!(!output.status.success(), "{}", stdout(&output));
    assert!(
        stdout(&output).contains("1 survivors are not in"),
        "{}",
        stdout(&output)
    );
}

#[test]
fn a_run_without_every_outcome_file_fails() {
    let run = Run::new("mutants-unfinished", "");
    std::fs::remove_file(run.dir.join("mutants.out/timeout.txt")).expect("remove timeout.txt");
    let output = run.check();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("timeout.txt"));
}

#[test]
fn a_missing_baseline_fails() {
    let run = Run::new("mutants-no-baseline", "");
    std::fs::remove_file(run.dir.join("baseline.txt")).expect("remove baseline");
    let output = run.check();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("baseline.txt"));
}

#[test]
fn a_timeout_is_judged_like_a_survivor() {
    let run = Run::new("mutants-timeout", "");
    run.write(
        "mutants.out/timeout.txt",
        "crates/alpha/src/lib.rs:9:9: replace == with != in check\n",
    );
    let output = run.check();
    assert!(output.status.success(), "{}", stdout(&output));

    run.write(
        "mutants.out/timeout.txt",
        "crates/alpha/src/lib.rs:9:9: replace + with * in loop_over\n",
    );
    let output = run.check();
    assert!(!output.status.success(), "{}", stdout(&output));
    assert!(
        stdout(&output).contains("crates/alpha/src/lib.rs: replace + with * in loop_over"),
        "{}",
        stdout(&output)
    );
}
