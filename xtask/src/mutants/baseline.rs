//! `cargo xtask mutants --check-baseline <dir>`: compare the survivors of a
//! cargo-mutants run with the known survivors in `.cargo/mutants-baseline.txt`.
//!
//! A survivor is keyed by its file and description, without its line and
//! column, so a survivor keeps its key when the code above it moves. The same
//! key can occur more than once (two `==` in one function); the check counts
//! each occurrence.

use std::collections::BTreeMap;
use std::path::Path;
use std::process::ExitCode;

pub const BASELINE_RELATIVE: &str = ".cargo/mutants-baseline.txt";

/// The outcome files that cargo-mutants writes in `mutants.out`. A run that
/// did not write all of them did not finish, so the check fails closed.
const OUTCOMES: [&str; 4] = ["caught", "missed", "timeout", "unviable"];

/// More lines than a run of this workspace makes; a larger file is a wrong input.
const MAX_LINES: usize = 100_000;

/// Prints the counts of each outcome and the survivors that the baseline does
/// not know. Fails when there is one, or when an input is missing.
pub fn run(output: &Path, baseline: &Path) -> ExitCode {
    match check(output, baseline) {
        Ok((text, new_count)) => {
            print!("{text}");
            if new_count == 0 {
                ExitCode::SUCCESS
            } else {
                ExitCode::FAILURE
            }
        }
        Err(message) => {
            eprintln!("mutants: {message}");
            ExitCode::FAILURE
        }
    }
}

fn check(output: &Path, baseline: &Path) -> Result<(String, usize), String> {
    let mut counts = Vec::with_capacity(OUTCOMES.len());
    // A timeout is judged like a survivor: a mutant that only slows a loop
    // down, with no test that can tell it from the code, is listed in the
    // baseline, or the check fails.
    let mut missed = Vec::new();
    for kind in OUTCOMES {
        let keys = keys(&read(&output.join(format!("{kind}.txt")))?)?;
        counts.push((kind, keys.len()));
        if kind == "missed" || kind == "timeout" {
            missed.extend(keys);
        }
    }
    let known = keys(&read(baseline)?)?;
    let new = new_survivors(&missed, &known);
    assert!(
        new.len() <= missed.len(),
        "a new survivor is a missed mutant"
    );
    Ok((render(&counts, &new), new.len()))
}

fn read(path: &Path) -> Result<String, String> {
    std::fs::read_to_string(path)
        .map_err(|error| format!("cannot read {}: {error}", path.display()))
}

/// The keys of the lines of an outcome file or of the baseline. Blank lines
/// and lines that start with `#` are skipped.
fn keys(text: &str) -> Result<Vec<String>, String> {
    let mut keys = Vec::new();
    for line in text.lines() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        if keys.len() == MAX_LINES {
            return Err(format!("more than {MAX_LINES} mutants in one file"));
        }
        keys.push(key(line));
    }
    Ok(keys)
}

/// `path:line:column: description` gives `path: description`. A line in
/// another form is its own key, so the baseline can hold either form.
fn key(line: &str) -> String {
    if let Some((path, rest)) = line.split_once(':')
        && let Some(description) = without_position(rest)
    {
        return format!("{path}: {description}");
    }
    line.to_owned()
}

fn without_position(rest: &str) -> Option<&str> {
    let (line, rest) = rest.split_once(':')?;
    let (column, description) = rest.split_once(':')?;
    if is_number(line) && is_number(column) {
        Some(description.trim_start())
    } else {
        None
    }
}

fn is_number(text: &str) -> bool {
    !text.is_empty() && text.bytes().all(|byte| byte.is_ascii_digit())
}

/// Each missed key that the baseline does not hold, counted per occurrence.
fn new_survivors(missed: &[String], known: &[String]) -> Vec<String> {
    let mut left: BTreeMap<&str, usize> = BTreeMap::new();
    for key in known {
        *left.entry(key.as_str()).or_default() += 1;
    }
    let mut new = Vec::new();
    for key in missed {
        match left.get_mut(key.as_str()) {
            Some(count) if *count > 0 => *count -= 1,
            _ => new.push(key.clone()),
        }
    }
    new.sort();
    new
}

fn render(counts: &[(&str, usize)], new: &[String]) -> String {
    let mut text = String::from("| Outcome | Mutants |\n| --- | --- |\n");
    for (kind, count) in counts {
        text.push_str(&format!("| {kind} | {count} |\n"));
    }
    if new.is_empty() {
        text.push_str("\nNo survivor outside `.cargo/mutants-baseline.txt`.\n");
    } else {
        text.push_str(&format!(
            "\n{} survivors are not in `.cargo/mutants-baseline.txt`. Add a test that catches each one, or add its line to the baseline:\n\n```text\n",
            new.len()
        ));
        for key in new {
            text.push_str(key);
            text.push('\n');
        }
        text.push_str("```\n");
    }
    text
}
