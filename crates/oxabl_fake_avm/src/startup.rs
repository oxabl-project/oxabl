//! The startup program of a worker, as the fake reads it.
//!
//! A line of the program asks for one effect, with or without a leading `//`
//! (the plan reads a startup program, so a test writes valid ABL):
//! `FAKE-ALIAS <alias> <ldb>` makes an alias, `FAKE-FAIL <text>` is an error
//! with that text, `FAKE-FAIL-HEX <hex>` is an error whose text is those bytes,
//! `FAKE-STOP` is the STOP condition, `FAKE-QUIT` ends the process, `FAKE-OUT <text>` prints a line,
//! `FAKE-PUT <text>` prints text with no line feed and `FAKE-APPEND <file>
//! <text>` adds a line to a file, as an editor that saves it while the build
//! runs does. The effects run in order.
//!
//! Like the real worker, the fake reads the file once, hashes the bytes it
//! read and runs those bytes, redirects the output of the program to a place
//! of its own, and fails the program when a line of that output is an error
//! message (it starts with `**` or ends with a number in parentheses).

use std::path::{Path, PathBuf};

use sha2::{Digest, Sha256};

/// What running the program did.
pub enum Outcome {
    /// It ended; these aliases exist now.
    Done {
        size: usize,
        sha256: String,
        aliases: Vec<(String, String)>,
    },
    /// It raised an error or STOP with this text.
    Failed {
        size: usize,
        sha256: String,
        text: Vec<u8>,
    },
    /// It ran QUIT.
    Quit { size: usize, sha256: String },
    /// There is no such file.
    NotFound,
}

/// The file the worker finds: below the working directory first, then on the
/// PROPATH of the session.
fn find(path: &str, propath: &[String]) -> Option<PathBuf> {
    let below = Path::new(path);
    if below.is_file() {
        return Some(below.to_path_buf());
    }
    propath
        .iter()
        .map(|entry| Path::new(entry).join(path))
        .find(|candidate| candidate.is_file())
}

/// Whether a line of output is an error message.
fn is_error_line(line: &str) -> bool {
    let line = line.trim();
    if line.starts_with("**") {
        return true;
    }
    let Some(inner) = line
        .strip_suffix(')')
        .and_then(|rest| rest.rsplit_once('('))
    else {
        return false;
    };
    !inner.1.is_empty() && inner.1.bytes().all(|byte| byte.is_ascii_digit())
}

fn unhex(text: &str) -> Vec<u8> {
    (0..text.len() / 2)
        .filter_map(|at| u8::from_str_radix(&text[at * 2..at * 2 + 2], 16).ok())
        .collect()
}

/// The text of a failed run: the output, when a line of it is an error.
fn output_failure(output: &[String]) -> Option<Vec<u8>> {
    output
        .iter()
        .any(|line| is_error_line(line))
        .then(|| output.join("\n").into_bytes())
}

/// The extension, with its dot, that the worker's private copy of `found`
/// keeps: an r-code file must stay r-code. `.p` when there is none.
fn extension_of(found: &Path) -> String {
    match found.extension().and_then(|ext| ext.to_str()) {
        Some(ext)
            if (1..=4).contains(&ext.len()) && ext.bytes().all(|b| b.is_ascii_alphanumeric()) =>
        {
            format!(".{}", ext.to_ascii_lowercase())
        }
        _ => ".p".to_string(),
    }
}

/// Where the worker puts its copy of the program `found`, in the private
/// directory `dir`, and under what name.
pub fn private_copy(dir: &Path, found: &Path) -> PathBuf {
    let id = format!(
        "{:016x}{:08x}",
        std::process::id() as u64,
        found.as_os_str().len()
    );
    dir.join(format!("oxstartup{id}{}", extension_of(found)))
}

/// Runs the program `path`, relative to the working directory or on
/// `propath`. The worker writes the bytes it read to a copy in `dir` and
/// removes it when the program ends, and `copied` is told its path.
pub fn run(path: &str, propath: &[String], dir: &Path, copied: &mut dyn FnMut(&Path)) -> Outcome {
    let Some(found) = find(path, propath) else {
        return Outcome::NotFound;
    };
    let Ok(bytes) = std::fs::read(&found) else {
        return Outcome::NotFound;
    };
    let copy = private_copy(dir, &found);
    if std::fs::write(&copy, &bytes).is_err() {
        let text = format!(
            "cannot write the private copy {} of the program",
            copy.display()
        );
        return Outcome::Failed {
            size: bytes.len(),
            sha256: format!("{:x}", Sha256::digest(&bytes)),
            text: text.into_bytes(),
        };
    }
    copied(&copy);
    let outcome = play(&bytes);
    if let Err(error) = std::fs::remove_file(&copy) {
        eprintln!("oxabl_fake_avm: cannot remove {}: {error}", copy.display());
    }
    outcome
}

fn append(file: &str, text: &str) {
    use std::io::Write;
    let mut open = match std::fs::OpenOptions::new().append(true).open(file) {
        Ok(open) => open,
        Err(error) => return eprintln!("oxabl_fake_avm: cannot open {file}: {error}"),
    };
    if let Err(error) = writeln!(open, "{text}") {
        eprintln!("oxabl_fake_avm: cannot append to {file}: {error}");
    }
}

/// Plays the lines of `bytes`.
fn play(bytes: &[u8]) -> Outcome {
    let (size, sha256) = (bytes.len(), format!("{:x}", Sha256::digest(bytes)));
    let text = String::from_utf8_lossy(bytes);
    let mut aliases = Vec::new();
    let mut output = Vec::new();
    let mut open = String::new();
    for line in text.lines() {
        // A program that oxabl reads has each effect in a line comment.
        let line = line.trim().trim_start_matches("//").trim_start();
        if let Some(rest) = line.strip_prefix("FAKE-ALIAS ") {
            let mut words = rest.split_whitespace();
            if let (Some(alias), Some(ldb)) = (words.next(), words.next()) {
                aliases.push((alias.to_string(), ldb.to_string()));
            }
        } else if let Some(message) = line.strip_prefix("FAKE-FAIL-HEX ") {
            let text = unhex(message.trim());
            return Outcome::Failed { size, sha256, text };
        } else if let Some(message) = line.strip_prefix("FAKE-FAIL ") {
            let text = message.as_bytes().to_vec();
            return Outcome::Failed { size, sha256, text };
        } else if let Some(shown) = line.strip_prefix("FAKE-OUT ") {
            output.push(format!("{open}{shown}"));
            open.clear();
        } else if let Some(shown) = line.strip_prefix("FAKE-PUT ") {
            // No line feed: the text joins the next line, as on a real stream.
            open.push_str(shown);
        } else if let Some(rest) = line.strip_prefix("FAKE-APPEND ") {
            if let Some((file, added)) = rest.split_once(' ') {
                append(file, added);
            }
        } else if line == "FAKE-STOP" {
            let text = b"the program raised the STOP condition".to_vec();
            return Outcome::Failed { size, sha256, text };
        } else if line == "FAKE-QUIT" {
            return Outcome::Quit { size, sha256 };
        }
    }
    if !open.is_empty() {
        output.push(open);
    }
    match output_failure(&output) {
        Some(text) => Outcome::Failed { size, sha256, text },
        None => Outcome::Done {
            size,
            sha256,
            aliases,
        },
    }
}
