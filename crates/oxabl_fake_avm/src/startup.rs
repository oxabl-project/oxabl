//! The startup program of a worker, as the fake reads it.
//!
//! A line of the program asks for one effect: `FAKE-ALIAS <alias> <ldb>` makes
//! an alias, `FAKE-FAIL <text>` is an error with that text, `FAKE-STOP` is the
//! STOP condition and `FAKE-QUIT` ends the process. The effects run in order.

use std::path::{Path, PathBuf};

/// What running the program did.
pub enum Outcome {
    /// It ended; these aliases exist now.
    Done {
        found: PathBuf,
        aliases: Vec<(String, String)>,
    },
    /// It raised an error or STOP with this text.
    Failed { found: PathBuf, text: String },
    /// It ran QUIT.
    Quit { found: PathBuf },
    /// There is no such file.
    NotFound,
}

/// Runs the program `path`, relative to the working directory.
pub fn run(path: &str) -> Outcome {
    let Ok(found) = Path::new(path).canonicalize() else {
        return Outcome::NotFound;
    };
    let Ok(text) = std::fs::read_to_string(&found) else {
        return Outcome::NotFound;
    };
    let mut aliases = Vec::new();
    for line in text.lines() {
        let line = line.trim();
        if let Some(rest) = line.strip_prefix("FAKE-ALIAS ") {
            let mut words = rest.split_whitespace();
            if let (Some(alias), Some(ldb)) = (words.next(), words.next()) {
                aliases.push((alias.to_string(), ldb.to_string()));
            }
        } else if let Some(message) = line.strip_prefix("FAKE-FAIL ") {
            return Outcome::Failed {
                found,
                text: message.to_string(),
            };
        } else if line == "FAKE-STOP" {
            return Outcome::Failed {
                found,
                text: "the program raised the STOP condition".to_string(),
            };
        } else if line == "FAKE-QUIT" {
            return Outcome::Quit { found };
        }
    }
    Outcome::Done { found, aliases }
}
