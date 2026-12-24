//! The startup parameters of an agent as the AVM reads them: the words of `agentStartupParam`,
//! with each `-pf` file read in place, and the database connections they hold.

use std::path::{Path, PathBuf};

use oxabl_workspace::read_bytes;
use serde::Serialize;

use super::files::sha256_hex;
use super::words;

/// The most `-pf` files in one read, and the most levels of `-pf` inside `-pf`.
pub const FILES_MAX: usize = 64;
pub const DEPTH_MAX: u32 = 8;
/// The most words of all the files together.
pub const WORDS_TOTAL_MAX: usize = 4096;
/// The largest parameter file that is read.
pub const FILE_BYTES_MAX: u64 = 1 << 20;

/// Words that a launch must set itself: a second value would change what the AVM runs.
pub const REFUSED_WORDS: [&str; 3] = ["-p", "-param", "-debugReady"];

/// Words that take a value and belong to the connection that a `-db` opens.
const CONNECTION_VALUE_WORDS: [&str; 4] = ["-H", "-S", "-N", "-ld"];
const CONNECTION_FLAG_WORDS: [&str; 2] = ["-1", "-RO"];

/// One `-pf` file that the parameters name.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ParameterFile {
    pub path: String,
    /// False when this machine could not read the file: the AVM reads it when it runs.
    pub readable: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub why: Option<String>,
    /// The SHA-256 of the file that this machine read, so a changed file changes the answer.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sha256: Option<String>,
}

/// Where the instance is on this machine, when the AVM sees it at another path. A `-pf` path
/// under the instance directory of the AVM is the same file under the instance directory of this
/// machine. Any other path is the AVM's: the same path here can be another file.
#[derive(Debug, Clone, Copy)]
pub struct HostMap<'a> {
    pub avm_instance: &'a str,
    pub instance: &'a Path,
}

impl HostMap<'_> {
    fn locate(&self, path: &str) -> Result<PathBuf, String> {
        let base = self.avm_instance.trim_end_matches('/');
        let rest = path
            .strip_prefix(base)
            .and_then(|rest| rest.strip_prefix('/'))
            .filter(|_| !base.is_empty());
        match rest {
            Some(rest) if !rest.split('/').any(|part| part == "..") => Ok(self.instance.join(rest)),
            _ => Err(
                "a path of the AVM outside the instance: the AVM reads it when it runs".to_string(),
            ),
        }
    }
}

/// One `-db` with the options of its connection, and where the words came from.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Connection {
    pub text: String,
    pub source: String,
}

/// The parameters of the agent after the `-pf` files are read in place.
#[derive(Debug, Default)]
pub struct Parameters {
    pub files: Vec<ParameterFile>,
    pub connections: Vec<Connection>,
}

/// Reads the `-pf` files that `startup` names, and finds the connections. `source` names the
/// words in the text of a connection.
///
/// # Errors
///
/// The text that names a limit, a word that a launch must set itself, or a `-pf` without a name.
pub fn read(
    startup: &[String],
    source: &str,
    map: Option<HostMap<'_>>,
) -> Result<Parameters, String> {
    let mut reading = Reading {
        map,
        parameters: Parameters::default(),
        effective: Vec::new(),
    };
    reading.walk(startup, source, 0)?;
    for (word, from) in &reading.effective {
        if REFUSED_WORDS.contains(&word.as_str()) {
            return Err(format!(
                "the parameters of the agent hold {word} (in {from}): the debugger sets {} itself",
                REFUSED_WORDS.join(", ")
            ));
        }
    }
    let mut parameters = reading.parameters;
    parameters.connections = connections(&reading.effective);
    Ok(parameters)
}

// The state of one read: the files seen, and the words in the order the AVM reads them, each
// with the place it came from.
struct Reading<'a> {
    map: Option<HostMap<'a>>,
    parameters: Parameters,
    effective: Vec<(String, String)>,
}

impl Reading<'_> {
    fn walk(&mut self, words: &[String], source: &str, depth: u32) -> Result<(), String> {
        assert!(depth <= DEPTH_MAX, "the caller stops at the depth limit");
        let mut at = 0;
        while at < words.len() {
            if words[at] == "-pf" {
                let path = words
                    .get(at + 1)
                    .ok_or_else(|| format!("-pf has no file name (in {source})"))?;
                self.include(path, depth + 1)?;
                at += 2;
                continue;
            }
            self.effective.push((words[at].clone(), source.to_string()));
            if self.effective.len() > WORDS_TOTAL_MAX {
                return Err(format!("more than {WORDS_TOTAL_MAX} startup words"));
            }
            at += 1;
        }
        Ok(())
    }

    fn include(&mut self, path: &str, depth: u32) -> Result<(), String> {
        if depth > DEPTH_MAX {
            return Err(format!(
                "-pf files are nested more than {DEPTH_MAX} levels deep"
            ));
        }
        if self.parameters.files.iter().any(|file| file.path == path) {
            return Ok(());
        }
        if self.parameters.files.len() >= FILES_MAX {
            return Err(format!("more than {FILES_MAX} -pf files"));
        }
        let (readable, why, sha256, text) = match read_file(path, self.map) {
            Ok((text, sha256)) => (true, None, Some(sha256), text),
            Err(why) => (false, Some(why), None, String::new()),
        };
        self.parameters.files.push(ParameterFile {
            path: path.to_string(),
            readable,
            why,
            sha256,
        });
        for (number, line) in text.lines().enumerate() {
            let at = |error: String| format!("{path} line {}: {error}", number + 1);
            let words = words::split(cut_comment(line).map_err(at)?).map_err(at)?;
            self.walk(&words, path, depth)?;
        }
        Ok(())
    }
}

// The text of a `-pf` file and its hash, or why this machine does not read it.
fn read_file(path: &str, map: Option<HostMap<'_>>) -> Result<(String, String), String> {
    // With a map the path is the AVM's, and an AVM of a container writes `/` paths even when this
    // machine is a Windows one.
    let absolute = Path::new(path).is_absolute() || (map.is_some() && path.starts_with('/'));
    if !absolute {
        return Err("a relative path: the AVM reads it from its own directory".to_string());
    }
    let host = match map {
        Some(map) => map.locate(path)?,
        None => PathBuf::from(path),
    };
    let bytes = read_bytes(&host, FILE_BYTES_MAX)?;
    let sha256 = sha256_hex(&bytes);
    let text = String::from_utf8(bytes).map_err(|_| "it is not UTF-8 text".to_string())?;
    Ok((text, sha256))
}

/// The line without its comment. The AVM reads a `#` that is not in quotes as the start of a
/// comment, at the start of a word and inside a word too (a real AVM, 12.8: `-s 5#0` is `-s 5`).
/// What it does with a `#` in quotes was not established, so the reader refuses it.
///
/// # Errors
///
/// The text that names a `#` in quotes.
pub fn cut_comment(line: &str) -> Result<&str, String> {
    let mut quote: Option<char> = None;
    for (at, c) in line.char_indices() {
        match (quote, c) {
            (Some(open), c) if c == open => quote = None,
            (None, '"' | '\'') => quote = Some(c),
            (Some(_), '#') => {
                return Err(
                    "a # in quotes: the reader does not know whether the AVM reads it as a comment"
                        .to_string(),
                );
            }
            (None, '#') => return Ok(&line[..at]),
            _ => {}
        }
    }
    Ok(line)
}

// Each `-db` with the connection options that follow it.
fn connections(effective: &[(String, String)]) -> Vec<Connection> {
    let mut found = Vec::new();
    let mut at = 0;
    while at < effective.len() {
        let (word, source) = &effective[at];
        at += 1;
        if word != "-db" {
            continue;
        }
        let mut text = word.clone();
        if let Some((name, _)) = effective.get(at) {
            text.push(' ');
            text.push_str(name);
            at += 1;
        }
        while let Some((option, _)) = effective.get(at) {
            if CONNECTION_FLAG_WORDS.contains(&option.as_str()) {
                text.push(' ');
                text.push_str(option);
                at += 1;
            } else if CONNECTION_VALUE_WORDS.contains(&option.as_str()) {
                text.push(' ');
                text.push_str(option);
                if let Some((value, _)) = effective.get(at + 1) {
                    text.push(' ');
                    text.push_str(value);
                }
                at += 2;
            } else {
                break;
            }
        }
        found.push(Connection {
            text,
            source: source.clone(),
        });
    }
    found
}

/// The words with the value of `-P` hidden: the report goes to a screen and to a log.
#[must_use]
pub fn masked(words: &[String]) -> Vec<String> {
    let mut hide = false;
    words
        .iter()
        .map(|word| {
            let shown = if hide {
                "****".to_string()
            } else {
                word.clone()
            };
            hide = word == "-P";
            shown
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn words(text: &str) -> Vec<String> {
        words::split(text).unwrap()
    }

    #[test]
    fn connections_take_their_options_and_stop_at_another_word() {
        let startup = words("-T /t -db a -H h -S 1 -db b -1 -N TCP -s 5 -db c");
        let parameters = read(&startup, "agentStartupParam", None).unwrap();
        let texts: Vec<&str> = parameters
            .connections
            .iter()
            .map(|connection| connection.text.as_str())
            .collect();
        assert_eq!(texts, ["-db a -H h -S 1", "-db b -1 -N TCP", "-db c"]);
    }

    #[test]
    fn the_words_the_launch_sets_are_refused_and_a_password_is_hidden() {
        for word in ["-p", "-param", "-debugReady"] {
            let error = read(&words(&format!("-T x {word} y")), "s", None).unwrap_err();
            assert!(error.contains(word), "{error}");
        }
        assert_eq!(
            masked(&words("-U me -P secret -T x")),
            ["-U", "me", "-P", "****", "-T", "x"]
        );
    }

    #[test]
    fn a_pf_without_a_name_and_a_relative_pf_are_reported() {
        assert!(
            read(&words("-pf"), "s", None)
                .unwrap_err()
                .contains("no file name")
        );
        let parameters = read(&words("-pf rel.pf"), "s", None).unwrap();
        assert!(!parameters.files[0].readable);
        assert!(
            parameters.files[0]
                .why
                .as_deref()
                .unwrap()
                .contains("relative")
        );
    }

    #[test]
    fn a_comment_ends_the_line_at_a_hash_outside_quotes() {
        assert_eq!(cut_comment("-db a -S 1 # -p x").unwrap(), "-db a -S 1 ");
        assert_eq!(cut_comment("# all").unwrap(), "");
        assert_eq!(cut_comment("-s 5#0").unwrap(), "-s 5");
        assert_eq!(cut_comment("-U \"me\" -T x").unwrap(), "-U \"me\" -T x");
        assert!(cut_comment("-P \"a#b\"").unwrap_err().contains("quotes"));
    }

    #[test]
    fn a_path_under_the_avms_instance_is_read_from_the_instance_here() {
        let dir = std::env::temp_dir().join(format!("oxabl-pasoe-map-{}", std::process::id()));
        std::fs::create_dir_all(dir.join("conf")).unwrap();
        std::fs::write(dir.join("conf/a.pf"), "-db mapped -S 1\n").unwrap();
        let map = HostMap {
            avm_instance: "/psc/wrk/erp",
            instance: &dir,
        };
        let inside = words("-pf /psc/wrk/erp/conf/a.pf");
        let parameters = read(&inside, "s", Some(map)).unwrap();
        assert!(parameters.files[0].readable, "{:?}", parameters.files);
        assert_eq!(parameters.connections[0].text, "-db mapped -S 1");
        assert_eq!(
            parameters.files[0].sha256.as_deref().map(str::len),
            Some(64)
        );
        // A sibling that starts with the same letters, a path outside it and a `..` are the AVM's.
        for path in [
            "/psc/wrk/erp-connect.pf",
            "/etc/passwd",
            "/psc/wrk/erp/../x.pf",
        ] {
            let parameters = read(&words(&format!("-pf {path}")), "s", Some(map)).unwrap();
            assert!(!parameters.files[0].readable, "{path}");
            let why = parameters.files[0].why.as_deref().unwrap();
            assert!(why.contains("path of the AVM"), "{why}");
        }
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_pf_that_is_missing_is_not_an_error() {
        let parameters = read(&words("-pf /no/such/dir/x.pf"), "s", None).unwrap();
        assert_eq!(parameters.files.len(), 1);
        assert!(!parameters.files[0].readable);
        assert!(parameters.connections.is_empty());
    }
}
