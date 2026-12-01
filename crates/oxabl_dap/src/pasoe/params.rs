//! The startup parameters of an agent as the AVM reads them: the words of `agentStartupParam`,
//! with each `-pf` file read in place, and the database connections they hold.

use std::path::Path;

use serde::Serialize;

use super::files::read_text;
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
pub fn read(startup: &[String], source: &str) -> Result<Parameters, String> {
    let mut parameters = Parameters::default();
    let mut effective: Vec<(String, String)> = Vec::new();
    walk(startup, source, 0, &mut parameters, &mut effective)?;
    for (word, from) in &effective {
        if REFUSED_WORDS.contains(&word.as_str()) {
            return Err(format!(
                "the parameters of the agent hold {word} (in {from}): the debugger sets {} itself",
                REFUSED_WORDS.join(", ")
            ));
        }
    }
    parameters.connections = connections(&effective);
    Ok(parameters)
}

fn walk(
    words: &[String],
    source: &str,
    depth: u32,
    parameters: &mut Parameters,
    effective: &mut Vec<(String, String)>,
) -> Result<(), String> {
    assert!(depth <= DEPTH_MAX, "the caller stops at the depth limit");
    let mut at = 0;
    while at < words.len() {
        if words[at] == "-pf" {
            let path = words
                .get(at + 1)
                .ok_or_else(|| format!("-pf has no file name (in {source})"))?;
            include(path, depth + 1, parameters, effective)?;
            at += 2;
            continue;
        }
        effective.push((words[at].clone(), source.to_string()));
        if effective.len() > WORDS_TOTAL_MAX {
            return Err(format!("more than {WORDS_TOTAL_MAX} startup words"));
        }
        at += 1;
    }
    Ok(())
}

fn include(
    path: &str,
    depth: u32,
    parameters: &mut Parameters,
    effective: &mut Vec<(String, String)>,
) -> Result<(), String> {
    if depth > DEPTH_MAX {
        return Err(format!(
            "-pf files are nested more than {DEPTH_MAX} levels deep"
        ));
    }
    if parameters.files.iter().any(|file| file.path == path) {
        return Ok(());
    }
    if parameters.files.len() >= FILES_MAX {
        return Err(format!("more than {FILES_MAX} -pf files"));
    }
    let text = if Path::new(path).is_absolute() {
        read_text(Path::new(path), FILE_BYTES_MAX).map_err(|error| error.to_string())
    } else {
        Err("a relative path: the AVM reads it from its own directory".to_string())
    };
    let (readable, why, text) = match text {
        Ok(text) => (true, None, text),
        Err(why) => (false, Some(why), String::new()),
    };
    parameters.files.push(ParameterFile {
        path: path.to_string(),
        readable,
        why,
    });
    for (number, line) in text.lines().enumerate() {
        if line.trim_start().starts_with('#') {
            continue;
        }
        let words =
            words::split(line).map_err(|error| format!("{path} line {}: {error}", number + 1))?;
        walk(&words, path, depth, parameters, effective)?;
    }
    Ok(())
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
        let parameters = read(&startup, "agentStartupParam").unwrap();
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
            let error = read(&words(&format!("-T x {word} y")), "s").unwrap_err();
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
            read(&words("-pf"), "s")
                .unwrap_err()
                .contains("no file name")
        );
        let parameters = read(&words("-pf rel.pf"), "s").unwrap();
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
    fn a_pf_that_is_missing_is_not_an_error() {
        let parameters = read(&words("-pf /no/such/dir/x.pf"), "s").unwrap();
        assert_eq!(parameters.files.len(), 1);
        assert!(!parameters.files[0].readable);
        assert!(parameters.connections.is_empty());
    }
}
