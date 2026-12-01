//! The words of a startup parameter string and of a parameter file line, and the `${NAME}`
//! references of a value.

use std::collections::BTreeMap;

/// The most words of one string or line.
pub const WORDS_MAX: usize = 256;
/// The longest word or expanded value, in bytes.
pub const WORD_BYTES_MAX: usize = 4096;
/// The most `${...}` references in one value.
pub const REFERENCES_MAX: usize = 32;
/// The longest name of a variable.
pub const VARIABLE_NAME_BYTES_MAX: usize = 64;

/// Splits a string at white space. A quote (`"` or `'`) holds white space until the same quote
/// comes again, and is not part of the word. There is no escape: a backslash is a character.
///
/// # Errors
///
/// The text that names an open quote or a limit.
pub fn split(text: &str) -> Result<Vec<String>, String> {
    let mut words: Vec<String> = Vec::new();
    let mut word = String::new();
    let mut started = false;
    let mut quote: Option<char> = None;
    for c in text.chars() {
        match (quote, c) {
            (Some(open), c) if c == open => quote = None,
            (Some(_), c) => word.push(c),
            (None, '"' | '\'') => {
                quote = Some(c);
                started = true;
            }
            (None, c) if c.is_ascii_whitespace() => {
                if started {
                    words.push(std::mem::take(&mut word));
                    started = false;
                }
            }
            (None, c) => {
                word.push(c);
                started = true;
            }
        }
        if word.len() > WORD_BYTES_MAX {
            return Err(format!("a word is longer than {WORD_BYTES_MAX} bytes"));
        }
        if words.len() > WORDS_MAX {
            return Err(format!("more than {WORDS_MAX} words"));
        }
    }
    if quote.is_some() {
        return Err("a quote is not closed".to_string());
    }
    if started {
        words.push(word);
    }
    if words.len() > WORDS_MAX {
        return Err(format!("more than {WORDS_MAX} words"));
    }
    Ok(words)
}

/// Where the value of a variable came from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Origin {
    /// `CATALINA_BASE` and `catalina.base`: the instance directory.
    Instance,
    /// The launch configuration named it.
    Launch,
}

/// What `${NAME}` stands for: the instance directory (as the AVM sees it) for the two names that
/// mean it, and the variables of the launch configuration. Nothing else is known: the reader
/// does not read the environment of this machine, which is not the environment of the agent.
pub struct Variables<'a> {
    pub instance: &'a str,
    pub launch: &'a BTreeMap<String, String>,
}

pub const INSTANCE_NAMES: [&str; 2] = ["CATALINA_BASE", "catalina.base"];

impl Variables<'_> {
    fn get(&self, name: &str) -> Option<(&str, Origin)> {
        if INSTANCE_NAMES.contains(&name) {
            return Some((self.instance, Origin::Instance));
        }
        self.launch
            .get(name)
            .map(|value| (value.as_str(), Origin::Launch))
    }
}

/// Where an expanded value is used. The reader replaces a reference after it has split the text,
/// and does not know whether the agent replaces first and splits after. A value that the two
/// orders would read differently is refused.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Place {
    /// An entry of a PROPATH: a `,` would make two entries.
    Propath,
    /// A startup word: white space or a quote would make two words or end the quoting.
    Word,
}

fn fit(name: &str, text: &str, place: Place) -> Result<(), String> {
    let (bad, what) = match place {
        Place::Propath => (text.contains(','), "a comma, and it is used in the PROPATH"),
        Place::Word => (
            text.chars()
                .any(|c| c.is_whitespace() || c == '"' || c == '\''),
            "white space or a quote, and it is used in a startup parameter",
        ),
    };
    if bad {
        return Err(format!(
            "${{{name}}} has a value with {what}: the reader does not know whether the agent \
             splits the text before or after it replaces the reference"
        ));
    }
    Ok(())
}

/// Replaces each `${NAME}` of `value` in one pass: a replacement is never scanned again. `used`
/// gets each name and value that was replaced. An `@{...}` (the registry form of
/// `ubroker.properties`) is not a reference that this file is known to use: it is an error.
///
/// # Errors
///
/// The text that names a variable that is not known, a reference that is not closed or not a
/// name, a value that does not fit its place, or a limit.
pub fn expand(
    value: &str,
    variables: &Variables<'_>,
    place: Place,
    used: &mut Vec<(String, String, Origin)>,
) -> Result<String, String> {
    if value.contains("@{") {
        return Err(format!(
            "an @{{ reference is not understood in {value}: only ${{NAME}} is read"
        ));
    }
    let mut out = String::with_capacity(value.len());
    let mut rest = value;
    let mut references = 0_usize;
    while let Some(at) = rest.find("${") {
        out.push_str(&rest[..at]);
        let after = &rest[at + 2..];
        let end = after
            .find('}')
            .ok_or_else(|| format!("a ${{ is not closed in {value}"))?;
        let name = &after[..end];
        if !valid_variable_name(name) {
            return Err(format!("${{{name}}} is not a variable name"));
        }
        references += 1;
        if references > REFERENCES_MAX {
            return Err(format!("more than {REFERENCES_MAX} references in {value}"));
        }
        let (text, origin) = variables.get(name).ok_or_else(|| {
            format!(
                "${{{name}}} is not known: the reader knows CATALINA_BASE and catalina.base, \
                 and the variables of the launch configuration (pasoe.variables)"
            )
        })?;
        fit(name, text, place)?;
        out.push_str(text);
        if !used.iter().any(|(known, _, _)| known == name) {
            used.push((name.to_string(), text.to_string(), origin));
        }
        rest = &after[end + 1..];
    }
    out.push_str(rest);
    if out.len() > WORD_BYTES_MAX {
        return Err(format!("a value is longer than {WORD_BYTES_MAX} bytes"));
    }
    Ok(out)
}

/// A name of letters, digits, `_`, `.` and `-`.
#[must_use]
pub fn valid_variable_name(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= VARIABLE_NAME_BYTES_MAX
        && name
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '.' | '-'))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn words_split_at_white_space_and_quotes_group() {
        assert_eq!(
            split(r#"-T "/a b/temp" -pf  x.pf -n 'q r' "" "#).unwrap(),
            ["-T", "/a b/temp", "-pf", "x.pf", "-n", "q r", ""]
        );
        assert_eq!(split("a\"b c\"d").unwrap(), ["ab cd"]);
        assert!(split("").unwrap().is_empty());
        assert!(split("-T \"open").unwrap_err().contains("quote"));
        let many = "a ".repeat(WORDS_MAX + 1);
        assert!(split(&many).unwrap_err().contains("words"));
        assert!(split(&"x".repeat(WORD_BYTES_MAX + 1)).is_err());
    }

    #[test]
    fn variables_expand_once_and_unknown_ones_fail() {
        let launch = BTreeMap::from([("DLC".to_string(), "/dlc".to_string())]);
        let variables = Variables {
            instance: "/inst",
            launch: &launch,
        };
        let mut used = Vec::new();
        let text = expand(
            "${catalina.base}/x:${DLC}/${CATALINA_BASE}",
            &variables,
            Place::Propath,
            &mut used,
        )
        .unwrap();
        assert_eq!(text, "/inst/x:/dlc//inst");
        assert_eq!(used.len(), 3);
        let error = expand("${WRKDIR}/x", &variables, Place::Word, &mut used).unwrap_err();
        assert!(error.contains("WRKDIR"), "{error}");
        assert!(expand("${open", &variables, Place::Word, &mut used).is_err());
        assert!(expand("${a b}", &variables, Place::Word, &mut used).is_err());
        assert_eq!(
            expand("$HOME $x", &variables, Place::Word, &mut used).unwrap(),
            "$HOME $x"
        );
    }

    #[test]
    fn a_replacement_is_not_scanned_again() {
        let launch = BTreeMap::from([("A".to_string(), "${B}".to_string())]);
        let variables = Variables {
            instance: "/inst",
            launch: &launch,
        };
        let text = expand("${A}", &variables, Place::Word, &mut Vec::new()).unwrap();
        assert_eq!(text, "${B}");
    }

    #[test]
    fn a_registry_reference_is_not_understood() {
        let variables = Variables {
            instance: "/inst",
            launch: &BTreeMap::new(),
        };
        let error = expand(
            "@{Startup\\DLC}/tty",
            &variables,
            Place::Propath,
            &mut Vec::new(),
        )
        .unwrap_err();
        assert!(error.contains("@{"), "{error}");
    }

    #[test]
    fn a_value_that_split_and_replace_would_read_differently_is_refused() {
        let launch = BTreeMap::from([
            ("LIST".to_string(), "/a,/b".to_string()),
            ("SPACED".to_string(), "/a b".to_string()),
            ("QUOTED".to_string(), "x\"y".to_string()),
        ]);
        let variables = Variables {
            instance: "/inst",
            launch: &launch,
        };
        let run = |text: &str, place| expand(text, &variables, place, &mut Vec::new());
        assert!(
            run("${LIST}/x", Place::Propath)
                .unwrap_err()
                .contains("comma")
        );
        assert!(run("${LIST}/x", Place::Word).is_ok());
        assert!(
            run("${SPACED}/x", Place::Word)
                .unwrap_err()
                .contains("white space")
        );
        assert!(run("${QUOTED}", Place::Word).unwrap_err().contains("quote"));
        assert_eq!(run("${SPACED}/x", Place::Propath).unwrap(), "/a b/x");
    }
}
