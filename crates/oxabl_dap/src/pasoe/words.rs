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

/// Replaces each `${NAME}` of `value` in one pass: a replacement is never scanned again. `used`
/// gets each name and value that was replaced.
///
/// # Errors
///
/// The text that names a variable that is not known, a reference that is not closed or not a
/// name, or a limit.
pub fn expand(
    value: &str,
    variables: &Variables<'_>,
    used: &mut Vec<(String, String, Origin)>,
) -> Result<String, String> {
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
            &mut used,
        )
        .unwrap();
        assert_eq!(text, "/inst/x:/dlc//inst");
        assert_eq!(used.len(), 3);
        let error = expand("${WRKDIR}/x", &variables, &mut used).unwrap_err();
        assert!(error.contains("WRKDIR"), "{error}");
        assert!(expand("${open", &variables, &mut used).is_err());
        assert!(expand("${a b}", &variables, &mut used).is_err());
        assert_eq!(
            expand("$HOME $x", &variables, &mut used).unwrap(),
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
        assert_eq!(expand("${A}", &variables, &mut Vec::new()).unwrap(), "${B}");
    }
}
