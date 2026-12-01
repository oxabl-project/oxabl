//! What one statement of the fake's model of ABL does. It reads only the forms the stepping tests
//! use: `RUN`, `NEW`, a method call, `SUPER`, `APPLY`, `ON ... RUN`, `MESSAGE`, `PAUSE`, `FAKE-BLOCK`, `QUIT`.

use std::time::Duration;

#[derive(Debug, Clone, PartialEq)]
pub enum Effect {
    None,
    /// `RUN name [IN handle]` or `RUN file.p [PERSISTENT SET handle]`.
    Run {
        name: String,
        handle: Option<String>,
        persistent_set: Option<String>,
    },
    /// `NEW Class(...)`, with the variable that it is assigned to.
    New {
        class: String,
        variable: Option<String>,
    },
    /// `variable:Method(...)`.
    Method {
        variable: String,
        name: String,
    },
    Super,
    Apply {
        event: String,
    },
    /// `ON event OF widget PERSISTENT RUN procedure ...`: it sets the trigger and calls nothing.
    OnTrigger {
        event: String,
        procedure: String,
    },
    Message(String),
    Pause(Duration),
    /// `FAKE-BLOCK seconds`: a long statement that the AVM does not read commands in, as it does
    /// not in a long query. Not ABL.
    Block(Duration),
    Quit,
}

const PAUSE_SECONDS_MAX: f64 = 3600.0;

/// The words of a statement, with a trailing period and the brackets of a name taken off.
fn words(text: &str) -> Vec<&str> {
    text.trim_end_matches('.').split_whitespace().collect()
}

fn word_after<'a>(words: &[&'a str], keyword: &str) -> Option<&'a str> {
    let at = words
        .iter()
        .position(|word| word.eq_ignore_ascii_case(keyword))?;
    words.get(at + 1).copied()
}

fn name_of(word: &str) -> String {
    word.split('(').next().unwrap_or("").to_string()
}

#[must_use]
pub fn parse(text: &str) -> Effect {
    let words = words(text);
    let Some(first) = words.first() else {
        return Effect::None;
    };
    match first.to_ascii_uppercase().as_str() {
        "RUN" => parse_run(&words),
        "MESSAGE" => Effect::Message(message_text(text)),
        "PAUSE" => parse_pause(&words),
        "FAKE-BLOCK" => match parse_pause(&words) {
            Effect::Pause(time) => Effect::Block(time),
            other => other,
        },
        "QUIT" => Effect::Quit,
        "APPLY" => parse_apply(&words),
        "ON" => parse_on(&words),
        _ if first.to_ascii_uppercase().starts_with("SUPER(") => Effect::Super,
        _ => parse_expression(&words),
    }
}

fn parse_run(words: &[&str]) -> Effect {
    let Some(name) = words.get(1) else {
        return Effect::None;
    };
    let persistent_set = match words
        .iter()
        .any(|word| word.eq_ignore_ascii_case("PERSISTENT"))
    {
        true => word_after(words, "SET").map(str::to_string),
        false => None,
    };
    Effect::Run {
        name: name_of(name),
        handle: word_after(words, "IN").map(str::to_string),
        persistent_set,
    }
}

fn parse_pause(words: &[&str]) -> Effect {
    let seconds: f64 = words
        .get(1)
        .and_then(|word| word.parse().ok())
        .unwrap_or(0.0);
    if seconds.is_finite() && seconds > 0.0 {
        Effect::Pause(Duration::from_secs_f64(seconds.min(PAUSE_SECONDS_MAX)))
    } else {
        Effect::None
    }
}

// `APPLY "CHOOSE" TO hBtn`: the event name is the text in the quotes.
fn parse_apply(words: &[&str]) -> Effect {
    match words.get(1) {
        Some(word) => Effect::Apply {
            event: word.trim_matches('"').to_string(),
        },
        None => Effect::None,
    }
}

// `ON CHOOSE OF hBtn PERSISTENT RUN onChoose IN THIS-PROCEDURE`.
fn parse_on(words: &[&str]) -> Effect {
    match (words.get(1), word_after(words, "RUN")) {
        (Some(event), Some(procedure)) => Effect::OnTrigger {
            event: (*event).to_string(),
            procedure: name_of(procedure),
        },
        _ => Effect::None,
    }
}

// `x = NEW Child("a")`, `NEW Child("a")`, `y = oKid:Greet("b")`, `oKid:Twice(4)`.
fn parse_expression(words: &[&str]) -> Effect {
    let variable = match words.get(1) {
        Some(sign) if *sign == "=" => words.first().map(|word| (*word).to_string()),
        _ => None,
    };
    if let Some(class) = word_after(words, "NEW") {
        return Effect::New {
            class: name_of(class),
            variable,
        };
    }
    for word in words {
        if let Some((receiver, member)) = word.split_once(':')
            && member.contains('(')
            && !receiver.is_empty()
            && !receiver.starts_with('"')
        {
            return Effect::Method {
                variable: receiver.to_string(),
                name: name_of(member),
            };
        }
    }
    Effect::None
}

// The words of a `MESSAGE` with their quotes taken off.
fn message_text(text: &str) -> String {
    let body = text
        .trim_start_matches(|c: char| c.is_ascii_alphabetic())
        .trim_end_matches('.');
    body.split_whitespace()
        .map(|word| word.trim_matches('"'))
        .collect::<Vec<&str>>()
        .join(" ")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn run_forms() {
        assert_eq!(
            parse("RUN sub1 (INPUT 1)."),
            Effect::Run {
                name: "sub1".into(),
                handle: None,
                persistent_set: None
            }
        );
        assert_eq!(
            parse("RUN pers.p PERSISTENT SET hPers."),
            Effect::Run {
                name: "pers.p".into(),
                handle: None,
                persistent_set: Some("hPers".into())
            }
        );
        assert_eq!(
            parse("RUN persDouble IN hPers (INPUT 21)."),
            Effect::Run {
                name: "persDouble".into(),
                handle: Some("hPers".into()),
                persistent_set: None
            }
        );
    }

    #[test]
    fn object_forms() {
        assert_eq!(
            parse("oKid = NEW Child(\"kid\")."),
            Effect::New {
                class: "Child".into(),
                variable: Some("oKid".into())
            }
        );
        assert_eq!(
            parse("cRes = oKid:Greet(\"bob\")."),
            Effect::Method {
                variable: "oKid".into(),
                name: "Greet".into()
            }
        );
        assert_eq!(parse("SUPER(pName)."), Effect::Super);
    }

    #[test]
    fn trigger_forms() {
        assert_eq!(
            parse("ON CHOOSE OF hBtn PERSISTENT RUN onChoose IN THIS-PROCEDURE."),
            Effect::OnTrigger {
                event: "CHOOSE".into(),
                procedure: "onChoose".into()
            }
        );
        assert_eq!(
            parse("APPLY \"CHOOSE\" TO hBtn."),
            Effect::Apply {
                event: "CHOOSE".into()
            }
        );
    }

    #[test]
    fn plain_statements() {
        assert_eq!(parse("iCount = iCount + 1."), Effect::None);
        assert_eq!(parse("MESSAGE \"a b\" 3."), Effect::Message("a b 3".into()));
        assert_eq!(
            parse("PAUSE 0.5."),
            Effect::Pause(Duration::from_millis(500))
        );
        assert_eq!(parse("QUIT."), Effect::Quit);
        assert_eq!(
            parse("FAKE-BLOCK 2."),
            Effect::Block(Duration::from_secs(2))
        );
    }
}
