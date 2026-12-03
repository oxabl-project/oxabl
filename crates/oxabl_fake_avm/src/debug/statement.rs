//! What one statement of the fake's model of ABL does. It reads only the forms the tests use:
//! `RUN`, `NEW`, a method call, `SUPER`, `APPLY`, `ON ... RUN`, `MESSAGE`, `PAUSE`, `FAKE-BLOCK`,
//! `QUIT`, `CREATE table`, `ASSIGN` and `target = expression`.

use std::time::Duration;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgMode {
    Input,
    Output,
    InputOutput,
}

/// An argument of a call.
#[derive(Debug, Clone, PartialEq)]
pub struct Arg {
    pub mode: ArgMode,
    pub expr: String,
}

/// `RUN name [IN handle]` or `RUN file.p [PERSISTENT SET handle]`.
#[derive(Debug, Clone, PartialEq)]
pub struct Run {
    pub name: String,
    pub handle: Option<String>,
    pub persistent_set: Option<String>,
    pub args: Vec<Arg>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Effect {
    None,
    Run(Run),
    /// `NEW Class(...)`, with the variable that it is assigned to.
    New {
        class: String,
        variable: Option<String>,
        args: Vec<Arg>,
    },
    /// `variable:Method(...)`.
    Method {
        variable: String,
        name: String,
        args: Vec<Arg>,
    },
    Super {
        args: Vec<Arg>,
    },
    /// `target = expression`. `ASSIGN` with several pairs is several of these.
    Assign(Vec<(String, String)>),
    /// `CREATE table`: a new current record.
    Create {
        table: String,
    },
    /// `CREATE QUERY handle`.
    CreateQuery {
        variable: String,
    },
    /// `handle = BUFFER table:HANDLE`.
    BufferHandle {
        variable: String,
        table: String,
    },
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
        "CREATE" if words.len() == 3 && words[1].eq_ignore_ascii_case("QUERY") => {
            Effect::CreateQuery {
                variable: words[2].to_string(),
            }
        }
        "CREATE" if words.len() == 2 => Effect::Create {
            table: words[1].to_string(),
        },
        "ASSIGN" => Effect::Assign(assignments(&tokens(
            text.trim_end_matches('.')
                .trim_start_matches(|c: char| !c.is_whitespace()),
        ))),
        _ if first.to_ascii_uppercase().starts_with("SUPER(") => Effect::Super {
            args: call_args(text),
        },
        _ => parse_expression(&words, text),
    }
}

// Splits at blanks outside quotes.
pub(super) fn tokens(text: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut current = String::new();
    let mut quote: Option<char> = None;
    for character in text.chars() {
        match (quote, character) {
            (Some(open), c) if c == open => {
                quote = None;
                current.push(c);
            }
            (None, '"' | '\'') => {
                quote = Some(character);
                current.push(character);
            }
            (None, c) if c.is_whitespace() => {
                if !current.is_empty() {
                    out.push(std::mem::take(&mut current));
                }
            }
            (_, c) => current.push(c),
        }
    }
    if !current.is_empty() {
        out.push(current);
    }
    out
}

// `a = 1 b = x + 2`: a pair starts at a token that is followed by `=`.
fn assignments(tokens: &[String]) -> Vec<(String, String)> {
    let mut pairs = Vec::new();
    let mut at = 0;
    while at + 1 < tokens.len() {
        if tokens[at + 1] != "=" {
            at += 1;
            continue;
        }
        let mut end = at + 2;
        while end < tokens.len() && tokens.get(end + 1).is_none_or(|next| next != "=") {
            end += 1;
        }
        pairs.push((tokens[at].clone(), tokens[at + 2..end].join(" ")));
        at = end;
    }
    pairs
}

// The arguments between the first `(` outside quotes and its `)`.
fn call_args(text: &str) -> Vec<Arg> {
    let mut depth = 0_u32;
    let mut quote: Option<char> = None;
    let mut parts: Vec<String> = Vec::new();
    let mut current = String::new();
    let mut inside = false;
    for character in text.chars() {
        match (quote, character) {
            (Some(open), c) if c == open => {
                quote = None;
                current.push(c);
            }
            (Some(_), c) => current.push(c),
            (None, '"' | '\'') if inside => {
                quote = Some(character);
                current.push(character);
            }
            (None, '(') => {
                depth += 1;
                if inside {
                    current.push('(');
                }
                inside = true;
            }
            (None, ')') if inside => {
                depth -= 1;
                if depth == 0 {
                    parts.push(std::mem::take(&mut current));
                    break;
                }
                current.push(')');
            }
            (None, ',') if inside && depth == 1 => parts.push(std::mem::take(&mut current)),
            (None, c) if inside => current.push(c),
            _ => {}
        }
    }
    parts
        .into_iter()
        .filter(|part| !part.trim().is_empty())
        .map(|part| arg_of(part.trim()))
        .collect()
}

fn arg_of(text: &str) -> Arg {
    let upper = text.to_ascii_uppercase();
    for (prefix, mode) in [
        ("INPUT-OUTPUT ", ArgMode::InputOutput),
        ("OUTPUT ", ArgMode::Output),
        ("INPUT ", ArgMode::Input),
    ] {
        if upper.starts_with(prefix) {
            return Arg {
                mode,
                expr: text[prefix.len()..].trim().to_string(),
            };
        }
    }
    Arg {
        mode: ArgMode::Input,
        expr: text.to_string(),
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
    Effect::Run(Run {
        name: name_of(name),
        handle: word_after(words, "IN").map(str::to_string),
        persistent_set,
        args: call_args(&words.join(" ")),
    })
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

// `x = NEW Child("a")`, `NEW Child("a")`, `y = oKid:Greet("b")`, `oKid:Twice(4)`, `x = y + 1`.
fn parse_expression(words: &[&str], text: &str) -> Effect {
    let variable = match words.get(1) {
        Some(sign) if *sign == "=" => words.first().map(|word| (*word).to_string()),
        _ => None,
    };
    if let (Some(variable), Some(table)) = (
        &variable,
        words
            .get(3)
            .and_then(|word| word.strip_suffix(":HANDLE"))
            .filter(|_| {
                words
                    .get(2)
                    .is_some_and(|word| word.eq_ignore_ascii_case("BUFFER"))
            }),
    ) {
        return Effect::BufferHandle {
            variable: variable.clone(),
            table: table.to_string(),
        };
    }
    if let Some(class) = word_after(words, "NEW") {
        return Effect::New {
            class: name_of(class),
            variable,
            args: call_args(text),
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
                args: call_args(text),
            };
        }
    }
    if variable.is_some() {
        return Effect::Assign(assignments(&tokens(text.trim_end_matches('.'))));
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

    fn input(expr: &str) -> Arg {
        Arg {
            mode: ArgMode::Input,
            expr: expr.to_string(),
        }
    }

    #[test]
    fn run_forms() {
        assert_eq!(
            parse("RUN sub1 (INPUT 1, OUTPUT iOut)."),
            Effect::Run(Run {
                name: "sub1".into(),
                handle: None,
                persistent_set: None,
                args: vec![
                    input("1"),
                    Arg {
                        mode: ArgMode::Output,
                        expr: "iOut".into()
                    }
                ],
            })
        );
        assert_eq!(
            parse("RUN pers.p PERSISTENT SET hPers."),
            Effect::Run(Run {
                name: "pers.p".into(),
                handle: None,
                persistent_set: Some("hPers".into()),
                args: Vec::new(),
            })
        );
        assert_eq!(
            parse("RUN persDouble IN hPers (INPUT 21)."),
            Effect::Run(Run {
                name: "persDouble".into(),
                handle: Some("hPers".into()),
                persistent_set: None,
                args: vec![input("21")],
            })
        );
    }

    #[test]
    fn object_forms() {
        assert_eq!(
            parse("oKid = NEW Child(\"kid\")."),
            Effect::New {
                class: "Child".into(),
                variable: Some("oKid".into()),
                args: vec![input("\"kid\"")],
            }
        );
        assert_eq!(
            parse("cRes = oKid:Greet(\"bob, x\")."),
            Effect::Method {
                variable: "oKid".into(),
                name: "Greet".into(),
                args: vec![input("\"bob, x\"")],
            }
        );
        assert_eq!(
            parse("SUPER(pName)."),
            Effect::Super {
                args: vec![input("pName")]
            }
        );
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
    fn data_forms() {
        assert_eq!(
            parse("iCount = iCount + 1."),
            Effect::Assign(vec![("iCount".into(), "iCount + 1".into())])
        );
        assert_eq!(
            parse("ASSIGN ttOrder.ordNum = 1 ttOrder.ordName = \"a b\" ttOrder.ordAmt = 10.5."),
            Effect::Assign(vec![
                ("ttOrder.ordNum".into(), "1".into()),
                ("ttOrder.ordName".into(), "\"a b\"".into()),
                ("ttOrder.ordAmt".into(), "10.5".into()),
            ])
        );
        assert_eq!(
            parse("CREATE ttOrder."),
            Effect::Create {
                table: "ttOrder".into()
            }
        );
        assert_eq!(parse("CREATE BUTTON hBtn NO-ERROR."), Effect::None);
    }

    #[test]
    fn plain_statements() {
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
