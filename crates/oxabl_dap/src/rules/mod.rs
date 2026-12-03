//! Conditions, hit counts and log messages of breakpoints (`docs/design/debugger.md`,
//! "Conditions, hit counts and log messages").
//!
//! **A condition, a hit count or a log message never runs program code.** The adapter parses the
//! text itself, in a small language (`expr`), and never passes it to the AVM. It evaluates the
//! text from values that it reads with questions that run no code (`vars::condition`). The
//! breakpoint is an ordinary breakpoint in the AVM; each stop on it is decided here.

mod eval;
mod expr;

use std::fmt::Write as _;

pub use eval::Scope;
use expr::Expr;
pub use expr::{Num, Reference, Val};

/// The longest hit condition text.
const HIT_CHARS_MAX: usize = 32;
/// The longest log message text, and the most expressions in it.
pub const MESSAGE_CHARS_MAX: usize = 512;
const MESSAGE_EXPRESSIONS_MAX: usize = 8;
/// The most characters of one value in a log message. A frame can hold much longer text.
const VALUE_CHARS_MAX: usize = 1000;

/// `= n`, `>= n` or `% n`: when a breakpoint that has been reached `hits` times stops.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HitCondition {
    /// The n-th hit only.
    Equals(u64),
    /// The n-th hit and every later one.
    AtLeast(u64),
    /// Every n-th hit.
    Every(u64),
}

impl HitCondition {
    /// # Errors
    ///
    /// The text that says what is accepted.
    pub fn parse(text: &str) -> Result<HitCondition, String> {
        let text = text.trim();
        let usage = "write a hit count as `= n`, `>= n` or `% n`, with n a whole number from 1";
        if text.chars().count() > HIT_CHARS_MAX {
            return Err(format!(
                "the hit count is longer than {HIT_CHARS_MAX} characters"
            ));
        }
        let (make, rest): (fn(u64) -> HitCondition, &str) =
            if let Some(rest) = text.strip_prefix(">=") {
                (HitCondition::AtLeast, rest)
            } else if let Some(rest) = text.strip_prefix("==") {
                (HitCondition::Equals, rest)
            } else if let Some(rest) = text.strip_prefix('=') {
                (HitCondition::Equals, rest)
            } else if let Some(rest) = text.strip_prefix('%') {
                (HitCondition::Every, rest)
            } else {
                return Err(format!("{text:?} has no operator: {usage}"));
            };
        let digits = rest.trim();
        if digits.is_empty() || !digits.bytes().all(|byte| byte.is_ascii_digit()) {
            return Err(format!("{text:?} is not a hit count: {usage}"));
        }
        match digits.parse::<u64>() {
            Ok(count) if count >= 1 => Ok(make(count)),
            _ => Err(format!("{text:?} is not a hit count: {usage}")),
        }
    }

    /// Whether a breakpoint that has been reached `hits` times (this time included) stops.
    #[must_use]
    pub fn holds(self, hits: u64) -> bool {
        match self {
            HitCondition::Equals(count) => hits == count,
            HitCondition::AtLeast(count) => hits >= count,
            HitCondition::Every(count) => hits.is_multiple_of(count),
        }
    }
}

/// A part of a log message.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Part {
    Text(String),
    Value(String, Expr),
}

fn parse_message(text: &str) -> Result<Vec<Part>, String> {
    if text.chars().count() > MESSAGE_CHARS_MAX {
        return Err(format!(
            "the message is longer than {MESSAGE_CHARS_MAX} characters"
        ));
    }
    let mut parts = Vec::new();
    let mut plain = String::new();
    let mut chars = text.chars();
    while let Some(character) = chars.next() {
        match character {
            '\\' => match chars.next() {
                Some(escaped @ ('{' | '}' | '\\')) => plain.push(escaped),
                _ => return Err("a backslash is followed by {, } or another backslash".to_string()),
            },
            '{' => {
                let mut inner = String::new();
                let mut quote: Option<char> = None;
                loop {
                    let Some(next) = chars.next() else {
                        return Err("a { is not closed with }".to_string());
                    };
                    match (quote, next) {
                        (None, '}') => break,
                        (None, '"' | '\'') => quote = Some(next),
                        (Some(open), c) if c == open => quote = None,
                        // `~"` in a string is a quote that is part of it: it ends nothing.
                        (Some(_), '~') => {
                            inner.push(next);
                            let Some(escaped) = chars.next() else {
                                return Err("a { is not closed with }".to_string());
                            };
                            inner.push(escaped);
                            continue;
                        }
                        _ => {}
                    }
                    inner.push(next);
                }
                if parts
                    .iter()
                    .filter(|part| matches!(part, Part::Value(..)))
                    .count()
                    >= MESSAGE_EXPRESSIONS_MAX
                {
                    return Err(format!(
                        "more than {MESSAGE_EXPRESSIONS_MAX} expressions in {{}}"
                    ));
                }
                if !plain.is_empty() {
                    parts.push(Part::Text(std::mem::take(&mut plain)));
                }
                let expr = expr::parse(&inner).map_err(|why| format!("{{{inner}}}: {why}"))?;
                parts.push(Part::Value(inner, expr));
            }
            '}' => return Err("a } with no { before it: write \\} for the character".to_string()),
            other => plain.push(other),
        }
    }
    if !plain.is_empty() {
        parts.push(Part::Text(plain));
    }
    Ok(parts)
}

/// What the editor asked for on one breakpoint, checked.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Rule {
    condition: Option<(String, Expr)>,
    hit: Option<(String, HitCondition)>,
    log: Option<(String, Vec<Part>)>,
}

fn present(text: Option<&str>) -> Option<&str> {
    text.map(str::trim).filter(|text| !text.is_empty())
}

impl Rule {
    /// Reads the three texts of a `SourceBreakpoint`. `None` when there is none of them.
    ///
    /// # Errors
    ///
    /// The text that says which of the three is not read, and why.
    pub fn parse(
        condition: Option<&str>,
        hit: Option<&str>,
        log: Option<&str>,
    ) -> Result<Option<Rule>, String> {
        let condition = match present(condition) {
            Some(text) => {
                let tree =
                    expr::parse(text).map_err(|why| format!("The condition {text:?}: {why}."))?;
                if let Some(why) = expr::not_logical(&tree) {
                    return Err(format!("The condition {text:?}: {why}."));
                }
                Some((text.to_string(), tree))
            }
            None => None,
        };
        let hit = match present(hit) {
            Some(text) => Some((
                text.to_string(),
                HitCondition::parse(text).map_err(|why| format!("The hit count: {why}."))?,
            )),
            None => None,
        };
        let log = match present(log) {
            Some(text) => Some((
                text.to_string(),
                parse_message(text).map_err(|why| format!("The log message: {why}."))?,
            )),
            None => None,
        };
        if condition.is_none() && hit.is_none() && log.is_none() {
            return Ok(None);
        }
        Ok(Some(Rule {
            condition,
            hit,
            log,
        }))
    }

    /// Whether a decision reads a value of the program.
    #[must_use]
    pub fn reads(&self) -> bool {
        let condition = self
            .condition
            .as_ref()
            .is_some_and(|(_, tree)| tree.reads());
        let log = self.log.as_ref().is_some_and(|(_, parts)| {
            parts
                .iter()
                .any(|part| matches!(part, Part::Value(_, tree) if tree.reads()))
        });
        condition || log
    }

    /// Whether the breakpoint never stops the program: it logs.
    #[must_use]
    pub fn is_logpoint(&self) -> bool {
        self.log.is_some()
    }
}

/// What a stop on a breakpoint of a `Rule` comes to.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Verdict {
    /// Show the stop to the editor.
    pub stop: bool,
    /// What a logpoint writes.
    pub log: Option<String>,
    /// Why something was not read. The stop is shown when a condition cannot be read.
    pub notes: Vec<String>,
}

/// Decides a stop on a breakpoint: the condition first, then the hit count (which counts only
/// the stops that the condition passed), then the log message. A condition that cannot be read
/// stops the program, because it is not known to be false, unless the breakpoint is a logpoint,
/// which never stops.
pub fn decide(rule: &Rule, hits: &mut u64, scope: &mut dyn Scope) -> Verdict {
    let mut verdict = Verdict::default();
    let logs = rule.is_logpoint();
    if let Some((text, tree)) = &rule.condition {
        match eval::holds(tree, scope) {
            Ok(true) => {}
            Ok(false) => return verdict,
            Err(why) => {
                let action = if logs {
                    "the message is not written"
                } else {
                    "the program stops"
                };
                verdict.notes.push(format!(
                    "The condition {text:?} was not evaluated: {why}; {action}."
                ));
                verdict.stop = !logs;
                if logs {
                    return verdict;
                }
                // Counted as a hit: it is not known to be false.
                *hits = hits.saturating_add(1);
                return verdict;
            }
        }
    }
    *hits = hits.saturating_add(1);
    if let Some((_, hit)) = &rule.hit {
        if !hit.holds(*hits) {
            return verdict;
        }
    }
    match &rule.log {
        Some((_, parts)) => verdict.log = Some(render(parts, scope, &mut verdict.notes)),
        None => verdict.stop = true,
    }
    verdict
}

fn render(parts: &[Part], scope: &mut dyn Scope, notes: &mut Vec<String>) -> String {
    let mut text = String::new();
    for part in parts {
        match part {
            Part::Text(plain) => text.push_str(plain),
            Part::Value(source, tree) => match eval::value(tree, scope) {
                Ok(Val::Num(number)) => write_shown(&mut text, &number),
                Ok(Val::Text(shown)) => write_text(&mut text, &shown),
                Ok(Val::Logical(truth)) => text.push_str(if truth { "yes" } else { "no" }),
                Ok(Val::Unknown) => text.push('?'),
                Err(why) => {
                    text.push_str("<not read>");
                    notes.push(format!("{{{source}}} was not read: {why}."));
                }
            },
        }
    }
    text
}

// A value of the program is data, not a part of the message: it is cut, and a control character
// (a line feed, an escape sequence of a terminal) is written as an escape that shows it.
fn write_text(text: &mut String, value: &str) {
    for (index, character) in value.chars().enumerate() {
        if index >= VALUE_CHARS_MAX {
            text.push_str("...(cut)");
            return;
        }
        match character {
            '\n' => text.push_str("\\n"),
            '\r' => text.push_str("\\r"),
            '\t' => text.push_str("\\t"),
            control if control.is_control() => {
                // A write to a `String` cannot fail.
                if write!(text, "\\u{{{:04x}}}", u32::from(control)).is_err() {
                    text.push('?');
                }
            }
            other => text.push(other),
        }
    }
}

fn write_shown(text: &mut String, number: &Num) {
    // A write to a `String` cannot fail.
    if write!(text, "{number}").is_err() {
        text.push('?');
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::*;

    #[derive(Default)]
    struct Values {
        known: HashMap<String, Val>,
        reads: u32,
    }

    impl Scope for Values {
        fn read(&mut self, reference: &Reference) -> Result<Val, String> {
            self.reads += 1;
            self.known
                .get(&reference.to_string().to_ascii_lowercase())
                .cloned()
                .ok_or_else(|| format!("{reference} cannot be read"))
        }
    }

    fn values(count: &str, tag: &str) -> Values {
        let mut values = Values::default();
        values
            .known
            .insert("icount".into(), Val::Num(Num::parse(count).unwrap()));
        values.known.insert("ctag".into(), Val::Text(tag.into()));
        values
    }

    fn rule(condition: Option<&str>, hit: Option<&str>, log: Option<&str>) -> Rule {
        Rule::parse(condition, hit, log).unwrap().unwrap()
    }

    #[test]
    fn a_hit_condition_has_an_operator_and_a_number() {
        assert_eq!(HitCondition::parse("= 3"), Ok(HitCondition::Equals(3)));
        assert_eq!(HitCondition::parse("==3"), Ok(HitCondition::Equals(3)));
        assert_eq!(
            HitCondition::parse(" >= 10 "),
            Ok(HitCondition::AtLeast(10))
        );
        assert_eq!(HitCondition::parse("% 5"), Ok(HitCondition::Every(5)));
        for bad in [
            "",
            "3",
            "> 3",
            "<= 3",
            "= 0",
            "% 0",
            "= -1",
            "= 1.5",
            "= x",
            "= 3 4",
            ">=",
            "=99999999999999999999999",
        ] {
            assert!(HitCondition::parse(bad).is_err(), "{bad:?}");
        }
    }

    #[test]
    fn a_hit_condition_says_which_hits_stop() {
        let hits = |condition: HitCondition| -> Vec<u64> {
            (1..=10).filter(|&n| condition.holds(n)).collect()
        };
        assert_eq!(hits(HitCondition::Equals(3)), [3]);
        assert_eq!(hits(HitCondition::AtLeast(8)), [8, 9, 10]);
        assert_eq!(hits(HitCondition::Every(4)), [4, 8]);
    }

    #[test]
    fn a_condition_that_fails_never_counts_and_one_that_holds_does() {
        let rule = rule(Some("iCount > 1"), Some(">= 2"), None);
        let mut hits = 0;
        let mut stops = Vec::new();
        for count in ["1", "2", "3", "0", "4"] {
            let mut scope = values(count, "a");
            stops.push(decide(&rule, &mut hits, &mut scope).stop);
        }
        // `2` is hit 1, `3` is hit 2, `0` is no hit, `4` is hit 3.
        assert_eq!(stops, [false, false, true, false, true]);
        assert_eq!(hits, 3);
    }

    #[test]
    fn a_condition_that_cannot_be_read_stops_and_says_why() {
        let rule = rule(Some("nothing = 1"), None, None);
        let mut hits = 0;
        let verdict = decide(&rule, &mut hits, &mut values("1", "a"));
        assert!(verdict.stop);
        assert_eq!(hits, 1);
        assert!(verdict.notes[0].contains("nothing"), "{:?}", verdict.notes);
        assert!(verdict.notes[0].contains("the program stops"));
    }

    #[test]
    fn a_logpoint_never_stops_not_even_when_its_condition_cannot_be_read() {
        let rule = rule(Some("nothing = 1"), None, Some("hit"));
        let mut hits = 0;
        let verdict = decide(&rule, &mut hits, &mut values("1", "a"));
        assert!(!verdict.stop);
        assert_eq!(verdict.log, None);
        assert!(
            verdict.notes[0].contains("not written"),
            "{:?}",
            verdict.notes
        );
    }

    #[test]
    fn a_logpoint_writes_its_message_with_the_values() {
        let rule = rule(
            None,
            None,
            Some("count={iCount} tag={cTag} ok={iCount = 3} \\{raw\\}"),
        );
        let mut hits = 0;
        let verdict = decide(&rule, &mut hits, &mut values("3", "beta"));
        assert!(!verdict.stop);
        assert_eq!(
            verdict.log.as_deref(),
            Some("count=3 tag=beta ok=yes {raw}")
        );
        assert!(verdict.notes.is_empty());
    }

    #[test]
    fn a_message_with_a_value_that_cannot_be_read_says_so_and_goes_on() {
        let rule = rule(None, None, Some("a={nothing} b={iCount}"));
        let mut hits = 0;
        let verdict = decide(&rule, &mut hits, &mut values("3", "x"));
        assert_eq!(verdict.log.as_deref(), Some("a=<not read> b=3"));
        assert_eq!(verdict.notes.len(), 1);
    }

    #[test]
    fn a_logpoint_with_a_hit_count_writes_on_the_hits_that_count() {
        let rule = rule(None, Some("% 2"), Some("n={iCount}"));
        let mut hits = 0;
        let written: Vec<Option<String>> = ["1", "2", "3", "4"]
            .into_iter()
            .map(|count| decide(&rule, &mut hits, &mut values(count, "x")).log)
            .collect();
        assert_eq!(
            written,
            [None, Some("n=2".into()), None, Some("n=4".into())]
        );
    }

    #[test]
    fn a_hit_count_alone_reads_nothing() {
        let rule = rule(None, Some("= 2"), None);
        assert!(!rule.reads());
        let mut scope = values("1", "x");
        let mut hits = 0;
        assert!(!decide(&rule, &mut hits, &mut scope).stop);
        assert!(decide(&rule, &mut hits, &mut scope).stop);
        assert_eq!(scope.reads, 0);
    }

    #[test]
    fn the_texts_are_checked_when_the_breakpoint_is_set() {
        assert_eq!(Rule::parse(None, None, None), Ok(None));
        assert_eq!(Rule::parse(Some("  "), Some(""), Some(" ")), Ok(None));
        for (condition, hit, log, needle) in [
            (Some("oObj:Prop = 1"), None, None, "condition"),
            (Some("5"), None, None, "comparison"),
            (None, Some("3"), None, "hit count"),
            (None, None, Some("{iA"), "log message"),
            (None, None, Some("a } b"), "log message"),
            (None, None, Some("{f(1)}"), "log message"),
            (None, None, Some("a \\n"), "log message"),
        ] {
            let error = Rule::parse(condition, hit, log).unwrap_err();
            assert!(error.contains(needle), "{error}");
        }
        assert!(Rule::parse(None, None, Some(&"x".repeat(MESSAGE_CHARS_MAX + 1))).is_err());
        let many = "{iA}".repeat(MESSAGE_EXPRESSIONS_MAX + 1);
        assert!(Rule::parse(None, None, Some(&many)).is_err());
    }

    #[test]
    fn a_value_in_a_message_is_cut_and_its_control_characters_are_shown_as_escapes() {
        let rule = rule(None, None, Some("<{cTag}>"));
        let mut hits = 0;
        let mut scope = values("1", "a\nb\x1b[31mred\x1b[0m\tc\rd");
        let shown = decide(&rule, &mut hits, &mut scope).log.unwrap();
        assert_eq!(shown, "<a\\nb\\u{001b}[31mred\\u{001b}[0m\\tc\\rd>");
        assert!(!shown.chars().any(char::is_control));

        let long = "x".repeat(VALUE_CHARS_MAX * 40);
        let shown = decide(&rule, &mut hits, &mut values("1", &long))
            .log
            .unwrap();
        assert!(
            shown.chars().count() < VALUE_CHARS_MAX + 20,
            "{}",
            shown.len()
        );
        assert!(shown.ends_with("...(cut)>"), "{shown}");
        let exact = "y".repeat(VALUE_CHARS_MAX);
        let shown = decide(&rule, &mut hits, &mut values("1", &exact))
            .log
            .unwrap();
        assert_eq!(shown, format!("<{exact}>"));
    }

    #[test]
    fn an_error_stops_whatever_the_hit_count_says() {
        // The condition cannot be read at the first hit: it is not known to pass, so the program
        // stops, though `= 5` says that only the fifth hit does.
        let rule = rule(Some("nothing = 1"), Some("= 5"), None);
        let mut hits = 0;
        for _ in 0..3 {
            assert!(decide(&rule, &mut hits, &mut values("1", "a")).stop);
        }
        // A condition that is read and fails counts nothing, and one that holds goes by the
        // count.
        let rule = rule_of("iCount = 1", "= 2");
        let mut hits = 0;
        assert!(!decide(&rule, &mut hits, &mut values("1", "a")).stop);
        assert!(decide(&rule, &mut hits, &mut values("1", "a")).stop);
    }

    fn rule_of(condition: &str, hit: &str) -> Rule {
        Rule::parse(Some(condition), Some(hit), None)
            .unwrap()
            .unwrap()
    }

    #[test]
    fn a_quote_that_is_escaped_in_a_string_of_an_expression_does_not_end_it() {
        let rule = rule(None, None, Some("{cTag = \"a~\"b\"} {cTag = 'it~'s'}"));
        let mut hits = 0;
        let verdict = decide(&rule, &mut hits, &mut values("1", "a\"b"));
        assert_eq!(verdict.log.as_deref(), Some("yes no"));
        assert!(verdict.notes.is_empty(), "{:?}", verdict.notes);
    }

    #[test]
    fn a_brace_in_a_string_of_an_expression_does_not_end_it() {
        let rule = rule(None, None, Some("{cTag = \"}\"}"));
        let mut hits = 0;
        let verdict = decide(&rule, &mut hits, &mut values("1", "}"));
        assert_eq!(verdict.log.as_deref(), Some("yes"));
    }
}
