//! What the rules of the breakpoints decide at a stop: a condition, a hit count, a log message
//! (`docs/design/debugger.md`, "Conditions, hit counts and log messages").
//!
//! The AVM stops at every breakpoint it has. The adapter decides here whether the editor sees
//! the stop, and runs the program on when it does not. Nothing here runs program code: the values
//! come from `vars::FrameScope`.

use oxabl_debug::SessionError;

use crate::book::StopAt;
use crate::rules::{self, Scope, Val};
use crate::session::Session;
use crate::vars::FrameScope;

/// What the breakpoints at a stop come to.
#[derive(Debug, Default)]
pub struct Decided {
    /// The editor sees the stop.
    pub show: bool,
    /// Log messages, with the file of the editor and the line that the editor asked for.
    pub logs: Vec<(String, u32, String)>,
    /// Things that were not read, for the debug console.
    pub notes: Vec<String>,
    /// A question that ended the session.
    pub failure: Option<SessionError>,
}

// A scope for rules that read nothing.
struct NoReads;

impl Scope for NoReads {
    fn read(&mut self, reference: &rules::Reference) -> Result<Val, String> {
        Err(format!("{reference} cannot be read"))
    }
}

/// Decides the stop at the breakpoints `at`. A breakpoint with no rule, or whose place the AVM
/// did not confirm, shows the stop: it is the cause as far as anyone knows.
pub fn decide(session: &mut Session, at: &[StopAt]) -> Decided {
    let mut decided = Decided::default();
    let ruled: Vec<(&StopAt, &rules::Rule)> = at
        .iter()
        .filter(|entry| entry.certain)
        .filter_map(|entry| entry.rule.as_ref().map(|rule| (entry, rule)))
        .collect();
    decided.show = at
        .iter()
        .any(|entry| !entry.certain || entry.rule.is_none());
    for entry in at
        .iter()
        .filter(|entry| !entry.certain && entry.rule.is_some())
    {
        decided.notes.push(format!(
            "The breakpoint at line {} of {} has a condition, a hit count or a log message, and the AVM did not say where it stops: the program stops and the rule is not applied.",
            entry.key.1, entry.key.0
        ));
    }
    if ruled.is_empty() {
        return decided;
    }
    let reads = ruled.iter().any(|(_, rule)| rule.reads());
    let Session { client, book, .. } = session;
    if reads {
        let mut scope = FrameScope::open(client);
        for (entry, rule) in ruled {
            let verdict = rules::decide(rule, book.hits_of(&entry.key), &mut scope);
            take(&mut decided, entry, verdict);
        }
        decided.failure = scope.failure.take();
    } else {
        for (entry, rule) in ruled {
            let verdict = rules::decide(rule, book.hits_of(&entry.key), &mut NoReads);
            take(&mut decided, entry, verdict);
        }
    }
    decided
}

fn take(decided: &mut Decided, entry: &StopAt, verdict: rules::Verdict) {
    decided.show |= verdict.stop;
    decided.notes.extend(verdict.notes);
    if let Some(text) = verdict.log {
        decided.logs.push((entry.key.0.clone(), entry.key.1, text));
    }
}
