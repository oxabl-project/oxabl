//! `default-lock` lint (LK001), group `strict.locks`.
//!
//! Fires on a `FIND`, a `FOR` or `PRESELECT` record phrase, a `CAN-FIND` or
//! an `OPEN QUERY` record phrase that reads a database table with no lock
//! phrase.
//!
//! # Why
//!
//! A read with no lock phrase takes `SHARE-LOCK`. Other sessions can then
//! read the record but not change it, and the lock is held until the buffer's
//! scope ends or, in a transaction, until the transaction ends. Most reads
//! only need `NO-LOCK`; a read that changes the record needs `EXCLUSIVE-LOCK`,
//! and a `SHARE-LOCK` that is upgraded later can deadlock with another session
//! that does the same. Writing the lock says which one the code means.
//!
//! A `CAN-FIND` keeps no record, so it holds no lock after it. Its
//! `SHARE-LOCK` costs a wait instead: while another session holds the record
//! with `EXCLUSIVE-LOCK`, the `CAN-FIND` waits for it. `NO-LOCK` answers
//! without the wait, but may see a change that another session has not
//! committed.
//!
//! ```abl
//! FIND FIRST Customer WHERE Customer.CustNum = 1.
//! DISPLAY Customer.Name.
//! ```
//!
//! Fixed:
//!
//! ```abl
//! FIND FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK.
//! DISPLAY Customer.Name.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic per record phrase, on the table name. The message names the
//! default, `SHARE-LOCK`. The help suggests `NO-LOCK` only when nothing changes
//! the record after the read in the buffer's scope; when a change may follow
//! (later in the text, or anywhere in a loop of the scope that holds the
//! read), it suggests `EXCLUSIVE-LOCK`. When a call may change the record (the
//! buffer is passed to it, or is shared), another routine of the scope changes
//! it, a statement the analysis does not read names it, or the buffer's scope
//! is not known, the help suggests no lock. For a `CAN-FIND` the message names
//! the wait and the help suggests `NO-LOCK`.
//!
//! # Fixes
//!
//! A finding has two fixes, `Add NO-LOCK` and `Add EXCLUSIVE-LOCK`, which
//! write the lock at the end of the record phrase: after its last token, and
//! before `NO-WAIT`, `NO-PREFETCH`, `NO-ERROR` and `TRANSACTION`, which belong
//! to the lock or to the statement. The preferred fix is the one that the help
//! names (`--fix` applies it); when the help names no lock, neither is
//! preferred and `--fix` applies neither. A `CAN-FIND` has only `Add NO-LOCK`,
//! as it does not take `EXCLUSIVE-LOCK`. There is no fix when the scope model
//! does not know the end of the phrase, and none for text that the
//! preprocessor wrote or that an include holds.
//!
//! Not reported:
//!
//! - a temp-table, which has no locks;
//! - a table the loaded schema does not have, or any table when no schema is
//!   loaded: the name may be a temp-table that the file does not show;
//! - a `GET`, which takes the lock its query was opened with;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget;
//! - a read of a table that a base class the index cannot read may shadow with
//!   a temp-table of the same name;
//! - a read where text the file does not show stands after the record phrase:
//!   an include the preprocessor did not find, or a `{&name}` that expanded
//!   to nothing (in an include checked alone, anywhere in the read). That text
//!   may be the lock phrase.
//!
//! The `-NL` startup option, which changes the default, is not read.
//!
//! # Include files
//!
//! A finding in an include is reported in the include when the include alone
//! shows it, else at the `{...}` site in the including file.

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, Edit, Fix, Severity};
use oxabl_scope::{FileScopes, Lock, ReadKind, RecordRead, Table, Written};
use oxabl_semantic::AnalysisContext;

use super::LK001;
use super::handle_support::warning;
use super::lock_support::{not_judged, read_form};
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "default-lock";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.locks";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A database read with no lock phrase, which takes SHARE-LOCK";

/// Entry point: analyse the file, then [`check`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check(&crate::shared::analyze_scopes(program, ctx), program, ctx)
}

/// The findings over an analysed file.
pub fn check(scopes: &FileScopes, _program: StmtList, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut diags = Vec::new();
    for read in reported_reads(scopes, ctx) {
        let wait = if read.kind == ReadKind::CanFind {
            ": it waits while another session holds the record with EXCLUSIVE-LOCK"
        } else {
            ""
        };
        let mut diagnostic = warning(
            ctx,
            LK001,
            format!(
                "{} reads `{}` with no lock phrase, so it takes SHARE-LOCK, the default{wait}",
                read_form(read.kind),
                read.name
            ),
            help(scopes, read),
            read.at,
        );
        for fix in fixes(scopes, ctx, read) {
            diagnostic = diagnostic.with_fix(fix);
        }
        diags.push(diagnostic);
    }
    diags
}

/// The lock that the help of a finding names.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Suggestion {
    NoLock,
    ExclusiveLock,
    /// The help names no lock.
    None,
}

fn suggestion(scopes: &FileScopes, read: &RecordRead) -> Suggestion {
    if read.kind == ReadKind::CanFind {
        return Suggestion::NoLock;
    }
    let buffer = read.buffer.map(|b| scopes.buffer(b));
    let known = buffer.is_none_or(|b| b.scopes().is_some());
    match read.written {
        Written::No if known => Suggestion::NoLock,
        Written::Yes if known => Suggestion::ExclusiveLock,
        _ => Suggestion::None,
    }
}

/// `Add NO-LOCK` and `Add EXCLUSIVE-LOCK` (a `CAN-FIND` has the first only),
/// the preferred one first.
fn fixes(scopes: &FileScopes, ctx: &AnalysisContext, read: &RecordRead) -> Vec<Fix> {
    let Some(phrase) = read.phrase.filter(|phrase| !ctx.in_include(*phrase)) else {
        return Vec::new();
    };
    let at = Span {
        start: phrase.end,
        end: phrase.end,
    };
    let edit = |lock: &str| Edit {
        span: file_span(ctx, at),
        new_text: format!(" {lock}"),
        statement: file_span(ctx, phrase),
    };
    let suggested = suggestion(scopes, read);
    let mut fixes = vec![Fix::new(
        "Add NO-LOCK",
        edit("NO-LOCK"),
        suggested == Suggestion::NoLock,
    )];
    if read.kind != ReadKind::CanFind {
        fixes.push(Fix::new(
            "Add EXCLUSIVE-LOCK",
            edit("EXCLUSIVE-LOCK"),
            suggested == Suggestion::ExclusiveLock,
        ));
    }
    // A stable sort keeps `NO-LOCK` first when neither is preferred.
    fixes.sort_by_key(|fix| !fix.preferred);
    fixes
}

/// The reads [`check`] reports: database reads with no lock phrase, `GET`
/// aside, in a file the rules judge. The inlay hints show the same. A read of a
/// table that an unread base class may shadow has an Unknown lock, so it is
/// never selected.
pub(crate) fn reported_reads<'s>(
    scopes: &'s FileScopes,
    ctx: &AnalysisContext,
) -> impl Iterator<Item = &'s RecordRead> {
    let judged = !not_judged(scopes, ctx);
    scopes.reads().iter().filter(move |read| {
        judged
            && read.lock == Lock::Default
            && read.kind != ReadKind::Get
            && matches!(read.table, Table::Database(_))
    })
}

fn help(scopes: &FileScopes, read: &RecordRead) -> String {
    if read.kind == ReadKind::CanFind {
        return "A `CAN-FIND` keeps no record, so it needs no lock: add `NO-LOCK`, and it \
                answers without waiting, but may see a change that another session has not \
                committed."
            .to_string();
    }
    match suggestion(scopes, read) {
        Suggestion::NoLock => {
            "Nothing changes the record later in its scope: add `NO-LOCK`.".to_string()
        }
        Suggestion::ExclusiveLock => "The record is changed later in its scope: add \
                                      `EXCLUSIVE-LOCK`, the lock the change takes."
            .to_string(),
        Suggestion::None => {
            "Write the lock phrase the read needs, so that it does not take the default."
                .to_string()
        }
    }
}
