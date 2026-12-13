//! `create-misses-mandatory` lint (IG001), group `strict.integrity`.
//!
//! Fires on a `CREATE` of a record of a database table that has a mandatory
//! field with the initial value `?`, when no statement between the `CREATE`
//! and the point where the record is written assigns the field. The write then
//! fails at run time with error 110 (`t.f is mandatory, but has unknown (?)
//! value.`).
//!
//! # Why
//!
//! A new record starts with the initial value of each field. A mandatory field
//! with `INITIAL ?` starts unknown, and the database refuses a record that is
//! written with an unknown mandatory field. The error shows at the end of the
//! transaction, far from the statement that forgot the field.
//!
//! ```abl
//! DO TRANSACTION:
//!     CREATE Parcel.
//!     Parcel.Qty = 1.
//! END.
//! ```
//!
//! Fixed, with an assignment of the field:
//!
//! ```abl
//! DO TRANSACTION:
//!     CREATE Parcel.
//!     Parcel.DueDate = TODAY.
//!     Parcel.Qty = 1.
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic for each `CREATE`, at the statement, naming up to 5 fields
//! and the count of the rest. The window of the record and the cases that make
//! it unknown are in `integrity_support`. The window ends at the end of the
//! buffer's scope, at the next `CREATE` of the buffer, and at `RELEASE` and
//! `VALIDATE` of the buffer. It is not path-sensitive: an assignment on any
//! branch counts.
//!
//! The rule is in preview. It cannot see a trigger that another procedure
//! defines (`ON CREATE OF t` in a persistent procedure) and it does not follow
//! a call, so it is silent after one. A trigger of the same file is seen: see
//! the table in `integrity_support`.
//!
//! Not reported:
//!
//! - a field that the window assigns, by an assignment, `ASSIGN`, `UPDATE`,
//!   `SET`, `IMPORT`, or a `BUFFER-COPY` that does not leave it out (an
//!   assignment of `?` counts: error 275 is another finding, MM08);
//! - a field that is not mandatory, or that has an `INITIAL` other than `?`;
//! - a record of a temp-table, of a table the schema does not have, or with no
//!   schema loaded;
//! - a table with a `CREATE` trigger, in the schema or as `ON CREATE OF t` in the
//!   file (a `WRITE` trigger does not silence the rule: WT01);
//! - a window that assigns the field of an `ON ASSIGN OF t.f` trigger of the file;
//! - a window that holds a `RUN` or another call, a `WAIT-FOR`, `APPLY` or
//!   `PROCESS EVENTS`, a `DELETE` or an `UNDO`, or
//!   that passes the buffer to a call;
//! - a unit with a dynamic access, a skipped statement, an unexpanded include,
//!   a recovered parse, or past the work budget.
//!
//! # OpenEdge results (12.8.9)
//!
//! | Id | Program | Result | Rule |
//! |---|---|---|---|
//! | MM01 | `CREATE t. t.g = 1.` in a transaction | 110 at the end of the transaction | reports |
//! | MM02 | `CREATE t. RUN setf.` | runs | silent |
//! | MM03 | `BUFFER-COPY src TO t` | runs | silent |
//! | MM04 | `BUFFER-COPY src EXCEPT f TO t` | 110 | reports |
//! | MM05 | `CREATE t. DELETE t.` | runs | silent |
//! | MM06 | `CREATE t. UNDO, LEAVE.` | runs | silent |
//! | MM07 | `CREATE t. RELEASE t.` | 110 at the `RELEASE` | reports |
//! | MM08 | `CREATE t. ASSIGN t.f = ?.` | 275 at the `ASSIGN` | silent (another error) |
//! | MM09 | a loop of `CREATE t`; only the second run assigns | 110 at the end of the first iteration | silent: an assignment on one branch counts |
//! | MM10 | `CREATE t. VALIDATE t. t.f = "x".` | 110 at the `VALIDATE` | reports |
//! | WT01 | `t` has a `WRITE` trigger that sets `f` when it is `?`; `CREATE t.` | 110 at the end of the transaction: the check runs before the trigger | reports |
//! | WT03 | as WT01 with `VALIDATE t.` | 110 at the `VALIDATE` | reports |

use std::collections::HashMap;

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::FileEffects;
use oxabl_schema::{Field, Table as SchemaTable};
use oxabl_scope::FileScopes;
use oxabl_semantic::AnalysisContext;

use super::IG001;
use super::handle_support::warning;
use super::integrity_support::{Facts, creates};

/// Kebab-case rule name.
pub const NAME: &str = "create-misses-mandatory";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.integrity";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A CREATE that leaves a mandatory field at its unknown initial value, so the write fails with \
     error 110";

/// Most field names in one message.
const NAMED_MAX: usize = 5;

/// Entry point: analyse the file, then [`check`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    let shared = crate::RunShared::default();
    check(
        shared.effects(program, ctx),
        shared.scopes(program, ctx),
        program,
        ctx,
    )
}

/// The mandatory fields of `table` that start at `?`.
fn unknown_mandatory(table: &SchemaTable) -> Vec<&Field> {
    table
        .fields
        .iter()
        .filter(|f| f.mandatory && f.initial_is_unknown())
        .collect()
}

/// The findings over an analysed file.
pub fn check(
    effects: &FileEffects,
    scopes: &FileScopes,
    program: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    // A table with no such field needs no window: the common case costs a
    // pass over the creates.
    let mut cache: HashMap<&str, Vec<&Field>> = HashMap::new();
    let judged: Vec<_> = creates(effects, ctx)
        .filter_map(|(create, table)| {
            let fields = cache
                .entry(&table.display_name)
                .or_insert_with(|| unknown_mandatory(table));
            (!fields.is_empty()).then(|| (create, table, fields.clone()))
        })
        .collect();
    if judged.is_empty() {
        return Vec::new();
    }
    let facts = Facts::new(effects, scopes, program, ctx);
    let mut diags = Vec::new();
    for (create, table, fields) in judged {
        let Some(window) = facts.window(create) else {
            continue;
        };
        let assigned = facts.assigned(&window);
        let missed: Vec<&str> = fields
            .iter()
            .filter(|f| !assigned.contains(&f.display_name))
            .map(|f| f.display_name.as_str())
            .collect();
        if missed.is_empty() {
            continue;
        }
        diags.push(finding(ctx, table, window.verb, &missed, create.statement));
    }
    diags
}

fn finding(
    ctx: &AnalysisContext,
    table: &SchemaTable,
    form: &str,
    missed: &[&str],
    at: oxabl_ast::Span,
) -> Diagnostic {
    let t = &table.display_name;
    let names = list(t, missed);
    let (noun, verb) = if missed.len() == 1 {
        ("the mandatory field", "starts")
    } else {
        ("the mandatory fields", "start")
    };
    warning(
        ctx,
        IG001,
        format!(
            "`{form} {t}` leaves {noun} {names} that {verb} at `?`: the write fails with error 110"
        ),
        "Assign each field before the record is written, or give it an `INITIAL` value other than \
         `?` in the schema."
            .to_string(),
        at,
    )
}

/// The first [`NAMED_MAX`] names as `` `t.f` ``, then `and N more`.
pub(super) fn list(table: &str, names: &[&str]) -> String {
    let shown: Vec<String> = names
        .iter()
        .take(NAMED_MAX)
        .map(|n| format!("`{table}.{n}`"))
        .collect();
    let mut out = match shown.as_slice() {
        [only] => only.clone(),
        [init @ .., last] if names.len() <= NAMED_MAX => {
            format!("{} and {last}", init.join(", "))
        }
        _ => shown.join(", "),
    };
    if names.len() > NAMED_MAX {
        out.push_str(&format!(" and {} more", names.len() - NAMED_MAX));
    }
    out
}
