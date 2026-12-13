//! `create-misses-unique-key` lint (IG002), group `strict.integrity`.
//!
//! Fires on a `CREATE` of a record of a database table that has an active
//! unique index, when no statement between the `CREATE` and the point where the
//! record is written assigns any field of the index, and every field of the
//! index starts at a value other than `?`. Two such records have the same key,
//! and the write of the second fails at run time with error 132 (`t already
//! exists with k 0.`).
//!
//! # Why
//!
//! A new record starts with the initial value of each field. A key that the
//! program never sets is the same in every record that it creates. The first
//! record is written, and the error shows at the second, in another run of the
//! transaction, far from the statement that forgot the key.
//!
//! ```abl
//! REPEAT TRANSACTION:
//!     CREATE Parcel.
//!     Parcel.Qty = 1.
//! END.
//! ```
//!
//! Fixed, with a key that differs for each record:
//!
//! ```abl
//! REPEAT TRANSACTION:
//!     CREATE Parcel.
//!     Parcel.ParcelNum = NEXT-VALUE(ParcelSeq).
//!     Parcel.Qty = 1.
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic for each `CREATE`, at the statement, naming each such index
//! and its fields (up to 3 indexes and the count of the rest). The window of the
//! record, and the cases that make it unknown, are in `integrity_support`. The
//! window ends at the end of the buffer's scope, at the next `CREATE` of the
//! buffer, and at `RELEASE` and `VALIDATE` of the buffer. An assignment on any
//! branch counts.
//!
//! The rule is in preview. The data decides whether a second record is ever
//! created, so a program that makes one record of a kind, and leaves its key at
//! the initial value, is reported too.
//!
//! Not reported:
//!
//! - an index with a field that the window assigns: a key that has any field
//!   set collides only on equal data (UK03);
//! - an index with a field whose initial value is `?`: records with `?` in a
//!   unique index do not collide (UK02);
//! - an index with a field whose initial value the schema does not state, or
//!   that the schema does not have;
//! - an inactive index, and a word index;
//! - a table with a `CREATE` trigger, in the schema or as `ON CREATE OF t` in the
//!   file, which may assign the key (UK04); a `WRITE` trigger does not silence the
//!   rule (WT02);
//! - a window that assigns the field of an `ON ASSIGN OF t.f` trigger of the file;
//! - a record of a temp-table, of a table the schema does not have, or with no
//!   schema loaded;
//! - the windows that `integrity_support` makes unknown: a call, a `DELETE`, an
//!   `UNDO`, a unit with a dynamic access, a skipped statement, an unexpanded
//!   include or a recovered parse.
//!
//! # OpenEdge results (12.8.9)
//!
//! | Id | Program | Result | Rule |
//! |---|---|---|---|
//! | UK01 | two transactions each `CREATE u1.` (`k` integer `INITIAL "0"`, unique) | 132 at the end of the second | reports |
//! | UK02 | the same, `k` has `INITIAL ?` | runs | silent |
//! | UK03 | `u3` unique `(a, b)`, `b` has `INITIAL "0"`: `a = 1`, `a = 2`, `a = 1` | 132 only for the equal `a` | silent when any field is assigned |
//! | UK04 | as UK01, a `CREATE` trigger assigns `k = NEXT-VALUE(s)` | runs | silent |
//! | UK05 | `c` character `INITIAL ""`, unique | 132 | reports |
//! | WT02 | `u` has a `WRITE` trigger that sets `k = NEXT-VALUE(s)` when it is 0; two `CREATE u.` | 132 at the second | reports |

use std::collections::HashMap;

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::FileEffects;
use oxabl_schema::{Field, Index, Table as SchemaTable};
use oxabl_scope::FileScopes;
use oxabl_semantic::AnalysisContext;

use super::IG002;
use super::handle_support::warning;
use super::integrity_support::{Facts, creates};

/// Kebab-case rule name.
pub const NAME: &str = "create-misses-unique-key";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.integrity";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A CREATE that leaves every field of a unique index at its initial value, so a second record \
     fails with error 132";

/// Most indexes in one message.
const NAMED_MAX: usize = 3;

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

/// A unique index that two records can share, with its fields.
struct Key<'t> {
    index: &'t Index,
    fields: Vec<&'t Field>,
}

/// The indexes of `table` that two untouched records share: active, unique,
/// not a word index, and every field has a stated initial value other than
/// `?`. A field that the schema lacks, or whose initial it does not state,
/// leaves the index out: the model does not know the value.
fn shared_keys(table: &SchemaTable) -> Vec<Key<'_>> {
    table
        .indexes
        .iter()
        .filter(|i| i.unique && !i.inactive && !i.word && !i.fields.is_empty())
        .filter_map(|index| {
            let fields: Option<Vec<&Field>> = index
                .fields
                .iter()
                .map(|c| {
                    table
                        .field(&c.display_name)
                        .filter(|f| f.initial.is_some() && !f.initial_is_unknown())
                })
                .collect();
            Some(Key {
                index,
                fields: fields?,
            })
        })
        .collect()
}

/// The findings over an analysed file.
pub fn check(
    effects: &FileEffects,
    scopes: &FileScopes,
    program: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    let mut cache: HashMap<&str, Vec<Key<'_>>> = HashMap::new();
    let judged: Vec<_> = creates(effects, ctx)
        .filter(|(_, table)| {
            !cache
                .entry(&table.display_name)
                .or_insert_with(|| shared_keys(table))
                .is_empty()
        })
        .collect();
    if judged.is_empty() {
        return Vec::new();
    }
    let facts = Facts::new(effects, scopes, program, ctx);
    let mut diags = Vec::new();
    for (create, table) in judged {
        let Some(window) = facts.window(create) else {
            continue;
        };
        let assigned = facts.assigned(&window);
        let untouched: Vec<&Key<'_>> = cache[table.display_name.as_str()]
            .iter()
            .filter(|k| !k.fields.iter().any(|f| assigned.contains(&f.display_name)))
            .collect();
        if untouched.is_empty() {
            continue;
        }
        diags.push(finding(
            ctx,
            table,
            window.verb,
            &untouched,
            create.statement,
        ));
    }
    diags
}

fn finding(
    ctx: &AnalysisContext,
    table: &SchemaTable,
    verb: &str,
    keys: &[&Key<'_>],
    at: oxabl_ast::Span,
) -> Diagnostic {
    let t = &table.display_name;
    let mut named: Vec<String> = keys
        .iter()
        .take(NAMED_MAX)
        .map(|k| {
            let fields: Vec<String> = k
                .fields
                .iter()
                .map(|f| format!("`{}`", f.display_name))
                .collect();
            format!("`{}` ({})", k.index.display_name, fields.join(", "))
        })
        .collect();
    if keys.len() > NAMED_MAX {
        named.push(format!("{} more", keys.len() - NAMED_MAX));
    }
    let noun = if keys.len() == 1 {
        "the unique index"
    } else {
        "the unique indexes"
    };
    warning(
        ctx,
        IG002,
        format!(
            "`{verb} {t}` leaves every field of {noun} {} at its initial value: a second record \
             that does the same fails with error 132",
            named.join(", "),
        ),
        "Assign a value that differs for each record to a field of the index, for example \
         `NEXT-VALUE(seq)`, or give the table a `CREATE` trigger that does."
            .to_string(),
        at,
    )
}
