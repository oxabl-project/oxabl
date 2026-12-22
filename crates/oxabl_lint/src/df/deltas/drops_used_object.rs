//! `delta-drops-used-object` lint (DF013).
//!
//! Fires on a `DROP` or a `RENAME` of a table, field, index or sequence that
//! the code of the workspace uses. A delta is the change that a database gets
//! after the code was written, so the directive that removes or renames an
//! object is the place where the programs break. It is a design rule, not a
//! load error: OpenEdge loads the delta. It is in the opt-in `schema` group.
//!
//! ```text
//! DROP FIELD "Region" OF "customer"
//! ```
//!
//! With a workspace pass that knows three places that read `customer.Region`,
//! the finding is: `` `DROP FIELD "Region" OF "customer"` drops a field that 3
//! places of the code use, such as a.p:12 ``.
//!
//! # What is reported
//!
//! Each `DROP` and each `RENAME` directive of the file that names a table, a
//! field, an index or a sequence. The finding sits on the name of the object
//! (the name that is dropped, or the old name of a rename) and gives the count
//! of the places that use it and the first three of them.
//!
//! What a use is comes from [`SchemaUses::object_uses`]: a table is used by a
//! statement on it, a field of it or a table name of it; a field by a
//! reference to it or a statement that covers it as part of a record; an index
//! by a search that chooses it (`USE-INDEX` included); a sequence by a
//! `NEXT-VALUE` or `CURRENT-VALUE` that names it.
//!
//! # What is not reported, and why
//!
//! The rule needs the uses of a workspace pass, and the answers are those of
//! the pass over the schema as it was before the delta. It is silent when no
//! pass is there, which is the case in `oxabl check` (it has no workspace
//! pass), and for an object that the pass does not know (an object that the
//! delta adds first, or one that the pass's schema already lacks). In the editor
//! the delta is read from the buffer while the pass has the schema on disk, so a
//! delta that is saved and configured is loaded by the next pass and the rule
//! goes silent: `oxabl db check --against` gives its uses.
//!
//! The count leaves out what a gap hides, so it can be too low: a dynamic query,
//! a statement that the parser skipped, an include that did not expand and a
//! file that could not be analysed can use the object and are not counted, and
//! the dynamic calls `DYNAMIC-NEXT-VALUE` and `DYNAMIC-CURRENT-VALUE` with a
//! computed name are not counted for a sequence. It can be too high too: a
//! `USE-INDEX` operand that has the name of a field counts as a use of that
//! field. An object with a count of 0 gives no finding, whatever the gaps
//! are: the rule cannot say "used". An `ADD` and an `UPDATE` never fire.
//!
//! # Two or more databases
//!
//! A place that is not certain to use the object also counts and ends with
//! ` (not certain)`: a name that the object is one candidate of, a name that a
//! database with no schema file could hold, and a name whose meaning the
//! removal of the dropped tables and sequences of the file may move. A drop
//! with only such places still fires.
//!
//! # OpenEdge results
//!
//! The rule says which places of the code name the object. It does not say
//! that the compiler refuses them. What the compiler says for each kind of
//! change is in the table of `docs/design/schema-check.md` (step WI).

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{DfTree, Directive, ObjectKind, Verb};

use crate::df::{DfInput, SchemaObject, directive_name};
use crate::registry::{FnRule, RuleMeta, Stability, groups};

/// Diagnostic code for `delta-drops-used-object` (DF013).
pub const DF013: &str = "DF013";
pub const NAME: &str = "delta-drops-used-object";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str = "A DROP or RENAME of a table, field, index or sequence that the code of the workspace \
     uses. Needs a workspace pass, so it is silent in `oxabl check`.";

/// Most places that a message gives.
const PLACES_SHOWN: usize = 3;

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF013, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let Some(uses) = input.uses else {
        return Vec::new();
    };
    let tree = input.tree;
    let changes: Vec<(&Directive, Named)> = tree
        .directives()
        .iter()
        .filter(|directive| matches!(directive.verb, Verb::Drop | Verb::Rename))
        .filter_map(|directive| Some((directive, Named::read(tree, directive)?)))
        .collect();
    if changes.is_empty() {
        return Vec::new();
    }
    let objects: Vec<SchemaObject<'_>> = changes.iter().map(|(_, named)| named.object()).collect();
    let answers = uses.object_uses(input.database, &objects, PLACES_SHOWN);
    let mut out = Vec::new();
    for ((directive, named), answer) in changes.iter().zip(answers) {
        let Some((places, count)) = answer else {
            continue;
        };
        // No count, no finding: a gap can hide a use, and it never makes one.
        if count == 0 {
            continue;
        }
        out.push(finding(
            input,
            directive,
            named,
            (&places, count),
            input.name_span(directive, 0),
        ));
    }
    out
}

/// The names of the object that a `DROP` or `RENAME` directive names, decoded.
struct Named {
    kind: ObjectKind,
    /// The dropped name, or the old name of a rename.
    name: String,
    /// The table of a field or an index.
    table: Option<String>,
    /// The new name of a rename.
    to: Option<String>,
}

impl Named {
    /// The names at the places of each form of the directive:
    /// `DROP TABLE "a"`, `DROP FIELD "f" OF "t"`, `DROP INDEX "i" ON "t"`,
    /// `DROP SEQUENCE "s"`, `RENAME TABLE "a" TO "b"`,
    /// `RENAME FIELD "a" OF "t" TO "b"`, `RENAME INDEX "a" TO "b" ON "t"` and
    /// `RENAME SEQUENCE "a" TO "b"`. A directive of any other shape names no
    /// object that the rule knows.
    fn read(tree: &DfTree, directive: &Directive) -> Option<Named> {
        let rename = directive.verb == Verb::Rename;
        let kind = directive.object;
        // Position of the table name and of the new name in `names`.
        let (table_at, to_at) = match (kind, rename) {
            (ObjectKind::Table | ObjectKind::Sequence, false) => (None, None),
            (ObjectKind::Table | ObjectKind::Sequence, true) => (None, Some(1)),
            (ObjectKind::Field, false) | (ObjectKind::Index, false) => (Some(1), None),
            (ObjectKind::Field, true) => (Some(1), Some(2)),
            (ObjectKind::Index, true) => (Some(2), Some(1)),
            _ => return None,
        };
        let read = |at: usize| directive_name(tree, directive, at).map(|name| name.into_owned());
        Some(Named {
            kind,
            name: read(0)?,
            table: match table_at {
                Some(at) => Some(read(at)?),
                None => None,
            },
            to: match to_at {
                Some(at) => Some(read(at)?),
                None => None,
            },
        })
    }

    fn object(&self) -> SchemaObject<'_> {
        let table = self.table.as_deref().unwrap_or_default();
        match self.kind {
            ObjectKind::Table => SchemaObject::Table(&self.name),
            ObjectKind::Field => SchemaObject::Field {
                table,
                name: &self.name,
            },
            ObjectKind::Index => SchemaObject::Index {
                table,
                name: &self.name,
            },
            _ => SchemaObject::Sequence(&self.name),
        }
    }

    /// The directive as a person writes it, without its attributes.
    fn directive(&self, verb: Verb) -> String {
        let quoted = |name: &str| format!("\"{}\"", name.replace('"', "\"\""));
        let word = self.kind.keyword();
        let (name, table) = (quoted(&self.name), self.table.as_deref().map(quoted));
        match (verb, &self.to, table) {
            (Verb::Rename, Some(to), Some(table)) if self.kind == ObjectKind::Index => {
                format!("RENAME {word} {name} TO {} ON {table}", quoted(to))
            }
            (Verb::Rename, Some(to), Some(table)) => {
                format!("RENAME {word} {name} OF {table} TO {}", quoted(to))
            }
            (Verb::Rename, Some(to), None) => format!("RENAME {word} {name} TO {}", quoted(to)),
            (_, _, Some(table)) if self.kind == ObjectKind::Index => {
                format!("DROP {word} {name} ON {table}")
            }
            (_, _, Some(table)) => format!("DROP {word} {name} OF {table}"),
            _ => format!("DROP {word} {name}"),
        }
    }
}

fn finding(
    input: &DfInput<'_>,
    directive: &Directive,
    named: &Named,
    (places, count): (&[String], usize),
    span: Span,
) -> Diagnostic {
    let lower = named.kind.keyword().to_ascii_lowercase();
    let article = if named.kind == ObjectKind::Index {
        "an"
    } else {
        "a"
    };
    let action = if directive.verb == Verb::Rename {
        "renames"
    } else {
        "drops"
    };
    // The graph keeps one edge for each file and kind, so a sequence is counted
    // by file.
    let (plural, verb) = match named.kind {
        ObjectKind::Index => (if count == 1 { "search" } else { "searches" }, "choose"),
        ObjectKind::Sequence => (if count == 1 { "file" } else { "files" }, "use"),
        _ => (if count == 1 { "place" } else { "places" }, "use"),
    };
    // A singular subject takes the verb with an s.
    let verb = if count == 1 {
        format!("{verb}s")
    } else {
        verb.to_string()
    };
    let mut text = format!(
        "`{}` {action} {article} {lower} that {count} {plural} of the code {verb}",
        named.directive(directive.verb)
    );
    if !places.is_empty() {
        text.push_str(", such as ");
        text.push_str(&places.join(", "));
    }
    input.finding(DF013, text, span).with_help(
        "The count is of the places that the last workspace pass knows; a dynamic query or a file \
         it could not read can use the object too. Change the programs with the delta, or keep the \
         object."
            .to_string(),
    )
}
