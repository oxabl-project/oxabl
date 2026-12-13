//! `abbreviated-schema-name` lint (ST001), group `style`.
//!
//! Fires on a database table or field name that the program writes as a proper
//! prefix of the schema name (`CustNa` for `CustName`, `cust` for `customer`).
//! The compiler accepts such a name when exactly one name has the prefix. A
//! new field or table that has the same prefix makes the name ambiguous, and
//! the program no longer compiles, or means another field.
//!
//! # Why
//!
//! A schema change then breaks code that no one touched, and the error shows
//! far from the change. A full name does not depend on the other names of the
//! schema. This is a style rule: it is in the opt-in group `style`.
//!
//! ```abl
//! FIND FIRST cust NO-LOCK.
//! DISPLAY customer.CustNa.
//! ```
//!
//! Fixed, with the schema spelling:
//!
//! ```abl
//! FIND FIRST customer NO-LOCK.
//! DISPLAY customer.CustName.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic for each written name, at the name: a field, and a table in
//! a read, in `DEFINE BUFFER b FOR t`, as the qualifier of a field and in the
//! statements that name a record (`CREATE`, `DELETE`, `RELEASE`). The fix
//! `Write CustName` replaces the written name with the schema spelling, and is
//! preferred, so `oxabl check --fix` applies it.
//!
//! The fix is not offered when:
//!
//! - the name is in an include file (the edit is not in the text of the file
//!   that the fix would write), or in text that a preprocessor value wrote;
//! - the name has no qualifier and the file declares the full name as a
//!   variable, parameter, property or field of a temp-table: the declared name
//!   wins over the field, so the full name would mean another thing.
//!
//! Not reported:
//!
//! - a name written in full, whatever its case;
//! - a name of a temp-table or of one of its fields: a temp-table is not a
//!   schema name (AB13), and so is the `FOR` of a `DEFINE BUFFER` that names
//!   one, and the name of a buffer that the file defines, as the qualifier of
//!   a field;
//! - a table name, when the file declares a temp-table, a work-table or a buffer
//!   with the full name of the table: the declared name hides the table, and
//!   whether the abbreviation reaches the table or the declaration is not known;
//! - a name that the scope analysis does not resolve to one table or field;
//! - a name in a file the scope analysis cannot judge (a recovered parse, an
//!   include that did not arrive: its text may define the name as a
//!   temp-table);
//! - a table that the loaded schema does not have, and a file with no schema.
//!
//! # OpenEdge results (12.8.9)
//!
//! | Id | Program | Result | Rule |
//! |---|---|---|---|
//! | AB01 | `DISPLAY customer.CustNa.` | compiles | reports |
//! | AB02 | `DISPLAY customer.CustN.` (a prefix of two fields) | refused, 3509 | no finding: the name has no field |
//! | AB03 | `DISPLAY CustNa.` (unqualified) | compiles | reports: the bare word is the field of a buffer the file names |
//! | AB05 | `DISPLAY customer.R.` (one letter) | compiles | reports |
//! | AB06 | `FIND FIRST cust NO-LOCK.` | compiles | reports |
//! | AB07 | `FIND FIRST custo ... DISPLAY custo.CustNa.` | compiles | reports the field and the table |
//! | AB08 | `DEFINE BUFFER b FOR cust.` | compiles | reports |
//! | AB09 | `FIND ... WHERE customer.CustNa = "x"` | compiles | reports |
//! | AB10 | `ASSIGN customer.CustNa = "x"` | compiles | reports |
//! | AB13 | `DISPLAY tt.CustNa.` for a temp-table field | compiles | silent: not a schema name |
//!
//! A use that has no qualifier gets no fix when the file declares the full name
//! (`DEFINE VARIABLE custname`): the variable wins over the field, so the full
//! name would mean the variable.
//!
//! AB04 (`DISPLAY Cust.`) decides nothing: `Cust` is also an abbreviation of the
//! table `customer`. It is not a case of this rule.

use std::collections::HashSet;

use oxabl_ast::{NodeId, Span, StmtList};
use oxabl_common::{Diagnostic, Edit, Fix, Severity};
use oxabl_effects::FileEffects;
use oxabl_scope::FileScopes;
use oxabl_semantic::{AnalysisContext, Semantic, SymbolKind};

use super::ST001;
use super::handle_support::warning;
use super::integrity_support::{not_judged, schema_table};
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "abbreviated-schema-name";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "style";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A table or field name written as an abbreviation of its schema name, which a new field or \
     table can make ambiguous";

/// Entry point: analyse the file, then [`check`].
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let shared = crate::RunShared::default();
    check(
        shared.effects(program, ctx),
        shared.scopes(program, ctx),
        sem,
        program,
        ctx,
    )
}

/// A name written in the file, with its schema spelling.
struct Written<'a> {
    at: Span,
    /// The schema spelling.
    full: &'a str,
    /// The statement that holds the name, for the edit.
    statement: Span,
    /// What the message calls the name.
    what: What<'a>,
}

enum What<'a> {
    /// A field of this table.
    Field(&'a str),
    Table,
}

/// The findings over an analysed file.
pub fn check(
    effects: &FileEffects,
    scopes: &FileScopes,
    sem: &Semantic,
    _program: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    if not_judged(scopes, ctx) || !ctx.schema_loaded {
        return Vec::new();
    }
    let fields = effects.field_uses().iter().filter_map(|u| {
        let table = schema_table(ctx, &u.table)?;
        u.abbreviated.then_some(Written {
            at: u.at,
            full: &u.field,
            statement: u.statement,
            what: What::Field(&table.display_name),
        })
    });
    let tables = effects.table_name_uses().iter().filter_map(|u| {
        ctx.schema.table(&u.table)?;
        u.abbreviated.then_some(Written {
            at: u.at,
            full: &u.table,
            statement: u.at,
            what: What::Table,
        })
    });
    let mut declared = Declared::new(sem);
    fields
        .chain(tables)
        .filter_map(|w| finding(ctx, &mut declared, &w))
        .collect()
}

fn finding(
    ctx: &AnalysisContext,
    declared: &mut Declared<'_>,
    w: &Written<'_>,
) -> Option<Diagnostic> {
    let written = ctx.source.get(w.at.start as usize..w.at.end as usize)?;
    // A temp-table, work-table or buffer of the full name hides the schema
    // table, and nothing says which of the two the abbreviation means.
    if matches!(w.what, What::Table) && declared.hides_table(w.full) {
        return None;
    }
    let message = match w.what {
        What::Field(table) => format!(
            "`{written}` is an abbreviation of `{table}.{}`: a new field or table can make it \
             ambiguous",
            w.full
        ),
        What::Table => format!(
            "`{written}` is an abbreviation of the table `{}`: a new table can make it ambiguous",
            w.full
        ),
    };
    let mut diagnostic = warning(
        ctx,
        ST001,
        message,
        format!("Write `{}`, the name that the schema gives.", w.full),
        w.at,
    );
    if let Some(fix) = fix(ctx, declared, w) {
        diagnostic = diagnostic.with_fix(fix);
    }
    Some(diagnostic)
}

/// `Write <name>`: the written name becomes the schema spelling.
fn fix(ctx: &AnalysisContext, declared: &mut Declared<'_>, w: &Written<'_>) -> Option<Fix> {
    if ctx.in_include(w.at) {
        return None;
    }
    let qualified = ctx
        .source
        .get(..w.at.start as usize)
        .is_some_and(|before| before.ends_with('.'));
    if matches!(w.what, What::Field(_)) && !qualified && declared.has(w.full) {
        return None;
    }
    let edit = Edit {
        span: file_span(ctx, w.at),
        new_text: w.full.to_string(),
        statement: file_span(ctx, w.statement),
    };
    Some(Fix::new(format!("Write {}", w.full), edit, true))
}

/// The names that the file declares, found on the first question.
struct Declared<'s> {
    sem: &'s Semantic,
    names: Option<Names>,
}

/// The declared names, in ASCII lower case.
struct Names {
    /// Variables, parameters, properties, buffers and temp-table fields.
    all: HashSet<String>,
    /// Temp-tables, work-tables and buffers: the names that hide a table.
    tables: HashSet<String>,
}

impl<'s> Declared<'s> {
    fn new(sem: &'s Semantic) -> Self {
        Declared { sem, names: None }
    }

    fn names(&mut self) -> &Names {
        let sem = self.sem;
        self.names.get_or_insert_with(|| {
            let mut names = Names {
                all: HashSet::new(),
                tables: HashSet::new(),
            };
            for (_, s) in sem
                .symbols
                .iter()
                .filter(|(_, s)| s.declaration != NodeId::DUMMY)
            {
                let name = s.name.to_string();
                match s.kind {
                    SymbolKind::Buffer | SymbolKind::TempTable => {
                        names.tables.insert(name.clone());
                        names.all.insert(name);
                    }
                    SymbolKind::Variable
                    | SymbolKind::Parameter
                    | SymbolKind::Property
                    | SymbolKind::Field => {
                        names.all.insert(name);
                    }
                    _ => {}
                }
            }
            names
        })
    }

    /// Whether the file declares a variable, parameter, property, buffer or
    /// temp-table field named `name`, in any case.
    fn has(&mut self, name: &str) -> bool {
        self.names().all.contains(&name.to_ascii_lowercase())
    }

    /// Whether the file declares a temp-table, work-table or buffer named
    /// `name`, in any case.
    fn hides_table(&mut self, name: &str) -> bool {
        self.names().tables.contains(&name.to_ascii_lowercase())
    }
}

#[cfg(test)]
mod tests {
    use oxabl_common::FileId;
    use oxabl_lexer::tokenize;
    use oxabl_parser::Parser;
    use oxabl_schema::Schema;
    use oxabl_semantic::analyze_file;

    use super::*;

    /// The fix for the unqualified name `CustNa` of the last line of `src`.
    fn fix_for_bare(src: &str) -> Option<Fix> {
        let tokens = tokenize(src);
        let program = Parser::new(&tokens, src).parse_program();
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        let schema = Schema::empty();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, src, &schema, &program.pools);
        let sem = analyze_file(program.statements, &ctx);
        let start = u32::try_from(src.rfind("CustNa").unwrap()).unwrap();
        let at = Span {
            start,
            end: start + 6,
        };
        let w = Written {
            at,
            full: "CustName",
            statement: at,
            what: What::Field("customer"),
        };
        fix(&ctx, &mut Declared::new(&sem), &w)
    }

    #[test]
    fn a_bare_name_gets_no_fix_when_the_file_declares_the_full_name() {
        let declared = "DEFINE VARIABLE custname AS CHARACTER NO-UNDO.\nDISPLAY CustNa.\n";
        assert!(fix_for_bare(declared).is_none());
        let property =
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD CustName AS CHARACTER.\nDISPLAY CustNa.\n";
        assert!(fix_for_bare(property).is_none());
        let free = "DEFINE VARIABLE other AS CHARACTER NO-UNDO.\nDISPLAY CustNa.\n";
        assert_eq!(fix_for_bare(free).unwrap().title, "Write CustName");
    }
}
