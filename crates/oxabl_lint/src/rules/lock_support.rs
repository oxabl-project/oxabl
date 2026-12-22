//! Queries over the scope analysis shared by the `strict.locks` rules
//! (LK001-LK004) and the `strict.transactions` rules (TX001-TX005). The rules
//! select findings from `oxabl_scope`; the facts themselves are not analysed
//! here.

use std::borrow::Cow;

use oxabl_ast::Span;
use oxabl_effects::{Effect, Op};
use oxabl_flow::{BlockId, BlockKind, UnitId, UnitKind};
use oxabl_lexer::{Kind, Lexer};
use oxabl_scope::{
    Buffer, BufferId, BufferKind, FileScopes, ReadKind, Table, TxKind, UnitScopes, Update,
    UpdateKind,
};
use oxabl_semantic::AnalysisContext;

use super::handle_support::quote;

/// Whether the rules over scopes, locks, transactions and the database leave
/// the file unjudged: the scope analysis gave an unknown (a name or write it
/// could not place), the parse recovered, or an include did not arrive. The
/// scope analysis gives no unknown for the last two, and the text that is
/// missing can hold a block, a buffer, a transaction, a field assignment or a
/// record write. Every rule of `strict.transactions`, `strict.locks`,
/// `strict.access` and `strict.integrity`, their selection functions and the
/// inlay hints that follow them call this one function.
pub(crate) fn not_judged(scopes: &FileScopes, ctx: &AnalysisContext) -> bool {
    scopes_not_judged(scopes) || ctx.parse_recovered || !ctx.elided_includes.is_empty()
}

/// Whether the scope analysis gave an unknown for the file, and nothing else.
/// Only the index inlay hint reads it: that hint keeps its place before an
/// include that did not arrive, because the table of a read that comes before
/// the include is known. Its `scan_reported` flag, which names DB002, and
/// every other kind use [`not_judged`].
pub(crate) fn scopes_not_judged(scopes: &FileScopes) -> bool {
    !scopes.unknown().is_empty()
}

/// The reads and buffers that an unread base class may shadow: the table of
/// such a read is a guess, because the base class can define a temp-table or
/// a buffer of the same name.
pub(crate) struct Unread {
    /// Where each unread read is, sorted.
    reads: Vec<u32>,
}

impl Unread {
    pub(crate) fn of(scopes: &FileScopes) -> Self {
        let mut reads: Vec<u32> = scopes
            .reads()
            .iter()
            .filter(|r| r.unread)
            .map(|r| r.at.start)
            .collect();
        reads.sort_unstable();
        Unread { reads }
    }

    /// Whether the effect is of a record that an unread base class may
    /// shadow: a read marked so (a `CAN-FIND` reads with no buffer of its
    /// own), or an effect of a marked buffer.
    pub(crate) fn effect(&self, scopes: &FileScopes, e: &Effect) -> bool {
        e.buffer.is_some_and(|b| scopes.buffer(b).unread)
            || (e.op == Op::Read && self.reads.binary_search(&e.at.start).is_ok())
    }
}

/// Whether the statement at `span` has `NO-WAIT`: it then gives up on a
/// record that another session holds locked.
pub(super) fn no_wait(source: &str, span: Span) -> bool {
    source
        .get(span.start as usize..span.end as usize)
        .is_some_and(|text| {
            Lexer::new(text)
                .take_while(|t| t.kind != Kind::Eof)
                .any(|t| t.kind == Kind::NoWait)
        })
}

/// The statement form of a read, for a sentence.
pub(super) fn read_form(kind: ReadKind) -> &'static str {
    match kind {
        ReadKind::Find => "`FIND`",
        ReadKind::For => "the `FOR` phrase",
        ReadKind::Preselect => "the `PRESELECT` phrase",
        ReadKind::CanFind => "`CAN-FIND`",
        ReadKind::OpenQuery => "the `OPEN QUERY` phrase",
        ReadKind::Get => "`GET`",
    }
}

/// A block, for a sentence: its header quoted (`` `DO TRANSACTION` ``), or
/// the routine's name. Line numbers are not used: the spans are in the
/// expanded text, whose lines are not the file's.
pub(crate) fn describe_block(source: &str, unit: &UnitScopes, block: BlockId) -> String {
    let b = unit.block(block);
    if let BlockKind::Routine(kind) = b.kind {
        return match (&unit.name, unit.parent) {
            (Some(name), _) => match kind {
                UnitKind::Procedure => format!("procedure `{name}`"),
                UnitKind::Function => format!("function `{name}`"),
                _ => format!("`{name}`"),
            },
            (None, None) => "the main block".to_string(),
            (None, Some(_)) => "the trigger block".to_string(),
        };
    }
    format!("`{}`", quote(source, header(source, b.span)))
}

/// The header of the block statement at `span`: the text before the colon
/// (or the period, which ABL also accepts) that opens its body.
pub(crate) fn header(source: &str, span: Span) -> Span {
    let Some(text) = source.get(span.start as usize..span.end as usize) else {
        return span;
    };
    let colon = Lexer::new(text)
        .take_while(|t| t.kind != Kind::Eof)
        .find(|t| {
            matches!(t.kind, Kind::Colon | Kind::Period)
                && text[t.end as usize..]
                    .chars()
                    .next()
                    .is_none_or(char::is_whitespace)
        });
    match colon {
        Some(t) => Span {
            start: span.start,
            end: span.start + t.start,
        },
        None => span,
    }
}

/// Whether `outer` is `inner` or one of its enclosing blocks.
pub(super) fn block_within(unit: &UnitScopes, outer: BlockId, inner: BlockId) -> bool {
    std::iter::successors(Some(inner), |b| unit.block(*b).parent).any(|b| b == outer)
}

/// Whether `outer` is `inner` or one of the units that encloses it.
pub(super) fn unit_within(scopes: &FileScopes, outer: UnitId, inner: UnitId) -> bool {
    std::iter::successors(Some(inner), |u| scopes.unit(*u).parent).any(|u| u == outer)
}

/// The table as a message names it: with its database in a schema of two or
/// more databases.
pub(super) fn table_label(table: &Table) -> Cow<'_, str> {
    table
        .qualified_name()
        .unwrap_or(Cow::Borrowed(table.name()))
}

/// The buffer as a message names it. In a schema of two or more databases two
/// default buffers can share a name, so one is written with its database.
pub(super) fn buffer_label(buffer: &Buffer) -> Cow<'_, str> {
    match (buffer.kind, &buffer.table) {
        (
            BufferKind::Default,
            table @ Table::Database {
                database: Some(_), ..
            },
        ) => table_label(table),
        _ => Cow::Borrowed(&buffer.name),
    }
}

/// Whether the name `written`, at the offset `at`, names `buffer`, which is
/// called `name`. One database compares the names. With two or more, two
/// tables share a name, so the answer is the buffer the name resolved to.
pub(super) fn names_buffer(
    scopes: &FileScopes,
    multi: bool,
    (written, at): (&str, u32),
    (buffer, name): (BufferId, &str),
) -> bool {
    let resolved = multi.then(|| buffer_at(scopes, at)).flatten();
    resolved.map_or_else(|| same_buffer_name(written, name), |found| found == buffer)
}

/// The buffer that a buffer name (not a field) at the offset `at` resolved to.
fn buffer_at(scopes: &FileScopes, at: u32) -> Option<BufferId> {
    let references = scopes.references();
    let first = references.partition_point(|r| r.at.start < at);
    references[first..]
        .iter()
        .take_while(|r| r.at.start == at)
        .find(|r| !r.field)
        .map(|r| r.buffer)
}

/// Whether two buffer names, as written, name the same buffer: the last
/// dotted segment, compared case-insensitively (`db.Customer` and `customer`).
fn same_buffer_name(a: &str, b: &str) -> bool {
    fn last(s: &str) -> &str {
        s.rsplit('.').next().unwrap_or(s)
    }
    last(a).eq_ignore_ascii_case(last(b))
}

/// A class file: most scope rules for classes (B3) are inferred.
pub(super) fn is_class(scopes: &FileScopes) -> bool {
    scopes.units().iter().any(|u| {
        matches!(
            u.kind,
            UnitKind::Method
                | UnitKind::Constructor
                | UnitKind::Destructor
                | UnitKind::PropertyGet
                | UnitKind::PropertySet
        )
    })
}

/// Whether the transaction block rests on a documented rule (T1, T2).
pub(super) fn transaction_documented(unit: &UnitScopes, tx: BlockId) -> bool {
    let b = unit.block(tx);
    match (b.transaction.kind, b.kind) {
        (TxKind::Explicit, _) => true,
        (TxKind::Implicit(_), BlockKind::Routine(k)) => {
            matches!(
                k,
                UnitKind::Main | UnitKind::Procedure | UnitKind::DbTrigger
            )
        }
        (TxKind::Implicit(_), _) => true,
        _ => false,
    }
}

/// Whether `block` is a transaction block the transaction rules report on:
/// explicit, or implicit by a documented rule with an update of a table of
/// the loaded schema that no unread base class may shadow. The main block of an include fragment is none: the
/// includer decides which block the fragment's statements are in.
pub(super) fn known_transaction(
    scopes: &FileScopes,
    unit: &UnitScopes,
    block: BlockId,
    fragment: bool,
) -> bool {
    if !transaction_documented(unit, block) {
        return false;
    }
    match unit.block(block).transaction.kind {
        TxKind::Implicit(update) => {
            !(fragment && unit.parent.is_none() && block == BlockId::ROUTINE)
                && update
                    .buffer
                    .map(|b| scopes.buffer(b))
                    .is_some_and(|b| b.table.is_database() && !b.unread)
        }
        kind => kind == TxKind::Explicit,
    }
}

/// The outermost [`known_transaction`] block around `block`, itself included.
pub(super) fn enclosing_transaction(
    scopes: &FileScopes,
    unit: &UnitScopes,
    block: BlockId,
    fragment: bool,
) -> Option<BlockId> {
    std::iter::successors(Some(block), |b| unit.block(*b).parent)
        .filter(|&b| known_transaction(scopes, unit, b, fragment))
        .last()
}

/// The innermost unit and block whose text holds the offset `at`.
pub(super) fn locate(scopes: &FileScopes, at: u32) -> Option<(&UnitScopes, BlockId)> {
    let inside = |span: Span| span.start <= at && at < span.end;
    let unit = scopes
        .units()
        .iter()
        .filter(|u| inside(u.span))
        .max_by_key(|u| u.span.start)?;
    let block = unit
        .blocks
        .iter()
        .filter(|b| inside(b.span))
        .max_by_key(|b| b.span.start)
        .map_or(BlockId::ROUTINE, |b| b.id);
    Some((unit, block))
}

/// What an update does, for a sentence: `` it assigns `Customer.Name`, a
/// field of `Customer` ``.
pub(super) fn update_phrase(scopes: &FileScopes, source: &str, update: &Update) -> String {
    let table = update
        .buffer
        .map_or(Cow::Borrowed("a database table"), |b| {
            table_label(&scopes.buffer(b).table)
        });
    match update.kind {
        UpdateKind::Create => format!("it creates a record of `{table}`"),
        UpdateKind::Delete => format!("it deletes a record of `{table}`"),
        UpdateKind::Assign => format!(
            "it assigns `{}`, a field of `{table}`",
            quote(source, update.at)
        ),
        UpdateKind::BufferCopy => format!("it copies into a record of `{table}`"),
        UpdateKind::Input => format!("it reads user input into `{}`", quote(source, update.at)),
        UpdateKind::ExclusiveRead => format!("it reads `{table}` with EXCLUSIVE-LOCK"),
    }
}
