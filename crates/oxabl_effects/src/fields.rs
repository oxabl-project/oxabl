//! The fields each statement reads and writes: references to a field of a
//! table the file knows, the statements that name a whole record or a list of
//! its fields, and the table names as written.

use oxabl_ast::{
    AssignList, AstPools, BufferTarget, Identifier, Span, Statement, StatementKind, StmtList,
};
use oxabl_flow::FileFlow;
use oxabl_lexer::Kind;
use oxabl_schema::Schema;
use oxabl_schema::Spelling;
use oxabl_scope::{BufferId, BufferKind, FileScopes, Reference, Table, UpdateKind};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::model::{
    FieldAccess, FieldList, FieldSet, FieldUse, RecordUse, RecordUseKind, TableNameUse,
};
use crate::phrase::Reader;
use crate::select::TableInfo;
use crate::{Decls, TableCache, statement_span, table_info, walk};

/// Past this many field uses in one file the rest are dropped, and the
/// file's units are not known to show every field.
pub const MAX_FIELD_USES: usize = 65_536;

/// What a file's statements say about fields.
#[derive(Debug, Default)]
pub(crate) struct Collected {
    pub field_uses: Vec<FieldUse>,
    pub record_uses: Vec<RecordUse>,
    pub table_name_uses: Vec<TableNameUse>,
    /// The first field reference past [`MAX_FIELD_USES`].
    pub dropped: Option<Span>,
    /// Places of statements that name a record on a side the model cannot
    /// tell (`RAW-TRANSFER` to a variable or between fields).
    pub unread: Vec<Span>,
    /// Where each field reference starts, to its place in `field_uses`.
    pub field_at: FxHashMap<u32, u32>,
    /// Where each whole-record name starts, to its place in `record_uses`.
    pub record_at: FxHashMap<u32, u32>,
    /// Where the target of a `BUFFER-COPY` starts, to the fields its `ASSIGN`
    /// clause sets (places in `field_uses`).
    pub copy_assigns: FxHashMap<u32, Vec<u32>>,
}

/// What the collection reads.
pub(crate) struct Inputs<'a> {
    pub program: StmtList,
    pub pools: &'a AstPools,
    pub flow: &'a FileFlow,
    pub scopes: &'a FileScopes,
    pub reader: &'a Reader<'a>,
    pub schema: Option<&'a Schema>,
    pub decls: &'a Decls,
}

pub(crate) fn collect(inp: &Inputs<'_>, cache: &mut TableCache) -> Collected {
    let mut out = Collected::default();
    // The buffer that each `DEFINE BUFFER` made, by the start of its name.
    let defined: FxHashMap<u32, usize> = inp
        .scopes
        .buffers()
        .iter()
        .enumerate()
        .filter_map(|(i, b)| Some((b.defined?.start, i)))
        .collect();
    let statements = record_statements(inp, cache, &display_records(inp));
    // The names of an `EXCEPT` list that is understood are neither read nor
    // written. A list that is not stays as it is read: its names are uses.
    let except: FxHashSet<u32> = statements
        .iter()
        .flat_map(|s| {
            s.except
                .iter()
                .filter(|e| e.complete)
                .flat_map(|e| e.names.iter().map(|(at, _)| *at))
        })
        .collect();
    field_uses(inp, cache, &except, &mut out);
    walk(
        inp.pools,
        inp.pools.stmts(inp.program),
        &mut |s| match &s.kind {
            StatementKind::BufferCopy {
                source,
                target,
                assignments,
                ..
            } => {
                let copy = Copy {
                    ids: [*source, *target],
                    assignments: *assignments,
                };
                buffer_copy(inp, cache, &mut out, s, &copy);
            }
            StatementKind::BufferCompare { source, target, .. } => {
                buffer_compare(inp, cache, &mut out, s, [*source, *target]);
            }
            StatementKind::Skipped { .. } => raw_transfer(inp, cache, s, &mut out),
            StatementKind::DefineBuffer {
                name,
                target: BufferTarget::Table(table),
                ..
            } => defined_table(inp, &defined, *name, *table, &mut out),
            _ => {}
        },
    );
    whole_records(inp, cache, &statements, &mut out);
    read_tables(inp, &mut out);
    named_tables(inp, &mut out);
    out.record_uses.sort_by_key(|u| u.at.start);
    out.table_name_uses.sort_by_key(|u| u.at.start);
    out.record_at = out
        .record_uses
        .iter()
        .enumerate()
        .filter_map(|(i, u)| Some((u.at.start, u32::try_from(i).ok()?)))
        .collect();
    out
}

/// The last `.` segment of a written name, with no subscript, and where it
/// starts in the name.
fn written_name(text: &str) -> (usize, &str) {
    let start = text.rfind('.').map_or(0, |i| i + 1);
    let segment = &text[start..];
    let name = segment.split('[').next().unwrap_or(segment);
    (start, name)
}

fn field_uses(
    inp: &Inputs<'_>,
    cache: &mut TableCache,
    except: &FxHashSet<u32>,
    out: &mut Collected,
) {
    for r in inp.scopes.references().iter().filter(|r| r.field) {
        if except.contains(&r.at.start) {
            continue;
        }
        let Some(u) = field_use(inp, cache, r) else {
            continue;
        };
        let Ok(place) = u32::try_from(out.field_uses.len()) else {
            out.dropped = Some(r.at);
            break;
        };
        if out.field_uses.len() >= MAX_FIELD_USES {
            out.dropped = Some(r.at);
            break;
        }
        out.field_at.insert(r.at.start, place);
        out.field_uses.push(u);
    }
}

fn field_use(inp: &Inputs<'_>, cache: &mut TableCache, r: &Reference) -> Option<FieldUse> {
    let buffer = inp.scopes.buffer(r.buffer);
    let info = table_info(&buffer.table, inp.schema, inp.decls, cache).ok()?;
    let text = inp
        .reader
        .source
        .get(r.at.start as usize..r.at.end as usize)?;
    let (from, written) = written_name(text);
    let at = info.field_at(written)?;
    let field = info.spelled[at].clone();
    let start = r.at.start + u32::try_from(from).ok()?;
    let statement = r
        .stmt
        .and_then(|s| statement_span(inp.flow, r.unit, s))
        .unwrap_or(r.at);
    Some(FieldUse {
        unit: r.unit,
        block: r.block,
        buffer: r.buffer,
        table: buffer.table.clone(),
        at: Span {
            start,
            end: start + u32::try_from(written.len()).ok()?,
        },
        statement,
        abbreviated: written.len() < field.len(),
        field,
        access: r.write.map_or(FieldAccess::Read, FieldAccess::Write),
        unread: buffer.unread,
    })
}

/// The reference to a buffer (no field) that starts at `start`.
fn buffer_ref_at(scopes: &FileScopes, start: u32) -> Option<&Reference> {
    let refs = scopes.references();
    let first = refs.partition_point(|r| r.at.start < start);
    refs[first..]
        .iter()
        .take_while(|r| r.at.start == start)
        .find(|r| !r.field)
}

/// How a field list is written between the buffers of a `BUFFER-COPY`.
enum Written {
    All,
    Except(Vec<String>),
    Only(Vec<String>),
}

/// A field list read between two buffers, and the names it skips.
struct Listed {
    written: Written,
    /// The names that OpenEdge ignores (qualified by the target of a
    /// `BUFFER-COPY`), as written without the qualifier.
    ignored: Vec<String>,
}

/// The field list that stands between two offsets: `USING f g` or `EXCEPT f`.
/// `record` is the source buffer as written: `record.f` is the field `f`, and a
/// name qualified by anything else is no name of the list. `ignored` is the
/// target of a `BUFFER-COPY`: OpenEdge skips a name that it qualifies in an
/// `EXCEPT` list (warning 5378). `None` when the list is not understood (it
/// ends at a token that is no known end, or holds a second `EXCEPT` or a name
/// of another record).
fn written_list(
    reader: &Reader<'_>,
    from: u32,
    to: u32,
    record: &str,
    ignored: Option<&str>,
) -> Option<Listed> {
    let toks = reader.toks;
    let first = toks.partition_point(|t| t.start < from);
    let all = || {
        Some(Listed {
            written: Written::All,
            ignored: Vec::new(),
        })
    };
    let Some(head) = toks.get(first).filter(|t| t.start < to) else {
        return all();
    };
    let except = match head.kind {
        Kind::Using => false,
        Kind::Except => true,
        _ => return all(),
    };
    // `TO` and what follows it are not part of the list. Only an `EXCEPT` list
    // skips a name of the target: OpenEdge was not asked about `USING`.
    let list = oxabl_scope::except::except_list_ignoring(
        reader.source,
        first + 1,
        record,
        ignored.filter(|_| except),
        |j| {
            toks.get(j)
                .filter(|t| t.start < to && t.kind != Kind::To)
                .map(|t| (t.kind, t.start as usize, t.end as usize))
        },
    );
    if !list.complete {
        return None;
    }
    let name_of = |n: &std::ops::Range<usize>| written_name(&reader.name(n.start).1).1.to_string();
    let names = list.names.iter().map(name_of).collect();
    Some(Listed {
        written: if except {
            Written::Except(names)
        } else {
            Written::Only(names)
        },
        ignored: list.ignored.iter().map(name_of).collect(),
    })
}

/// The names of a list as the full fields of the source. A name that is no
/// field of the source, or a prefix that two fields share, leaves the list not
/// understood (OpenEdge 12.8.9 refuses the first, R4-05, and reads a name
/// against the source, R4-01 to R4-04). `abbreviations` says whether a unique
/// prefix is a field: `BUFFER-COPY` asked it (R4-01 to R4-04), `BUFFER-COMPARE`
/// did not. With no table for the source the names stay as written.
fn in_source(written: Written, info: Option<&TableInfo>, abbreviations: bool) -> Option<Written> {
    let (Written::Except(names) | Written::Only(names)) = &written else {
        return Some(written);
    };
    let Some(info) = info else {
        return Some(written);
    };
    let full = names
        .iter()
        .map(|n| {
            let at = if abbreviations {
                info.field_at(n)
            } else {
                info.exact_at(n)
            }?;
            Some(info.spelled[at].clone())
        })
        .collect::<Option<Vec<_>>>()?;
    Some(match written {
        Written::Except(_) => Written::Except(full),
        _ => Written::Only(full),
    })
}

/// The names of a list in the table's own spelling, as written when the table
/// has no such field.
fn spelled(info: Option<&TableInfo>, names: &[String]) -> Vec<String> {
    names
        .iter()
        .map(|n| {
            info.and_then(|i| i.field_at(n).map(|at| i.spelled[at].clone()))
                .unwrap_or_else(|| n.clone())
        })
        .collect()
}

fn list_of(written: &Written, info: Option<&TableInfo>) -> FieldList {
    match written {
        Written::All => FieldList::All,
        Written::Except(n) => FieldList::Except(spelled(info, n)),
        Written::Only(n) => FieldList::Only(spelled(info, n)),
    }
}

/// The list between a source and a target buffer, with the source as written;
/// `None` when the list is not understood. A name qualified by the target is
/// skipped when `skip_target` (a `BUFFER-COPY`).
fn list_between(
    inp: &Inputs<'_>,
    [source, target]: [Identifier; 2],
    skip_target: bool,
) -> Option<Listed> {
    let text = inp
        .reader
        .source
        .get(source.span.start as usize..source.span.end as usize)
        .unwrap_or_default();
    let target_text = inp
        .reader
        .source
        .get(target.span.start as usize..target.span.end as usize)
        .unwrap_or_default();
    written_list(
        inp.reader,
        source.span.end,
        target.span.start,
        written_name(text).1,
        skip_target.then(|| written_name(target_text).1),
    )
}

/// The parts of a `BUFFER-COPY` the collection reads.
struct Copy {
    ids: [Identifier; 2],
    assignments: AssignList,
}

fn buffer_copy(
    inp: &Inputs<'_>,
    cache: &mut TableCache,
    out: &mut Collected,
    s: &Statement,
    copy: &Copy,
) {
    let [source, target] = copy.ids;
    let sides = [
        (RecordUseKind::BufferCopySource, source),
        (RecordUseKind::BufferCopyTarget, target),
    ];
    let infos = sides.map(|(_, id)| {
        let r = buffer_ref_at(inp.scopes, id.span.start)?;
        let table = &inp.scopes.buffer(r.buffer).table;
        table_info(table, inp.schema, inp.decls, cache).ok()
    });
    let written = list_between(inp, copy.ids, true).and_then(|listed| {
        // A skipped name must be a field of the target that the model knows.
        let target_has = |n: &String| infos[1].as_deref().is_some_and(|t| t.exact_at(n).is_some());
        if !listed.ignored.iter().all(target_has) {
            return None;
        }
        let skipped = !listed.ignored.is_empty();
        Some(
            match in_source(listed.written, infos[0].as_deref(), true)? {
                // The skipped names were all the list had: it names no field.
                Written::Except(names) if skipped && names.is_empty() => Written::All,
                written => written,
            },
        )
    });
    // A list that is not understood gives no record use, and the unit is
    // unknown: which fields the statement copies is not known.
    let sides = if written.is_some() {
        &sides[..]
    } else {
        out.unread.push(s.span);
        &[]
    };
    let written = written.unwrap_or(Written::All);
    for &(kind, id) in sides {
        if let Some(r) = buffer_ref_at(inp.scopes, id.span.start) {
            let statement = statement_span(inp.flow, r.unit, s.id).unwrap_or(s.span);
            let side = Side { r, statement, kind };
            let fields = match kind {
                RecordUseKind::BufferCopyTarget => {
                    let tables = [infos[0].as_deref(), infos[1].as_deref()];
                    copied_fields(&written, tables, inp, s.span, out)
                }
                _ => list_of(&written, infos[0].as_deref()),
            };
            push_record_fields(inp, out, &side, fields);
        }
    }
    // The scope analysis reads the `ASSIGN` targets as plain references.
    let mut set = Vec::new();
    for pair in inp.pools.assigns(copy.assignments) {
        let start = inp.pools.expr(pair.target).span.start;
        if let Some(&at) = out.field_at.get(&start) {
            out.field_uses[at as usize].access = FieldAccess::Write(UpdateKind::Assign);
            set.push(at);
        }
    }
    if !set.is_empty() {
        out.copy_assigns.insert(target.span.start, set);
    }
}

/// `BUFFER-COMPARE a [USING f ... | EXCEPT f ...] TO b`: OpenEdge reads only
/// the fields that both records have by name (OpenEdge 12.8.9, `R4-14` to
/// `R4-16`), less the `EXCEPT` names or limited to the `USING` names. When a
/// side's table is not known the common fields are not known: the statement is
/// unknown and reads no field.
fn buffer_compare(
    inp: &Inputs<'_>,
    cache: &mut TableCache,
    out: &mut Collected,
    s: &Statement,
    [source, target]: [Identifier; 2],
) {
    let infos = [source, target].map(|id| {
        let r = buffer_ref_at(inp.scopes, id.span.start)?;
        table_info(
            &inp.scopes.buffer(r.buffer).table,
            inp.schema,
            inp.decls,
            cache,
        )
        .ok()
    });
    let (Some(source_info), Some(target_info)) = (infos[0].as_deref(), infos[1].as_deref()) else {
        out.unread.push(s.span);
        return;
    };
    let Some(written) = list_between(inp, [source, target], false)
        .and_then(|listed| in_source(listed.written, Some(source_info), false))
    else {
        out.unread.push(s.span);
        return;
    };
    let common: Vec<&str> = source_info
        .fields
        .iter()
        .filter(|f| target_info.exact_at(f).is_some())
        .map(String::as_str)
        .collect();
    let kept = |f: &str| match &written {
        Written::All => true,
        Written::Except(n) => !n.iter().any(|n| n.eq_ignore_ascii_case(f)),
        Written::Only(n) => n.iter().any(|n| n.eq_ignore_ascii_case(f)),
    };
    let names: Vec<&str> = common.into_iter().filter(|f| kept(f)).collect();
    for (id, info) in [(source, source_info), (target, target_info)] {
        if let Some(r) = buffer_ref_at(inp.scopes, id.span.start) {
            let statement = statement_span(inp.flow, r.unit, s.id).unwrap_or(s.span);
            let kind = RecordUseKind::BufferCompare;
            // Each side names the fields in its own spelling.
            let fields = names
                .iter()
                .filter_map(|n| info.exact_at(n).map(|at| info.spelled[at].clone()))
                .collect();
            push_record_fields(
                inp,
                out,
                &Side { r, statement, kind },
                FieldList::Only(fields),
            );
        }
    }
}

/// One buffer name of a whole-record statement.
struct Side<'r> {
    r: &'r Reference,
    statement: Span,
    kind: RecordUseKind,
}

fn push_record(
    inp: &Inputs<'_>,
    cache: &mut TableCache,
    out: &mut Collected,
    side: &Side<'_>,
    written: &Written,
) {
    let table = &inp.scopes.buffer(side.r.buffer).table;
    let info = table_info(table, inp.schema, inp.decls, cache).ok();
    push_record_fields(inp, out, side, list_of(written, info.as_deref()));
}

fn push_record_fields(inp: &Inputs<'_>, out: &mut Collected, side: &Side<'_>, fields: FieldList) {
    let r = side.r;
    out.record_uses.push(RecordUse {
        unit: r.unit,
        block: r.block,
        buffer: r.buffer,
        table: inp.scopes.buffer(r.buffer).table.clone(),
        at: r.at,
        statement: side.statement,
        kind: side.kind,
        fields,
        unread: inp.scopes.buffer(r.buffer).unread,
    });
}

/// The fields of the target that a `BUFFER-COPY` writes. The copy goes by
/// name: a target field that the source does not have keeps its value. A list
/// that every target field of it is in the source gives is kept as written.
/// With a schema and a source that the model does not know, the copy writes
/// no field that is known, and the statement is an unknown of its unit.
fn copied_fields(
    written: &Written,
    [source, target]: [Option<&TableInfo>; 2],
    inp: &Inputs<'_>,
    statement: Span,
    out: &mut Collected,
) -> FieldList {
    let (Some(target), Some(source)) = (target, source) else {
        if source.is_none() && target.is_some() && inp.schema.is_some() {
            out.unread.push(statement);
            return FieldList::Only(Vec::new());
        }
        return list_of(written, target);
    };
    // The names are fields of the source (the caller checked); the copy goes
    // by the full name, so each is the target field of that name, if any.
    let named = |names: &[String]| -> Vec<usize> {
        let mut at: Vec<usize> = names
            .iter()
            .filter_map(|n| target.exact_at(&source.fields[source.exact_at(n)?]))
            .collect();
        at.sort_unstable();
        at.dedup();
        at
    };
    let candidates: Vec<usize> = match written {
        Written::All => (0..target.fields.len()).collect(),
        Written::Except(names) => {
            let left_out = named(names);
            (0..target.fields.len())
                .filter(|i| !left_out.contains(i))
                .collect()
        }
        Written::Only(names) => named(names),
    };
    let in_source: FxHashSet<&str> = source.fields.iter().map(String::as_str).collect();
    let copied: Vec<usize> = candidates
        .iter()
        .copied()
        .filter(|&i| in_source.contains(target.fields[i].as_str()))
        .collect();
    if copied.len() == candidates.len() {
        return list_of(written, Some(target));
    }
    FieldList::Only(copied.iter().map(|&i| target.spelled[i].clone()).collect())
}

/// `RAW-TRANSFER [BUFFER|FIELD] a TO [BUFFER|FIELD] b`: a side that is not a
/// buffer of the file is left unread, and the unit shows it.
fn raw_transfer(inp: &Inputs<'_>, cache: &mut TableCache, s: &Statement, out: &mut Collected) {
    let reader = inp.reader;
    let Some(head) = reader.at(s.span.start) else {
        return;
    };
    if reader.toks[head].kind != Kind::RawTransfer {
        return;
    }
    let (source, next) = raw_side(inp, head + 1);
    let to = next.filter(|&i| reader.toks.get(i).is_some_and(|t| t.kind == Kind::To));
    let target = to.map(|i| raw_side(inp, i + 1).0);
    let sides = [
        (RecordUseKind::RawTransferSource, Some(source)),
        (RecordUseKind::RawTransferTarget, target),
    ];
    for (kind, side) in sides {
        match side.flatten() {
            Some(r) => {
                let statement = statement_span(inp.flow, r.unit, s.id).unwrap_or(s.span);
                let side = Side { r, statement, kind };
                push_record(inp, cache, out, &side, &Written::All);
            }
            None => out.unread.push(s.span),
        }
    }
}

/// One side of a `RAW-TRANSFER`: its buffer, when the side is a buffer of the
/// file, and the token after it.
fn raw_side<'a>(inp: &Inputs<'a>, at: usize) -> (Option<&'a Reference>, Option<usize>) {
    let reader = inp.reader;
    let Some(first) = reader.toks.get(at) else {
        return (None, None);
    };
    let (is_field, name) = match first.kind {
        Kind::Field => (true, at + 1),
        Kind::Buffer => (false, at + 1),
        _ => (false, at),
    };
    if name >= reader.toks.len() {
        return (None, None);
    }
    let (end, _) = reader.name(name);
    let buffer = if is_field {
        None
    } else {
        buffer_ref_at(inp.scopes, reader.toks[name].start)
    };
    (buffer, Some(end))
}

/// A statement that names a whole record: `EXPORT`, `IMPORT`, `UPDATE`,
/// `SET` and `INSERT` of a record, the screen form of `ASSIGN`, and a record
/// that is an item of `DISPLAY`.
struct RecordStatement<'r> {
    r: &'r Reference,
    statement: Span,
    kind: RecordUseKind,
    /// The names after `EXCEPT` and where each starts, when the record has a
    /// list.
    except: Option<ExceptRead>,
}

/// The record names of the statements that name a whole record, once for each
/// statement and buffer.
fn record_statements<'r>(
    inp: &Inputs<'r>,
    cache: &mut TableCache,
    display_records: &FxHashSet<(u32, u32)>,
) -> Vec<RecordStatement<'r>> {
    let mut found = Vec::new();
    // The buffers already named by the statement that starts at `.0`: the
    // references of one statement follow each other in the list.
    let mut seen: (u32, Vec<usize>) = (u32::MAX, Vec::new());
    for r in inp.scopes.references().iter().filter(|r| !r.field) {
        let Some(stmt) = r.stmt else {
            continue;
        };
        let Some(statement) = statement_span(inp.flow, r.unit, stmt) else {
            continue;
        };
        let Some(head) = inp.reader.at(statement.start) else {
            continue;
        };
        let kind = match inp.reader.toks[head].kind {
            Kind::Export => RecordUseKind::Export,
            Kind::Import => RecordUseKind::Import,
            Kind::Update | Kind::Set | Kind::Insert => RecordUseKind::Input,
            // A buffer name inside an expression of an `ASSIGN` is no record
            // that the statement assigns.
            Kind::Assign if r.write == Some(UpdateKind::Assign) => RecordUseKind::Input,
            // Only a name that is a whole item of the list: `RECID(b)` and
            // `AVAILABLE b` display no field of `b`.
            Kind::Display if display_records.contains(&(r.at.start, r.at.end)) => {
                RecordUseKind::Display
            }
            _ => continue,
        };
        if seen.0 != statement.start {
            seen = (statement.start, Vec::new());
        }
        if seen.1.contains(&r.buffer.index()) {
            continue;
        }
        seen.1.push(r.buffer.index());
        found.push(RecordStatement {
            r,
            statement,
            kind,
            except: except_list(inp.reader, r.at.start).map(|mut list| {
                // A name that is no field of a table the model knows is not
                // understood either: the list is not complete.
                let table = &inp.scopes.buffer(r.buffer).table;
                if let Ok(info) = table_info(table, inp.schema, inp.decls, cache) {
                    list.complete &= list.names.iter().all(|(_, n)| info.field_at(n).is_some());
                }
                list
            }),
        });
    }
    found
}

/// The places of the names that are a whole item of a `DISPLAY` list.
fn display_records(inp: &Inputs<'_>) -> FxHashSet<(u32, u32)> {
    let mut items = FxHashSet::default();
    walk(inp.pools, inp.pools.stmts(inp.program), &mut |s| {
        if let StatementKind::Display { items: list, .. } = &s.kind {
            for item in list {
                let span = inp.pools.expr(item.expression).span;
                items.insert((span.start, span.end));
            }
        }
    });
    items
}

/// The `EXCEPT` list that follows the record name starting at `at`: each name
/// as written (the last segment) and where it starts. The list ends where
/// `oxabl_scope::except::except_list` says; `complete` is false when it ends
/// at a token that is no known end.
struct ExceptRead {
    names: Vec<(u32, String)>,
    complete: bool,
}

fn except_list(reader: &Reader<'_>, at: u32) -> Option<ExceptRead> {
    let first = reader.at(at)?;
    let (i, written) = reader.name(first);
    if reader.toks.get(i)?.kind != Kind::Except {
        return None;
    }
    let record = written_name(&written).1;
    let list = oxabl_scope::except::except_list(reader.source, i + 1, record, |j| {
        reader
            .toks
            .get(j)
            .map(|t| (t.kind, t.start as usize, t.end as usize))
    });
    let names = list
        .names
        .iter()
        .map(|n| {
            let (_, written) = reader.name(n.start);
            let name = written_name(&written).1.to_string();
            (reader.toks[n.start].start, name)
        })
        .collect();
    Some(ExceptRead {
        names,
        complete: list.complete,
    })
}

fn whole_records(
    inp: &Inputs<'_>,
    cache: &mut TableCache,
    statements: &[RecordStatement<'_>],
    out: &mut Collected,
) {
    for s in statements {
        let written = match &s.except {
            // Which fields the statement leaves out is not known: it gives no
            // record use, and the unit is unknown.
            Some(e) if !e.complete => {
                out.unread.push(s.statement);
                continue;
            }
            Some(e) => Written::Except(e.names.iter().map(|(_, n)| n.clone()).collect()),
            None => Written::All,
        };
        let side = Side {
            r: s.r,
            statement: s.statement,
            kind: s.kind,
        };
        push_record(inp, cache, out, &side, &written);
    }
}

/// The use that `text` at `at` writes of the database table of its buffer.
fn table_name_use(
    inp: &Inputs<'_>,
    unit: oxabl_flow::UnitId,
    at: Span,
    text: &str,
    table: &Table,
) -> Option<TableNameUse> {
    let Table::Database {
        name, database, id, ..
    } = table
    else {
        return None;
    };
    let (from, written) = written_name(text);
    // The text is the name, or an abbreviation of it.
    if !oxabl_schema::fold_atom(name).starts_with(&*oxabl_schema::fold_atom(written)) {
        return None;
    }
    let start = at.start + u32::try_from(from).ok()?;
    let abbreviated = written.len() < name.len();
    let unsure = if abbreviated && database.is_some() {
        Spelling::Qualified
    } else {
        Spelling::Plain
    };
    Some(TableNameUse {
        unit,
        at: Span {
            start,
            end: start + u32::try_from(written.len()).ok()?,
        },
        table: name.clone(),
        database: database.clone(),
        id: *id,
        abbreviated,
        spelling: inp.scopes.spelling_at(start).unwrap_or(unsure),
    })
}

/// Whether the table of a buffer is a database table. The scope analysis
/// resolves an abbreviation to its table, so a name that it leaves unknown is
/// ambiguous, or not in the schema, or may be defined in a part of the file
/// that is not shown: it is no table name of the schema.
fn names_database_table(table: &Table) -> bool {
    table.is_database()
}

/// A written name that is a name of the table of its buffer: letters, digits
/// and the characters of an ABL name, with dots between the parts.
fn plain_name(text: &str) -> bool {
    !text.is_empty()
        && text
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '.' | '#' | '$' | '%' | '&'))
}

/// The table of a default buffer, in each read that names it.
fn read_tables(inp: &Inputs<'_>, out: &mut Collected) {
    for read in inp.scopes.reads() {
        let Some(b) = read.buffer else {
            continue;
        };
        let default = inp.scopes.buffer(b).kind == BufferKind::Default;
        if !default || !names_database_table(&read.table) {
            continue;
        }
        let Some(text) = inp
            .reader
            .source
            .get(read.at.start as usize..read.at.end as usize)
        else {
            continue;
        };
        out.table_name_uses
            .extend(table_name_use(inp, read.unit, read.at, text, &read.table));
    }
}

/// The `FOR t` of a `DEFINE BUFFER`, when the buffer is one of a database
/// table: the scope analysis knows what `t` is (a temp-table of that name wins
/// over a table that it abbreviates).
fn defined_table(
    inp: &Inputs<'_>,
    defined: &FxHashMap<u32, usize>,
    name: Identifier,
    table: Identifier,
    out: &mut Collected,
) {
    let Some(unit) = crate::locate(inp.flow, table.span.start).map(|(u, _)| u) else {
        return;
    };
    let Some(&buffer) = defined.get(&name.span.start) else {
        return;
    };
    let text = inp.pools.ident(table);
    let of = &inp.scopes.buffers()[buffer].table;
    out.table_name_uses
        .extend(table_name_use(inp, unit, table.span, text, of));
}

/// The abbreviated table names that no read starts: the qualifier of a field
/// of a default buffer (`custo.CustName`), and the buffer of a `CREATE`,
/// `DELETE` or other statement that names a record. A buffer that the file
/// defines is named by its own name, which is no table name.
fn named_tables(inp: &Inputs<'_>, out: &mut Collected) {
    let reads: FxHashSet<u32> = inp.scopes.reads().iter().map(|r| r.at.start).collect();
    for r in inp.scopes.references() {
        let buffer = inp.scopes.buffer(r.buffer);
        if buffer.kind != BufferKind::Default || !names_database_table(&buffer.table) {
            continue;
        }
        let Some(text) = inp
            .reader
            .source
            .get(r.at.start as usize..r.at.end as usize)
        else {
            continue;
        };
        let (at, name) = if r.field {
            // The part before the last `.` of `t.f` or `db.t.f`.
            let Some(dot) = text.rfind('.') else {
                continue;
            };
            let end = r.at.start + u32::try_from(dot).unwrap_or(u32::MAX);
            (
                Span {
                    start: r.at.start,
                    end,
                },
                &text[..dot],
            )
        } else if reads.contains(&r.at.start) {
            continue;
        } else {
            (r.at, text)
        };
        if !plain_name(name) {
            continue;
        }
        // A name written in full is no use to report, and there are many.
        out.table_name_uses
            .extend(table_name_use(inp, r.unit, at, name, &buffer.table).filter(|t| t.abbreviated));
    }
}

/// The fields of its own table that the criteria in tokens `criteria` name, in
/// the table's spelling, each once: a name qualified by the buffer, or a bare
/// word that is the exact name of a field that no declaration hides.
pub(crate) fn own_fields(
    ctx: &crate::select::Context<'_>,
    info: &TableInfo,
    criteria: std::ops::Range<usize>,
) -> Vec<String> {
    let toks = ctx.reader.toks;
    let mut seen = vec![false; info.fields.len()];
    let mut found: Vec<usize> = Vec::new();
    let mut i = criteria.start;
    while i < criteria.end.min(toks.len()) {
        if toks[i].kind != Kind::Identifier || ctx.is_member(i) {
            i += 1;
            continue;
        }
        let (end, _) = ctx.reader.name(i);
        let at = ctx
            .own_field(i..end)
            .and_then(|folded| info.exact_at(&folded));
        if let Some(at) = at.filter(|&at| !std::mem::replace(&mut seen[at], true)) {
            found.push(at);
        }
        i = end.max(i + 1);
    }
    found
        .into_iter()
        .map(|at| info.spelled[at].clone())
        .collect()
}

/// Where the fields of a read are named: its record phrase, and the `BY`
/// fields of the statement when the phrase is the first of it.
pub(crate) struct ReadSpan {
    pub buffer: Option<BufferId>,
    pub from: u32,
    pub phrase_end: u32,
    /// The end of the header, for the first phrase of a statement.
    pub by_end: Option<u32>,
}

impl Collected {
    /// The fields of its own buffer that a read names in its phrase (the
    /// `WHERE` fields, and the `BY` fields of the first phrase).
    pub fn read_set(&self, reader: &Reader<'_>, span: &ReadSpan) -> FieldSet {
        let mut set = FieldSet::default();
        let Some(buffer) = span.buffer else {
            return set;
        };
        let end = span.by_end.unwrap_or(span.phrase_end).max(span.phrase_end);
        let first = self.field_uses.partition_point(|u| u.at.start < span.from);
        let mut seen: rustc_hash::FxHashSet<&str> = rustc_hash::FxHashSet::default();
        for u in self.field_uses[first..]
            .iter()
            .take_while(|u| u.at.start < end)
            .filter(|u| u.buffer == buffer && u.access == FieldAccess::Read)
        {
            let by = u.at.start >= span.phrase_end
                && reader.at(u.at.start).is_some_and(|i| reader.after_by(i));
            if (u.at.start < span.phrase_end || by) && seen.insert(u.field.as_str()) {
                set.read.push(u.field.clone());
            }
        }
        set
    }

    /// The fields a write shows: the one field of an assignment, the list of
    /// a `BUFFER-COPY`, or the whole record.
    pub fn write_set(&self, scopes: &FileScopes, kind: UpdateKind, at: Span) -> FieldSet {
        let mut set = FieldSet::default();
        let field = self
            .field_at
            .get(&at.start)
            .map(|&i| &self.field_uses[i as usize]);
        let record = self
            .record_at
            .get(&at.start)
            .map(|&i| &self.record_uses[i as usize]);
        match (kind, field, record) {
            (UpdateKind::Assign | UpdateKind::Input, Some(u), _) => {
                set.written.push(u.field.clone());
            }
            (UpdateKind::BufferCopy, _, Some(r)) => match &r.fields {
                FieldList::Only(names) => {
                    set.written.clone_from(names);
                    for &i in self.copy_assigns.get(&at.start).into_iter().flatten() {
                        let f = &self.field_uses[i as usize].field;
                        if !set.written.contains(f) {
                            set.written.push(f.clone());
                        }
                    }
                }
                FieldList::All => set.all_written = true,
                FieldList::Except(names) => {
                    set.all_written = true;
                    set.except.clone_from(names);
                }
            },
            (UpdateKind::Input, None, Some(r)) => {
                set.all_written = true;
                if let FieldList::Except(names) = &r.fields {
                    set.except.clone_from(names);
                }
            }
            // `ASSIGN customer.`: the screen form names the record.
            (UpdateKind::Assign, None, record) => {
                set.all_written = buffer_ref_at(scopes, at.start).is_some();
                if let (true, Some(FieldList::Except(names))) =
                    (set.all_written, record.map(|r| &r.fields))
                {
                    set.except.clone_from(names);
                }
            }
            _ => {}
        }
        set
    }
}
