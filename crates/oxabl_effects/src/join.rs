//! Join conditions: the comparisons of a record phrase that name a field of
//! another buffer. Index selection ignores them; the relations between
//! tables and join completion read them.

use std::ops::Range;

use oxabl_ast::Span;
use oxabl_lexer::Kind;
use oxabl_scope::{BufferId, FileScopes};
use rustc_hash::FxHashMap;

use oxabl_scope::RecordRead;

use crate::model::{Join, JoinKind, JoinOp};
use crate::phrase::{Phrase, Reader};
use crate::select::{Comparison, Context};
use crate::{Env, TableCache, last, of_fields, of_sides, phrase_context, table_info};

/// A phrase nests at most this deep before the reader gives up on it.
const MAX_DEPTH: u32 = 64;

/// What names a buffer in the file.
pub(crate) struct JoinEnv {
    /// Folded buffer name to its buffer; `None` when two buffers of the file
    /// share the name.
    by_name: FxHashMap<String, Option<BufferId>>,
    /// Where the scope analysis resolved a bare word to a field, and of which
    /// buffer.
    field_buffers: FxHashMap<u32, BufferId>,
}

impl JoinEnv {
    pub fn new(scopes: &FileScopes) -> JoinEnv {
        let mut by_name: FxHashMap<String, Option<BufferId>> = FxHashMap::default();
        for b in scopes.buffers() {
            let name = crate::last(&b.name).to_ascii_lowercase();
            by_name
                .entry(name)
                .and_modify(|slot| {
                    if *slot != Some(b.id) {
                        *slot = None;
                    }
                })
                .or_insert(Some(b.id));
        }
        let field_buffers = scopes
            .references()
            .iter()
            .filter(|r| r.field)
            .map(|r| (r.at.start, r.buffer))
            .collect();
        JoinEnv {
            by_name,
            field_buffers,
        }
    }
}

/// A condition that compares a field of the phrase's table with a field of
/// another buffer, before the names are looked up in the tables.
#[derive(Debug)]
pub(crate) struct RawJoin {
    /// The phrase's field, folded.
    pub own: String,
    pub buffer: BufferId,
    /// The other buffer's name as written; `None` for a bare word.
    pub qualifier: Option<String>,
    /// The other field as written.
    pub field: String,
    pub op: JoinOp,
    pub at: Span,
    pub conjunct: bool,
}

fn join_op(k: Kind) -> Option<JoinOp> {
    Some(match k {
        Kind::Equals | Kind::Eq => JoinOp::Eq,
        Kind::NotEqual | Kind::Ne => JoinOp::Ne,
        Kind::LessThan | Kind::Lt => JoinOp::Lt,
        Kind::LessThanOrEqual | Kind::Le => JoinOp::Le,
        Kind::GreaterThan | Kind::Gt => JoinOp::Gt,
        Kind::GreaterThanOrEqual | Kind::Ge => JoinOp::Ge,
        Kind::Begins => JoinOp::Begins,
        Kind::Matches => JoinOp::Matches,
        _ => return None,
    })
}

/// The operator seen from the other side: `a < b` is `b > a`.
fn flipped(op: JoinOp) -> Option<JoinOp> {
    Some(match op {
        JoinOp::Eq | JoinOp::Ne => op,
        JoinOp::Lt => JoinOp::Gt,
        JoinOp::Le => JoinOp::Ge,
        JoinOp::Gt => JoinOp::Lt,
        JoinOp::Ge => JoinOp::Le,
        // `a BEGINS b` and `a MATCHES b` are not symmetric.
        JoinOp::Begins | JoinOp::Matches => return None,
    })
}

/// A field of another buffer, as a side of a comparison.
struct Other {
    buffer: BufferId,
    qualifier: Option<String>,
    field: String,
}

/// What a walk over the criteria of one phrase compares names with.
struct Walk<'a> {
    env: &'a JoinEnv,
    /// The phrase's own buffer.
    own: Option<BufferId>,
}

/// Where a part of the criteria stands.
#[derive(Clone, Copy)]
struct Part {
    /// Every `AND` above it is a top-level one.
    conjunct: bool,
    depth: u32,
}

impl Context<'_> {
    /// The joins of the criteria in tokens `r`. `own` is the phrase's buffer.
    pub fn joins(&self, env: &JoinEnv, own: Option<BufferId>, r: Range<usize>) -> Vec<RawJoin> {
        let mut out = Vec::new();
        let walk = Walk { env, own };
        let top = Part {
            conjunct: true,
            depth: 0,
        };
        self.join_part(&walk, r, top, &mut out);
        out
    }

    fn join_part(&self, walk: &Walk<'_>, r: Range<usize>, at: Part, out: &mut Vec<RawJoin>) {
        let toks = self.reader.toks;
        if r.is_empty() || at.depth >= MAX_DEPTH {
            return;
        }
        let deeper = Part {
            depth: at.depth + 1,
            ..at
        };
        let ors = self.split(r.clone(), Kind::Or);
        if ors.len() > 1 {
            let branch = Part {
                conjunct: false,
                ..deeper
            };
            for part in ors {
                self.join_part(walk, part, branch, out);
            }
            return;
        }
        let ands = self.split(r.clone(), Kind::And);
        if ands.len() > 1 {
            for part in ands {
                self.join_part(walk, part, deeper, out);
            }
            return;
        }
        if toks[r.start].kind == Kind::Not {
            return;
        }
        if toks[r.start].kind == Kind::LeftParen && self.closing(r.start) == Some(r.end - 1) {
            self.join_part(walk, r.start + 1..r.end - 1, deeper, out);
            return;
        }
        self.join_leaf(walk, r, at.conjunct, out);
    }

    fn join_leaf(&self, walk: &Walk<'_>, r: Range<usize>, conjunct: bool, out: &mut Vec<RawJoin>) {
        let toks = self.reader.toks;
        let Comparison::At(at, kind) = self.comparison(r.clone()) else {
            return;
        };
        let Some(op) = join_op(kind) else {
            return;
        };
        let (lhs, rhs) = (r.start..at, at + 1..r.end);
        let span = Span {
            start: toks[r.start].start,
            end: toks[r.end - 1].end,
        };
        let found = match (
            self.join_own_field(walk, lhs.clone()),
            self.other(walk, rhs.clone()),
        ) {
            (Some(f), Some(o)) => Some((f, o, op)),
            _ => match (self.other(walk, lhs), self.join_own_field(walk, rhs)) {
                (Some(o), Some(f)) => flipped(op).map(|op| (f, o, op)),
                _ => None,
            },
        };
        if let Some((own_field, o, op)) = found {
            out.push(RawJoin {
                own: own_field,
                buffer: o.buffer,
                qualifier: o.qualifier,
                field: o.field,
                op,
                at: span,
                conjunct,
            });
        }
    }

    /// The field of the phrase's table that tokens `r` name: [`own_field`], or
    /// a field with a qualifier that abbreviates the table (AB07), which the
    /// scope analysis resolved to the phrase's own buffer.
    ///
    /// [`own_field`]: Context::own_field
    fn join_own_field(&self, walk: &Walk<'_>, r: Range<usize>) -> Option<String> {
        if let Some(field) = self.own_field(r.clone()) {
            return Some(field);
        }
        let own = walk.own?;
        if r.is_empty() {
            return None;
        }
        let (end, name) = self.reader.name(r.start);
        let (q, f) = name.rsplit_once('.')?;
        let folded = crate::last(q).to_ascii_lowercase();
        let resolved = walk.env.field_buffers.get(&self.reader.toks[r.start].start);
        if end != r.end || self.variables.contains(&folded) || resolved != Some(&own) {
            return None;
        }
        self.table.field(f).map(str::to_string)
    }

    /// The field of another buffer that tokens `r` name, when they are one
    /// name and nothing else.
    fn other(&self, walk: &Walk<'_>, r: Range<usize>) -> Option<Other> {
        let toks = self.reader.toks;
        if r.is_empty() || toks[r.start].kind != Kind::Identifier || self.is_member(r.start) {
            return None;
        }
        let (end, name) = self.reader.name(r.start);
        if end != r.end {
            return None;
        }
        match name.rsplit_once('.') {
            Some((q, f)) => {
                let buffer = self.other_buffer(walk, q, toks[r.start].start)?;
                Some(Other {
                    buffer,
                    qualifier: Some(crate::last(q).to_string()),
                    field: f.to_string(),
                })
            }
            None => {
                let buffer = *walk.env.field_buffers.get(&toks[r.start].start)?;
                (Some(buffer) != walk.own).then_some(Other {
                    buffer,
                    qualifier: None,
                    field: name,
                })
            }
        }
    }

    /// The buffer a qualifier names, when it is a buffer of the file other
    /// than the phrase's own and no variable of that name hides it. The
    /// qualifier at `start` is what the scope analysis resolved it to, so an
    /// abbreviation of a table name is its buffer (AB07); a qualifier that the
    /// scope analysis did not resolve is read by name.
    fn other_buffer(&self, walk: &Walk<'_>, q: &str, start: u32) -> Option<BufferId> {
        let folded = crate::last(q).to_ascii_lowercase();
        if self.own_qualifier(q, start) || self.variables.contains(&folded) {
            return None;
        }
        let buffer = match walk.env.field_buffers.get(&start) {
            Some(&b) => b,
            None => (*walk.env.by_name.get(&folded)?)?,
        };
        (Some(buffer) != walk.own).then_some(buffer)
    }
}

/// What the joins of one read are found from.
pub(crate) struct ReadJoins<'a> {
    pub read: &'a RecordRead,
    pub phrase: &'a Phrase,
    pub reader: &'a Reader<'a>,
    pub env: Env<'a>,
    pub joins: &'a JoinEnv,
}

/// The joins of a read: its `OF` phrase and the comparisons of its `WHERE`
/// with a field of another buffer, in source order. A side whose table may be
/// a record of an unread superclass gives none: it may not be a table of the
/// schema.
pub(crate) fn read_joins(site: &ReadJoins<'_>, cache: &mut TableCache) -> Vec<Join> {
    if site.read.unread {
        return Vec::new();
    }
    let Env {
        scopes,
        schema,
        decls,
    } = site.env;
    let own = site.read.buffer;
    let Ok(own_info) = table_info(&site.read.table, schema, decls, cache) else {
        return Vec::new();
    };
    let mut out = of_joins(site, cache);
    if let Some(criteria) = site.phrase.criteria.clone() {
        let ctx = phrase_context(site.read, &own_info, site.reader, decls);
        for raw in ctx.joins(site.joins, own, criteria) {
            let other = scopes.buffer(raw.buffer);
            if other.unread {
                continue;
            }
            let Ok(other_info) = table_info(&other.table, schema, decls, cache) else {
                continue;
            };
            let (Some(a), Some(b)) = (own_info.field_at(&raw.own), other_info.field_at(&raw.field))
            else {
                continue;
            };
            out.push(Join {
                field: own_info.spelled[a].clone(),
                other_buffer: raw
                    .qualifier
                    .unwrap_or_else(|| last(&other.name).to_string()),
                other_table: other.table.clone(),
                other_field: other_info.spelled[b].clone(),
                op: raw.op,
                kind: JoinKind::Where,
                at: raw.at,
                conjunct: raw.conjunct,
            });
        }
    }
    out.sort_by_key(|j| j.at.start);
    out
}

/// One join for each field the `OF` phrase matches.
fn of_joins(site: &ReadJoins<'_>, cache: &mut TableCache) -> Vec<Join> {
    let (Some(of), Some(at)) = (&site.phrase.of, site.phrase.of_at) else {
        return Vec::new();
    };
    let Ok(sides) = of_sides(&site.env, site.read, (of.0, &of.1), cache) else {
        return Vec::new();
    };
    let Some(fields) = of_fields(&sides) else {
        return Vec::new();
    };
    let other = site.env.scopes.buffer(sides.other);
    if other.unread {
        return Vec::new();
    }
    fields
        .iter()
        .filter_map(|f| {
            let (a, b) = (sides.own_info.field_at(f)?, sides.other_info.field_at(f)?);
            Some(Join {
                field: sides.own_info.spelled[a].clone(),
                other_buffer: last(&of.1).to_string(),
                other_table: other.table.clone(),
                other_field: sides.other_info.spelled[b].clone(),
                op: JoinOp::Eq,
                kind: JoinKind::Of,
                at,
                conjunct: true,
            })
        })
        .collect()
}
