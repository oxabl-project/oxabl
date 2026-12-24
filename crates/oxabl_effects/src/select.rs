//! Index selection for one search (section 8.2): the `WHERE` criteria as
//! matches on fields, then the compiler's choice among the table's indexes.

use oxabl_scope::BufferId;
use std::ops::Range;
use std::sync::Arc;

use oxabl_lexer::Kind;
use oxabl_schema::{EffectiveIndex, EffectiveTable};

use crate::model::{
    Access, IndexChoice, IndexPart, IndexReason, IndexUnknown, Negation, NegationGain,
    NegationKind, RowidKey, SortKey, TieBreak, UseIndexFault,
};
use crate::phrase::{Phrase, Reader};

/// One index of a table, with folded component names.
#[derive(Debug, Clone)]
pub(crate) struct Idx {
    pub name: String,
    pub unique: bool,
    pub primary: bool,
    pub word: bool,
    pub inactive: bool,
    pub components: Vec<String>,
    /// The components with their direction, shared by every choice of the
    /// index so that a search copies no name.
    pub parts: Arc<[IndexPart]>,
}

/// The fields and indexes of a table, folded.
#[derive(Debug, Clone, Default)]
pub(crate) struct TableInfo {
    /// The folded field names, shared with the facts of each search.
    pub fields: Vec<Arc<str>>,
    /// The table's own spelling of each field, in the order of `fields`.
    pub spelled: Vec<String>,
    /// The place of each folded field name in `fields`, for an exact name.
    exact: rustc_hash::FxHashMap<String, usize>,
    pub indexes: Vec<Idx>,
}

impl TableInfo {
    pub fn from_schema(t: &oxabl_schema::Table) -> TableInfo {
        EffectiveTable::from_schema(t).into()
    }

    /// The place of the field that a name spells in full, in any case.
    pub fn exact_at(&self, name: &str) -> Option<usize> {
        self.exact.get(&name.to_ascii_lowercase()).copied()
    }

    /// The place of the field a name means: exact, else a unique prefix.
    pub fn field_at(&self, name: &str) -> Option<usize> {
        let folded = name.to_ascii_lowercase();
        if let Some(&i) = self.exact.get(&folded) {
            return Some(i);
        }
        let mut it = self
            .fields
            .iter()
            .enumerate()
            .filter(|(_, f)| f.starts_with(&folded));
        match (it.next(), it.next()) {
            (Some((i, _)), None) => Some(i),
            _ => None,
        }
    }

    /// The folded field a name means: exact, else a unique prefix.
    pub fn field(&self, name: &str) -> Option<&str> {
        self.field_at(name).map(|i| &*self.fields[i])
    }
}

impl From<EffectiveTable> for TableInfo {
    fn from(table: EffectiveTable) -> TableInfo {
        let mut fields: Vec<Arc<str>> = Vec::with_capacity(table.fields.len());
        let mut exact = rustc_hash::FxHashMap::default();
        for (i, f) in table.fields.iter().enumerate() {
            let folded = f.to_ascii_lowercase();
            fields.push(Arc::from(folded.as_str()));
            exact.entry(folded).or_insert(i);
        }
        TableInfo {
            fields,
            exact,
            spelled: table.fields,
            indexes: table
                .indexes
                .into_iter()
                .map(|i| {
                    let components: Vec<String> =
                        i.fields.iter().map(|f| f.to_ascii_lowercase()).collect();
                    let parts = components
                        .iter()
                        .zip(&i.descending)
                        .map(|(field, &descending)| IndexPart {
                            field: field.clone(),
                            descending,
                        })
                        .collect();
                    Idx {
                        name: i.name,
                        unique: i.unique,
                        primary: i.primary,
                        word: i.word,
                        inactive: i.inactive,
                        components,
                        parts,
                    }
                })
                .collect(),
        }
    }
}

impl From<TableInfo> for EffectiveTable {
    fn from(table: TableInfo) -> EffectiveTable {
        EffectiveTable {
            fields: table.spelled,
            indexes: table
                .indexes
                .into_iter()
                .map(|i| EffectiveIndex {
                    name: i.name,
                    primary: i.primary,
                    unique: i.unique,
                    word: i.word,
                    inactive: i.inactive,
                    fields: i.components,
                    descending: i.parts.iter().map(|p| p.descending).collect(),
                })
                .collect(),
        }
    }
}

/// How a criterion can bracket a component.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Match {
    Equality,
    Range,
    Contains,
}

/// The criteria as a tree of `AND`, `OR` and leaves.
#[derive(Debug)]
enum Tree {
    And(Vec<Tree>),
    Or(Vec<Tree>),
    /// A field of the phrase's table and how it is compared.
    Leaf(Arc<str>, Match),
    /// `ROWID(b) = ...` or `RECID(b) = ...`.
    Rowid(RowidKey),
    /// `NOT f` or `f <> c` for a field `f` of the phrase's table and a logical
    /// constant `c`: it brackets nothing (OpenEdge 12.8.9 reads the whole
    /// index, `WHOLE-INDEX` of the XREF).
    Negated(Negation),
    /// Anything else: brackets nothing.
    Other,
}

/// The comparison operator of a leaf.
pub(crate) enum Comparison {
    /// An operator at token `.0` of kind `.1`.
    At(usize, Kind),
    /// No operator: a bare field, or any other expression.
    Bare,
    /// Several operators, or a conditional: brackets nothing.
    Other,
}

/// What the criteria refer to: the phrase's buffer and the names that are not
/// fields.
pub(crate) struct Context<'a> {
    pub reader: &'a Reader<'a>,
    /// The buffer name as written in the phrase (last segment compared).
    pub buffer: &'a str,
    pub table: &'a TableInfo,
    /// Names declared as variables or parameters (folded): they win over
    /// fields.
    pub variables: &'a rustc_hash::FxHashSet<String>,
    /// Names of the buffers of the file (folded): a buffer name in a function
    /// such as `RECID(b)` is a value unless it is the phrase's own buffer.
    pub buffers: &'a rustc_hash::FxHashSet<String>,
    /// The file may use names that it does not declare: an include file read
    /// on its own (the variables of the includer) or a class with a base
    /// class (its members). Such a name wins over a field of the table (S11).
    pub hidden_names: bool,
    /// The buffers (folded) that are a database table.
    pub database_buffers: &'a rustc_hash::FxHashSet<String>,
    /// Where the scope analysis resolved a bare word to a field of some
    /// buffer.
    pub field_refs: &'a rustc_hash::FxHashSet<u32>,
    /// Where the scope analysis resolved a name to a buffer, and whether that
    /// is a database table; empty in a schema of one database.
    pub buffer_at: &'a rustc_hash::FxHashMap<u32, (BufferId, bool)>,
    /// The buffer of the phrase; `None` for a `CAN-FIND`, which reads its own.
    pub own: Option<BufferId>,
    /// Set when a comparison names a word that is neither a field of the
    /// phrase's table nor a name the file declares.
    pub unresolved: std::cell::Cell<bool>,
}

/// What a bare word in a criterion means.
#[derive(Debug, PartialEq, Eq)]
enum Word {
    /// A field of the phrase's table (folded name).
    Own(Arc<str>),
    /// A value: a literal, a declared variable, parameter or member, a buffer
    /// other than the phrase's, a field of another buffer, a function call or
    /// an object expression.
    Value,
    /// A name that the file does not show: an abbreviation of a field of the
    /// phrase's table that nothing declared, or a name with no declaration.
    Unresolved,
}

fn is_literal(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::StringLiteral
            | Kind::IntegerLiteral
            | Kind::DecimalLiteral
            | Kind::BigIntLiteral
            | Kind::DateLiteral
    )
}

fn last(name: &str) -> &str {
    name.rsplit('.').next().unwrap_or(name)
}

impl Context<'_> {
    /// Whether a dotted name qualifies the phrase's buffer. The table name
    /// names the default buffer, which is the phrase's only when the phrase
    /// names it.
    pub(crate) fn own_qualifier(&self, q: &str, at: u32) -> bool {
        match self.buffer_at.get(&at) {
            Some(&(buffer, _)) => Some(buffer) == self.own,
            None => last(q).eq_ignore_ascii_case(last(self.buffer)),
        }
    }

    /// Whether `q` in `q.field` names no buffer of the file and no variable:
    /// the compiler accepts an abbreviated table name, and the model cannot
    /// tell which table it is.
    fn unknown_qualifier(&self, q: &str, at: u32) -> bool {
        let folded = last(q).to_ascii_lowercase();
        !self.own_qualifier(q, at)
            && !self.buffer_at.contains_key(&at)
            && !self.buffers.contains(&folded)
            && !self.variables.contains(&folded)
    }

    /// The field of the phrase's table that the name at tokens `r` means, if
    /// it is a plain field reference.
    pub(crate) fn own_field(&self, r: Range<usize>) -> Option<String> {
        self.own_field_shared(r).map(|f| f.to_string())
    }

    /// [`own_field`](Self::own_field) with the name the table shares, which a
    /// search keeps without a copy.
    fn own_field_shared(&self, r: Range<usize>) -> Option<Arc<str>> {
        if r.is_empty() {
            return None;
        }
        let (end, name) = self.reader.name(r.start);
        if end != r.end || is_literal(self.reader.toks[r.start].kind) {
            return None;
        }
        match name.rsplit_once('.') {
            Some((q, f)) if self.own_qualifier(q, self.reader.toks[r.start].start) => self
                .table
                .field_at(f)
                .map(|at| Arc::clone(&self.table.fields[at])),
            Some(_) => None,
            None => match self.word(r.start, &name) {
                Word::Own(f) => Some(f),
                Word::Value | Word::Unresolved => None,
            },
        }
    }

    /// What the bare word at token `i` means. The order is the compiler's: a
    /// declared name wins over a field (S11); a field is an exact name of the
    /// phrase's table. An abbreviation is a field only when the scope
    /// analysis shows no declaration can be meant, and this file cannot show
    /// the members of a base class or an include that did not arrive, so it
    /// is unresolved.
    fn word(&self, i: usize, name: &str) -> Word {
        let folded = name.to_ascii_lowercase();
        if self.variables.contains(&folded) {
            return Word::Value;
        }
        let own = self.table.fields.iter().find(|f| ***f == *folded);
        if self.hidden_names && own.is_some() {
            // A name the file does not show may win over the field.
            return Word::Unresolved;
        }
        if self.buffers.contains(&folded) {
            // A buffer that is also a field of the phrase's table is the field,
            // except as the argument of `RECID` or `ROWID`.
            return match own {
                Some(f) if !self.record_argument(i) => Word::Own(f.clone()),
                _ => Word::Value,
            };
        }
        if let Some(f) = own {
            return Word::Own(f.clone());
        }
        let toks = self.reader.toks;
        if toks[i].kind != Kind::Identifier || oxabl_lexer::is_builtin_function(&folded) {
            return Word::Value;
        }
        // A call or an object expression is a value.
        if toks
            .get(i + 1)
            .is_some_and(|t| matches!(t.kind, Kind::LeftParen | Kind::Colon))
        {
            return Word::Value;
        }
        if self.table.field(name).is_none() && self.field_refs.contains(&toks[i].start) {
            return Word::Value;
        }
        Word::Unresolved
    }

    /// Whether token `i` is the argument of `RECID(` or `ROWID(`.
    fn record_argument(&self, i: usize) -> bool {
        let toks = self.reader.toks;
        i >= 2
            && toks[i - 1].kind == Kind::LeftParen
            && matches!(toks[i - 2].kind, Kind::Recid | Kind::Rowid)
    }

    /// Whether token `i` is a member of an object or a buffer handle
    /// (`o:Name`, `h::Name`): the name is the member's, not a name of the
    /// file.
    pub(crate) fn is_member(&self, i: usize) -> bool {
        i > 0
            && matches!(
                self.reader.toks[i - 1].kind,
                Kind::Colon | Kind::DoubleColon
            )
    }

    /// Whether a comparison names a word the file does not resolve. The
    /// access is then Unknown.
    fn note_unresolved(&self, r: Range<usize>) {
        let mut i = r.start;
        while i < r.end {
            let k = self.reader.toks[i].kind;
            if self.is_member(i) || is_literal(k) {
                i += 1;
                continue;
            }
            let (end, name) = self.reader.name(i);
            let unresolved = match name.rsplit_once('.') {
                None => self.word(i, &name) == Word::Unresolved,
                Some((q, _)) => self.unknown_qualifier(q, self.reader.toks[i].start),
            };
            if unresolved {
                self.unresolved.set(true);
            }
            i = end.min(r.end).max(i + 1);
        }
    }

    /// Whether the tokens `r` name the phrase's own record: a field of it, or
    /// the buffer.
    fn mentions_own(&self, r: Range<usize>) -> bool {
        let mut i = r.start;
        while i < r.end {
            let k = self.reader.toks[i].kind;
            if !self.is_member(i) && !is_literal(k) {
                let (end, name) = self.reader.name(i);
                let end = end.min(r.end);
                let own = match name.rsplit_once('.') {
                    Some((q, _)) => self.own_qualifier(q, self.reader.toks[i].start),
                    // A declared name wins over the buffer's name (I16).
                    None => {
                        name.eq_ignore_ascii_case(last(self.buffer))
                            && !self.variables.contains(&name.to_ascii_lowercase())
                            || k == Kind::Identifier && matches!(self.word(i, &name), Word::Own(_))
                    }
                };
                if own {
                    return true;
                }
                i = end.max(i + 1);
                continue;
            }
            i += 1;
        }
        false
    }

    fn parse(&self, r: Range<usize>) -> Tree {
        let parts = self.split(r.clone(), Kind::Or);
        if parts.len() > 1 {
            return Tree::Or(parts.into_iter().map(|p| self.parse(p)).collect());
        }
        let parts = self.split(r.clone(), Kind::And);
        if parts.len() > 1 {
            return Tree::And(parts.into_iter().map(|p| self.parse(p)).collect());
        }
        let toks = self.reader.toks;
        if r.is_empty() {
            return Tree::Other;
        }
        if toks[r.start].kind == Kind::Not {
            return match self.own_field(r.start + 1..r.end) {
                Some(field) => Tree::Negated(Negation {
                    kind: NegationKind::Not,
                    field,
                    at: self.span_of(r),
                    gain: None,
                }),
                None => Tree::Other,
            };
        }
        if toks[r.start].kind == Kind::LeftParen && self.closing(r.start) == Some(r.end - 1) {
            return self.parse(r.start + 1..r.end - 1);
        }
        self.leaf(r)
    }

    /// The index of the parenthesis that closes the one at `open`.
    pub(crate) fn closing(&self, open: usize) -> Option<usize> {
        let mut depth = 0i32;
        for (i, t) in self.reader.toks.iter().enumerate().skip(open) {
            match t.kind {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => {
                    depth -= 1;
                    if depth == 0 {
                        return Some(i);
                    }
                }
                _ => {}
            }
        }
        None
    }

    /// Split at depth-0 tokens of `kind`.
    pub(crate) fn split(&self, r: Range<usize>, kind: Kind) -> Vec<Range<usize>> {
        let mut out = Vec::new();
        let mut depth = 0i32;
        let mut from = r.start;
        let mut conditional = 0i32;
        for i in r.clone() {
            match self.reader.toks[i].kind {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth -= 1,
                Kind::KwIf if depth == 0 => conditional += 1,
                Kind::KwElse if depth == 0 => conditional -= 1,
                k if k == kind && depth == 0 && conditional <= 0 => {
                    out.push(from..i);
                    from = i + 1;
                }
                _ => {}
            }
        }
        out.push(from..r.end);
        out
    }

    /// The one comparison operator at depth 0 of the tokens `r`.
    pub(crate) fn comparison(&self, r: Range<usize>) -> Comparison {
        let toks = self.reader.toks;
        let mut depth = 0i32;
        let mut op: Option<(usize, Kind)> = None;
        for i in r {
            let k = toks[i].kind;
            match k {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth -= 1,
                Kind::KwIf | Kind::Then | Kind::KwElse if depth == 0 => return Comparison::Other,
                Kind::Equals
                | Kind::Eq
                | Kind::NotEqual
                | Kind::Ne
                | Kind::LessThan
                | Kind::Lt
                | Kind::LessThanOrEqual
                | Kind::Le
                | Kind::GreaterThan
                | Kind::Gt
                | Kind::GreaterThanOrEqual
                | Kind::Ge
                | Kind::Begins
                | Kind::Matches
                | Kind::Contains
                    if depth == 0 =>
                {
                    if op.is_some() {
                        return Comparison::Other;
                    }
                    op = Some((i, k));
                }
                _ => {}
            }
        }
        match op {
            Some((at, k)) => Comparison::At(at, k),
            None => Comparison::Bare,
        }
    }

    fn leaf(&self, r: Range<usize>) -> Tree {
        let (at, k) = match self.comparison(r.clone()) {
            Comparison::Other => return Tree::Other,
            Comparison::At(at, k) => (at, k),
            // A bare logical field is `f = TRUE`.
            Comparison::Bare => {
                self.note_unresolved(r.clone());
                return match self.own_field_shared(r) {
                    Some(f) => Tree::Leaf(f, Match::Equality),
                    None => Tree::Other,
                };
            }
        };
        let (lhs, rhs) = (r.start..at, at + 1..r.end);
        if matches!(k, Kind::Equals | Kind::Eq) {
            for (id, key) in [(lhs.clone(), rhs.clone()), (rhs.clone(), lhs.clone())] {
                if self.rowid(id) {
                    return Tree::Rowid(self.rowid_key(key));
                }
            }
        }
        if matches!(k, Kind::NotEqual | Kind::Ne)
            && let Some(negation) = self.negation(lhs.clone(), rhs.clone(), r.clone())
        {
            return Tree::Negated(negation);
        }
        let m = match k {
            Kind::Equals | Kind::Eq => Some(Match::Equality),
            Kind::LessThan
            | Kind::Lt
            | Kind::LessThanOrEqual
            | Kind::Le
            | Kind::GreaterThan
            | Kind::Gt
            | Kind::GreaterThanOrEqual
            | Kind::Ge => Some(Match::Range),
            Kind::Begins => Some(Match::Range),
            Kind::Contains => Some(Match::Contains),
            _ => None,
        };
        let Some(m) = m else {
            return Tree::Other;
        };
        self.note_unresolved(lhs.clone());
        self.note_unresolved(rhs.clone());
        // BEGINS and CONTAINS bracket only with the field on the left.
        let sides: &[(Range<usize>, Range<usize>)] = match m {
            Match::Equality | Match::Range if k != Kind::Begins => {
                &[(lhs.clone(), rhs.clone()), (rhs.clone(), lhs.clone())]
            }
            _ => &[(lhs.clone(), rhs.clone())],
        };
        for (field, other) in sides {
            if let Some(f) = self.own_field_shared(field.clone())
                && !self.mentions_own(other.clone())
            {
                return Tree::Leaf(f, m);
            }
        }
        Tree::Other
    }

    /// The text of the tokens `r`, as a span.
    fn span_of(&self, r: Range<usize>) -> oxabl_ast::Span {
        oxabl_ast::Span {
            start: self.reader.toks[r.start].start,
            end: self.reader.toks[r.end - 1].end,
        }
    }

    /// `f <> c` or `c <> f`, in which `f` is a field of the phrase's table and
    /// `c` a logical constant: the tokens `lhs` and `rhs` of the term `r`.
    fn negation(&self, lhs: Range<usize>, rhs: Range<usize>, r: Range<usize>) -> Option<Negation> {
        let constant = |side: &Range<usize>| -> Option<bool> {
            if side.len() != 1 {
                return None;
            }
            match self.reader.toks[side.start].kind {
                Kind::Yes | Kind::KwTrue => Some(true),
                Kind::No | Kind::KwFalse => Some(false),
                _ => None,
            }
        };
        let (field, value) = match (constant(&lhs), constant(&rhs)) {
            (None, Some(v)) => (self.own_field(lhs)?, v),
            (Some(v), None) => (self.own_field(rhs)?, v),
            _ => return None,
        };
        Some(Negation {
            kind: NegationKind::NotEqual(value),
            field,
            at: self.span_of(r),
            gain: None,
        })
    }

    /// Where the value that a `ROWID`/`RECID` search compares with comes
    /// from: a field of a database buffer written with its buffer name, or
    /// anything else (a variable, a temp-table field, which holds a record
    /// id to read again).
    fn rowid_key(&self, r: Range<usize>) -> RowidKey {
        let toks = self.reader.toks;
        if r.is_empty() || toks[r.start].kind != Kind::Identifier {
            return RowidKey::Record;
        }
        let (end, name) = self.reader.name(r.start);
        if end != r.end {
            return RowidKey::Record;
        }
        let folded = name.to_ascii_lowercase();
        let field = folded.rsplit_once('.').is_some_and(|(q, _)| {
            let at = self.reader.toks[r.start].start;
            let database = match self.buffer_at.get(&at) {
                Some(&(_, database)) => database,
                None => self.database_buffers.contains(last(q)),
            };
            !self.own_qualifier(q, at) && database
        });
        if field {
            RowidKey::Field
        } else {
            RowidKey::Record
        }
    }

    /// `ROWID(b)` or `RECID(b)` of the phrase's own buffer, `b` possibly
    /// written with its database name.
    fn rowid(&self, r: Range<usize>) -> bool {
        let toks = self.reader.toks;
        if r.len() < 4
            || !matches!(toks[r.start].kind, Kind::Rowid | Kind::Recid)
            || toks[r.start + 1].kind != Kind::LeftParen
        {
            return false;
        }
        let (end, name) = self.reader.name(r.start + 2);
        end + 1 == r.end
            && toks[end].kind == Kind::RightParen
            && self.own_qualifier(&name, toks[r.start + 2].start)
    }
}

/// The conjuncts that hold for every record found: the top-level `AND`s.
fn conjuncts(t: &Tree) -> Vec<&Tree> {
    match t {
        Tree::And(parts) => parts.iter().flat_map(conjuncts).collect(),
        other => vec![other],
    }
}

/// Whether a branch of an `OR` brackets some index: an equality or range
/// match on a first component.
fn brackets_any(t: &Tree, table: &TableInfo) -> bool {
    conjuncts(t).iter().any(|c| match c {
        Tree::Leaf(f, Match::Equality | Match::Range) => table
            .indexes
            .iter()
            .any(|i| !i.inactive && !i.word && i.components.first().is_some_and(|c| **c == **f)),
        Tree::Leaf(_, Match::Contains) | Tree::Rowid(_) => true,
        Tree::Or(branches) => branches.iter().all(|b| brackets_any(b, table)),
        _ => false,
    })
}

/// The index that an equality match on `field` would bracket with more equality
/// matches than `best`, the most that any index gets now.
fn negation_gain(active: &[&Idx], eq: &[Arc<str>], field: &str, best: u8) -> Option<NegationGain> {
    let mut found: Option<(&Idx, u8)> = None;
    for idx in active {
        // The leading components that `field = c` and the equalities fix. Only
        // a run that reaches `field` is a gain: one that does not is fixed
        // already, and `best` counts it.
        let lead = idx
            .components
            .iter()
            .take_while(|c| c.as_str() == field || names(eq, c))
            .count();
        let reaches = idx.components.iter().take(lead).any(|c| c == field);
        let lead = u8::try_from(lead).unwrap_or(u8::MAX);
        if reaches && lead > best && found.is_none_or(|(_, n)| lead > n) {
            found = Some((idx, lead));
        }
    }
    found.map(|(idx, equality)| NegationGain {
        index: idx.name.clone(),
        equality,
    })
}

/// Whether `field` is one of the fields in `list`.
fn names(list: &[Arc<str>], field: &str) -> bool {
    list.iter().any(|f| **f == *field)
}

/// What one index gets from the active criteria.
#[derive(Debug, Clone, Copy, Default)]
struct Score {
    equality: u8,
    range: bool,
    sort: u8,
}

fn score(idx: &Idx, eq: &[Arc<str>], range: &[&str], by: &[String]) -> Score {
    let mut s = Score::default();
    for c in &idx.components {
        if names(eq, c) {
            s.equality += 1;
        } else {
            s.range = range.contains(&c.as_str());
            break;
        }
    }
    // BY fields in the order of the components, from the first.
    for (c, b) in idx.components.iter().zip(by) {
        if c == b {
            s.sort += 1;
        } else {
            break;
        }
    }
    s
}

/// What the search says about the choice, besides the index itself.
struct Facts {
    /// The phrase has a condition.
    criteria: bool,
    /// A unique index has an equality match on every component.
    unique_match: bool,
    /// The fields that the criteria match by equality.
    fixed: Vec<Arc<str>>,
    sort: Vec<SortKey>,
    negated: Vec<Negation>,
}

fn choice(idx: &Idx, s: Score, reason: IndexReason, tie: TieBreak, facts: Facts) -> IndexChoice {
    IndexChoice {
        name: idx.name.clone(),
        reason,
        tie,
        equality: s.equality,
        range: s.range,
        whole: s.equality == 0 && !s.range,
        criteria: facts.criteria,
        unique_match: facts.unique_match,
        parts: Arc::clone(&idx.parts),
        fixed: facts.fixed,
        sort: facts.sort,
        negated: facts.negated,
    }
}

/// Whether an active, non-word, unique index has an equality match on every
/// component.
fn has_unique_match(active: &[&Idx], eq: &[Arc<str>]) -> bool {
    active.iter().any(|i| {
        i.unique && !i.word && !i.components.is_empty() && i.components.iter().all(|c| names(eq, c))
    })
}

/// What a `USE-INDEX` name stands for.
enum Resolved<'a> {
    One(&'a Idx),
    /// A prefix of several indexes.
    Several,
    None,
}

/// The index with exactly this name, else the one index the name is a unique
/// prefix of (the compiler accepts an abbreviation).
fn resolve_index<'a>(table: &'a TableInfo, name: &str) -> Resolved<'a> {
    if let Some(idx) = table
        .indexes
        .iter()
        .find(|i| i.name.eq_ignore_ascii_case(name))
    {
        return Resolved::One(idx);
    }
    let folded = name.to_ascii_lowercase();
    let mut prefixed = table
        .indexes
        .iter()
        .filter(|i| i.name.to_ascii_lowercase().starts_with(&folded));
    match (prefixed.next(), prefixed.next()) {
        (Some(idx), None) if !folded.is_empty() => Resolved::One(idx),
        (Some(_), Some(_)) if !folded.is_empty() => Resolved::Several,
        _ => Resolved::None,
    }
}

/// What is wrong with the `USE-INDEX` name of a phrase, judged apart from the
/// access: the criteria, an `OF` join and a `ROWID` do not change it.
pub(crate) fn use_index_fault(table: &TableInfo, phrase: &Phrase) -> Option<UseIndexFault> {
    if phrase.unexpanded || phrase.table_scan {
        return None;
    }
    match resolve_index(table, phrase.use_index.as_deref()?) {
        Resolved::One(idx) if idx.inactive => Some(UseIndexFault::Inactive),
        Resolved::None => Some(UseIndexFault::Unknown),
        Resolved::One(_) | Resolved::Several => None,
    }
}

/// The search a phrase does.
pub(crate) struct Search<'a> {
    pub phrase: &'a Phrase,
    /// A `FOR`, `PRESELECT` or `OPEN QUERY` phrase: the compiler may use
    /// several indexes.
    pub multi: bool,
    /// The `BY` fields, folded fields of the table, up to the first `BY` on
    /// something else.
    pub by: Vec<String>,
    /// Every `BY` item.
    pub sort: Vec<SortKey>,
    /// Equality matches an `OF` join gives (folded fields).
    pub of_fields: Vec<String>,
}

/// The index the compiler is expected to pick, or why it is not known.
pub(crate) fn choose(ctx: &Context<'_>, search: &Search<'_>) -> Access {
    let table = ctx.table;
    let p = search.phrase;
    if p.unexpanded {
        return Access::Unknown(IndexUnknown::Unexpanded);
    }
    if p.table_scan {
        return Access::TableScan;
    }
    let tree = p.criteria.clone().map(|r| ctx.parse(r));
    let top: Vec<&Tree> = tree.as_ref().map(conjuncts).unwrap_or_default();
    let rowids: Vec<RowidKey> = top
        .iter()
        .filter_map(|t| match t {
            Tree::Rowid(key) => Some(*key),
            _ => None,
        })
        .collect();
    if !rowids.is_empty() {
        let field = rowids.contains(&RowidKey::Field);
        return Access::Rowid(if field {
            RowidKey::Field
        } else {
            RowidKey::Record
        });
    }
    // An index name that is no index (and no prefix of one) is compile error
    // 229 whatever the other criteria are. A `ROWID` search keeps its access
    // (one record, one request), and an inactive or ambiguous name is judged
    // after the unresolved-name case; `use_index_fault` judges the name on its
    // own (DB006).
    if let Some(name) = &p.use_index
        && matches!(resolve_index(table, name), Resolved::None)
    {
        return Access::Unknown(IndexUnknown::UnknownIndex);
    }
    if ctx.unresolved.get() {
        return Access::Unknown(IndexUnknown::UnresolvedName);
    }
    let mut eq: Vec<Arc<str>> = search.of_fields.iter().map(|f| Arc::from(&**f)).collect();
    let mut range: Vec<&str> = Vec::new();
    let mut contains: Vec<&str> = Vec::new();
    let mut negated: Vec<Negation> = Vec::new();
    for t in &top {
        match t {
            Tree::Leaf(f, Match::Equality) => {
                eq.push(Arc::clone(f));
            }
            Tree::Leaf(f, Match::Range) => range.push(f),
            Tree::Leaf(f, Match::Contains) => contains.push(f),
            Tree::Negated(n) => negated.push(n.clone()),
            _ => {}
        }
    }
    let active: Vec<&Idx> = table.indexes.iter().filter(|i| !i.inactive).collect();
    let mut facts = Facts {
        criteria: p.criteria.is_some() || p.of.is_some() || p.key_value,
        unique_match: has_unique_match(&active, &eq),
        fixed: eq,
        sort: search.sort.clone(),
        negated,
    };
    if p.use_index.is_none() && !facts.negated.is_empty() {
        let best = active
            .iter()
            .filter(|i| !i.word)
            .map(|i| score(i, &facts.fixed, &[], &[]).equality)
            .max()
            .unwrap_or(0);
        for n in &mut facts.negated {
            n.gain = negation_gain(&active, &facts.fixed, &n.field, best);
        }
    }
    let by: Vec<String> = search.by.clone();

    if let Some(name) = &p.use_index {
        let idx = match resolve_index(table, name) {
            Resolved::One(idx) => idx,
            Resolved::None => return Access::Unknown(IndexUnknown::UnknownIndex),
            Resolved::Several => return Access::Unknown(IndexUnknown::AmbiguousIndex),
        };
        if idx.inactive {
            return Access::Unknown(IndexUnknown::InactiveIndex);
        }
        let s = score(idx, &facts.fixed, &range, &by);
        return Access::Index(choice(idx, s, IndexReason::UseIndex, TieBreak::None, facts));
    }
    if p.key_value {
        let Some(idx) = active.iter().find(|i| i.primary) else {
            return Access::Unknown(IndexUnknown::Unreadable);
        };
        let s = Score {
            equality: 1,
            range: false,
            sort: 0,
        };
        let facts = Facts {
            unique_match: idx.unique && idx.components.len() == 1,
            ..facts
        };
        return Access::Index(choice(idx, s, IndexReason::KeyValue, TieBreak::None, facts));
    }
    if let Some(f) = contains.first() {
        return match active
            .iter()
            .find(|i| i.word && i.components.first().is_some_and(|c| c == f))
        {
            Some(idx) => {
                let s = Score {
                    equality: 0,
                    range: true,
                    sort: 0,
                };
                Access::Index(choice(idx, s, IndexReason::Contains, TieBreak::None, facts))
            }
            None => Access::Unknown(IndexUnknown::NoWordIndex),
        };
    }
    if search.multi
        && top.iter().any(|t| match t {
            Tree::Or(branches) => branches.iter().all(|b| brackets_any(b, table)),
            _ => false,
        })
    {
        return Access::Unknown(IndexUnknown::MultiIndex);
    }
    let candidates: Vec<(&Idx, Score)> = active
        .iter()
        .filter(|i| !i.word)
        .map(|i| (*i, score(i, &facts.fixed, &range, &by)))
        .collect();
    if candidates.is_empty() {
        return Access::Unknown(IndexUnknown::UnknownTable);
    }
    let full = |(i, s): &(&Idx, Score)| {
        !i.components.is_empty() && usize::from(s.equality) == i.components.len()
    };
    let unique_full: Vec<(&Idx, Score)> = candidates
        .iter()
        .filter(|c| c.0.unique && full(c))
        .copied()
        .collect();
    if !unique_full.is_empty() {
        return pick(unique_full, IndexReason::UniqueEquality, facts);
    }
    if search.multi && candidates.iter().filter(|c| full(c)).count() > 1 {
        return Access::Unknown(IndexUnknown::MultiIndex);
    }
    let best_eq = candidates.iter().map(|c| c.1.equality).max().unwrap_or(0);
    if best_eq > 0 {
        let top: Vec<(&Idx, Score)> = candidates
            .iter()
            .filter(|c| c.1.equality == best_eq)
            .copied()
            .collect();
        return pick(top, IndexReason::Equality, facts);
    }
    let ranged: Vec<(&Idx, Score)> = candidates.iter().filter(|c| c.1.range).copied().collect();
    if !ranged.is_empty() {
        return pick(ranged, IndexReason::Range, facts);
    }
    let best_sort = candidates.iter().map(|c| c.1.sort).max().unwrap_or(0);
    if search.multi && best_sort > 0 {
        let sorted: Vec<(&Idx, Score)> = candidates
            .iter()
            .filter(|c| c.1.sort == best_sort)
            .copied()
            .collect();
        return pick(sorted, IndexReason::Sort, facts);
    }
    match candidates.iter().find(|c| c.0.primary) {
        Some(&(idx, s)) => {
            Access::Index(choice(idx, s, IndexReason::Primary, TieBreak::None, facts))
        }
        None => pick(candidates, IndexReason::Primary, facts),
    }
}

/// Break a tie among candidates with the same main score: range, then sort,
/// then the primary index, then the first by name.
fn pick(mut c: Vec<(&Idx, Score)>, reason: IndexReason, facts: Facts) -> Access {
    let mut tie = TieBreak::None;
    if c.len() > 1 && reason == IndexReason::Equality && c.iter().any(|x| x.1.range) {
        c.retain(|x| x.1.range);
        tie = TieBreak::Range;
    }
    if c.len() > 1 {
        let best = c.iter().map(|x| x.1.sort).max().unwrap_or(0);
        if best > 0 && c.iter().any(|x| x.1.sort < best) {
            c.retain(|x| x.1.sort == best);
            tie = TieBreak::Sort;
        }
    }
    if c.len() > 1 {
        if c.iter().any(|x| x.0.primary) {
            c.retain(|x| x.0.primary);
            tie = TieBreak::Primary;
        } else {
            // The first of the names that sort first, as a stable sort and its first item give.
            let first = (0..c.len())
                .min_by_key(|&at| c[at].0.name.to_ascii_lowercase())
                .unwrap_or(0);
            c.swap(0, first);
            c.truncate(1);
            tie = TieBreak::Alphabetical;
        }
    }
    let (idx, s) = c[0];
    Access::Index(choice(idx, s, reason, tie, facts))
}
