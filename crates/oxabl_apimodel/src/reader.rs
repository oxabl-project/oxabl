//! The doc comment of one declaration: the rules of each kind of declaration,
//! which the model builder and a client that asks for one declaration share.

use std::cell::OnceCell;
use std::path::Path;
use std::sync::Arc;

use oxabl_ast::{
    Annotation, AstPools, BufferTarget, ParameterType, Span, Statement, StatementKind, StmtId,
    TempTableDef, TempTableField, TypeSource, child_lists, declared_name,
};
use oxabl_index::IncludeContext;
use oxabl_lexer::{Kind, Token};
use oxabl_parser::Program;

use crate::comment::{Comments, Origin, finish, pick};
use crate::declaration::annotations;
use crate::model::Doc;
use crate::paths::Paths;
use crate::types::{EnumWords, ValueWords, enums};
use crate::view::View;

/// The comment of `stmt` that does not stand above it: first in its body, or
/// at the end of its line.
pub(crate) fn within(comments: Comments<'_>, stmt: &Statement) -> Option<Doc> {
    let body = |after: u32| {
        let header = comments.statement_header(stmt.span, after);
        // A header that ends with `.` has no body.
        let text = &comments.text[header.start as usize..header.end as usize];
        text.ends_with(':').then(|| comments.body(header.end))?
    };
    match &stmt.kind {
        StatementKind::Method { name, .. }
        | StatementKind::Procedure { name, .. }
        | StatementKind::Function { name, .. } => body(name.span.end),
        StatementKind::Constructor { .. } => body(stmt.span.start),
        StatementKind::Property(def) => comments.trailing(def.name.span),
        _ => None,
    }
}

/// The comment of a temp-table field, without what `LIKE` gives it.
pub(crate) fn field_doc(comments: Comments<'_>, field: &TempTableField) -> Option<Doc> {
    pick(
        comments.leading(field.span.start),
        comments.trailing(field.name.span),
    )
}

/// The comment of an enum value.
pub(crate) fn value_doc(comments: Comments<'_>, value: &ValueWords) -> Option<Doc> {
    let trailing = value.alone.then(|| comments.trailing(value.name)).flatten();
    pick(comments.leading(value.name.start), trailing)
}

/// The doc before the type that starts at `at`, after `annotations`.
pub(crate) fn type_doc(
    comments: Comments<'_>,
    annotations: &[&Annotation],
    at: u32,
) -> Option<Doc> {
    comments.declaration(annotations.first().map(|a| a.name.span), at)
}

/// The annotations written before the statement that starts at `at`, with no
/// other statement between, of the statements `list`.
pub(crate) fn annotations_before<'a>(
    list: impl Iterator<Item = &'a Statement>,
    at: u32,
) -> Vec<&'a Annotation> {
    let mut run = Vec::new();
    for stmt in list {
        if stmt.span.start >= at {
            break;
        }
        match &stmt.kind {
            StatementKind::Annotation(annotation) => run.push(annotation),
            StatementKind::Empty => {}
            _ => run.clear(),
        }
    }
    run
}

/// The `ENUM` of a text, which the parser keeps no node for.
pub struct EnumDeclaration {
    /// The `ENUM` word to the `:`.
    pub header: Span,
    pub name: Span,
    /// The name of each value.
    pub values: Vec<Span>,
}

/// The first `ENUM` of `text`, whose `tokens` include the comments.
#[must_use]
pub fn first_enum(text: &str, tokens: &[Token]) -> Option<EnumDeclaration> {
    // No header comment is parsed: the browser build calls this and links no reader of docs.
    let words = enums(Comments::alone(text, tokens)).into_iter().next()?;
    Some(EnumDeclaration {
        header: words.header,
        name: words.name,
        values: words.values.iter().map(|v| v.name).collect(),
    })
}

/// A file read as the model reads it: as written, or expanded when it has a
/// preprocessor reference.
pub struct DocFile {
    view: View,
}

impl DocFile {
    /// Read the file at `path` with the text `source`.
    #[must_use]
    pub fn read(path: &Path, source: &Arc<str>, includes: &IncludeContext<'_>) -> DocFile {
        // The paths only name the places of the model, which a doc has none of.
        let paths = Paths {
            root: Default::default(),
            include_paths: Vec::new(),
        };
        DocFile {
            view: View::read(path, source, includes, &paths),
        }
    }

    /// The text that the offsets of [`Self::program`] are in.
    #[must_use]
    pub fn text(&self) -> &str {
        &self.view.text
    }

    /// The tokens of [`Self::text`], comments included.
    #[must_use]
    pub fn tokens(&self) -> &[Token] {
        &self.view.tokens
    }

    #[must_use]
    pub fn program(&self) -> &Program {
        &self.view.program
    }

    #[must_use]
    pub fn reader(&self) -> DocReader<'_> {
        DocReader {
            comments: Comments::of(&self.view),
            program: &self.view.program,
            enums: OnceCell::new(),
        }
    }
}

/// The doc comments of one text, one declaration at a time.
pub struct DocReader<'a> {
    comments: Comments<'a>,
    program: &'a Program,
    /// The `ENUM`s of the text, read when a name first needs them.
    enums: OnceCell<Vec<EnumWords>>,
}

/// A statement that holds the name that is asked for.
struct Found<'a> {
    stmt: &'a Statement,
    /// The statements that `stmt` is one of.
    list: &'a [StmtId],
    /// The entry of a list that the comment above and the annotations are of:
    /// `stmt`, or the statement that several definitions are one of.
    entry: (&'a Statement, &'a [StmtId]),
    /// The routine that holds `stmt`.
    routine: Option<&'a Statement>,
}

impl<'a> DocReader<'a> {
    /// The reader of `text` with its `tokens`, comments included, and the tree
    /// of them. `origin` is `None` for a text that is one file.
    #[must_use]
    pub fn new(
        text: &'a str,
        tokens: &'a [Token],
        program: &'a Program,
        origin: Option<&'a dyn Origin>,
    ) -> Self {
        DocReader {
            comments: Comments::read(text, tokens, origin),
            program,
            enums: OnceCell::new(),
        }
    }

    fn pools(&self) -> &'a AstPools {
        &self.program.pools
    }

    /// The doc of the declaration whose name is at `name`: a type, a member,
    /// an enum value, a routine, a parameter, a definition or a temp-table
    /// field. A constructor has no name: give the empty span at its start.
    #[must_use]
    pub fn declaration(&self, name: Span) -> Option<Doc> {
        let Some(found) = self.find(name) else {
            return self.enum_doc(name);
        };
        if let StatementKind::DefineTempTable(def) = &found.stmt.kind
            && def.name.span != name
        {
            let field = def.fields.iter().find(|f| f.name.span == name)?;
            return self.field(def, field);
        }
        match &found.stmt.kind {
            StatementKind::DefineParameter { .. } => self
                .comments
                .parameter(found.stmt.span.start, name)
                .or_else(|| self.param_tag(found.routine?, name)),
            StatementKind::Class { .. } | StatementKind::Interface { .. } => self.class(&found),
            StatementKind::Function { .. } => self.function(&found),
            _ => self.routine_or_definition(&found),
        }
    }

    /// What the `@param` of the routine says of the parameter at `name`.
    fn param_tag(&self, routine: &Statement, name: Span) -> Option<Doc> {
        let wanted = self
            .comments
            .text
            .get(name.start as usize..name.end as usize)?;
        let at = match declared_name(&routine.kind) {
            Some(own) => own.span,
            None => Span {
                start: routine.span.start,
                end: routine.span.start,
            },
        };
        let doc = self.declaration(at)?;
        let param = doc
            .params
            .into_iter()
            .find(|p| p.name.eq_ignore_ascii_case(wanted) && !p.text.is_empty())?;
        Some(Doc {
            body: Some(param.text),
            ..Doc::default()
        })
    }

    /// Whether the offset `at` stands in a declaration that says that it is
    /// deprecated. [`program_doc`](Self::program_doc) says it of the program.
    #[must_use]
    pub fn in_deprecated(&self, at: u32) -> bool {
        let deprecated = |doc: Option<Doc>| doc.is_some_and(|doc| doc.deprecated.is_some());
        let pools = self.pools();
        let mut stack = vec![pools.stmts(self.program.statements)];
        while let Some(list) = stack.pop() {
            let first = list.partition_point(|&id| pools.stmt(id).span.end <= at);
            let holding = list[first..]
                .iter()
                .map(|&id| pools.stmt(id))
                .take_while(|stmt| stmt.span.start <= at);
            for stmt in holding {
                if own_name(stmt).is_some_and(|name| deprecated(self.declaration(name))) {
                    return true;
                }
                child_lists(pools, stmt, |list| stack.push(list));
            }
        }
        false
    }

    /// The doc of the program of a procedure file: its header, and what its
    /// annotations say.
    #[must_use]
    pub fn program_doc(&self) -> Option<Doc> {
        let header = self.comments.header().and_then(|(_, doc)| doc);
        let list = self.pools().stmts(self.program.statements);
        let mut pending = Vec::new();
        let mut unclaimed = Vec::new();
        for stmt in list.iter().map(|&id| self.pools().stmt(id)) {
            match &stmt.kind {
                StatementKind::Annotation(a) => pending.push(a),
                StatementKind::Empty => {}
                _ if self.takes_annotations(stmt) => pending.clear(),
                _ => unclaimed.append(&mut pending),
            }
        }
        unclaimed.append(&mut pending);
        self.finish(header, &unclaimed)
    }

    /// Whether the annotations before `stmt` are of its own item, not of the
    /// program.
    fn takes_annotations(&self, stmt: &Statement) -> bool {
        match stmt.kind {
            StatementKind::Procedure { .. }
            | StatementKind::Function { .. }
            | StatementKind::DefineTempTable(_)
            | StatementKind::DefineDataset(_) => true,
            _ => {
                let mut words = self.comments.tokens_in(stmt.span).map(|t| t.kind);
                words.next() == Some(Kind::Define)
                    && words
                        .find(|k| !matches!(k, Kind::New | Kind::Global))
                        .is_some_and(|k| k == Kind::Shared)
            }
        }
    }

    fn finish(&self, doc: Option<Doc>, list: &[&Annotation]) -> Option<Doc> {
        finish(doc, &annotations(self.pools(), list), None, false).map(|doc| *doc)
    }

    /// The annotations of the entry of a list.
    fn annotations_of(&self, entry: (&Statement, &[StmtId])) -> Vec<&'a Annotation> {
        let (stmt, list) = entry;
        let pools = self.pools();
        // A list is in source order, so the run is found from the statement
        // back: a client asks for many declarations of one long list.
        let at = list.partition_point(|&id| pools.stmt(id).span.start < stmt.span.start);
        let mut run: Vec<&Annotation> = list[..at]
            .iter()
            .rev()
            .map(|&id| &pools.stmt(id).kind)
            .take_while(|kind| matches!(kind, StatementKind::Annotation(_) | StatementKind::Empty))
            .filter_map(|kind| match kind {
                StatementKind::Annotation(annotation) => Some(annotation),
                _ => None,
            })
            .collect();
        run.reverse();
        run
    }

    fn above(&self, found: &Found<'a>, annotations: &[&Annotation]) -> Option<Doc> {
        type_doc(self.comments, annotations, found.entry.0.span.start)
    }

    fn routine_or_definition(&self, found: &Found<'a>) -> Option<Doc> {
        let annotations = self.annotations_of(found.entry);
        let above = self.above(found, &annotations);
        let doc = pick(above, within(self.comments, found.stmt));
        self.finish(doc, &annotations)
    }

    /// A `FORWARD` declaration of a function and its definition are one item.
    fn function(&self, found: &Found<'a>) -> Option<Doc> {
        let pools = self.pools();
        let name = |stmt: &Statement| match &stmt.kind {
            StatementKind::Function { name, .. } => Some(pools.ident(*name)),
            _ => None,
        };
        let wanted = name(found.stmt)?;
        let mut same = found
            .list
            .iter()
            .map(|&id| pools.stmt(id))
            .filter(|stmt| name(stmt).is_some_and(|n| n.eq_ignore_ascii_case(wanted)));
        let (first, last) = (same.next(), same.next_back());
        let (Some(first), Some(last)) = (first, last) else {
            return self.routine_or_definition(found);
        };
        let doc_of = |stmt: &'a Statement| {
            let entry = (stmt, found.list);
            let annotations = self.annotations_of(entry);
            let above = type_doc(self.comments, &annotations, stmt.span.start);
            (pick(above, within(self.comments, stmt)), annotations)
        };
        let (declared, _) = doc_of(first);
        let (own, annotations) = doc_of(last);
        self.finish(pick(declared, own), &annotations)
    }

    fn class(&self, found: &Found<'a>) -> Option<Doc> {
        let annotations = self.annotations_of(found.entry);
        let mut doc = self.above(found, &annotations);
        if self.first_class() == Some(found.stmt.span) {
            let header = self.comments.header().and_then(|(_, doc)| doc);
            doc = pick(doc, header);
        }
        self.finish(doc, &annotations)
    }

    /// The first class or interface, which the comment of the file is about
    /// when it has none.
    fn first_class(&self) -> Option<Span> {
        let pools = self.pools();
        let mut stack = vec![pools.stmts(self.program.statements)];
        while let Some(list) = stack.pop() {
            let Some((&id, rest)) = list.split_first() else {
                continue;
            };
            let stmt = pools.stmt(id);
            stack.push(rest);
            match &stmt.kind {
                StatementKind::Class { .. } | StatementKind::Interface { .. } => {
                    return Some(stmt.span);
                }
                StatementKind::PreprocIf(_) => {
                    child_lists(pools, stmt, |list| stack.push(list));
                }
                _ => {}
            }
        }
        None
    }

    /// The doc of the enum or enum value whose name is at `name`.
    fn enum_doc(&self, name: Span) -> Option<Doc> {
        let found = self.enums.get_or_init(|| enums(self.comments));
        for (at, words) in found.iter().enumerate() {
            if words.name == name {
                let top = self.program.top_level();
                let annotations = annotations_before(top, words.header.start);
                let mut doc = type_doc(self.comments, &annotations, words.header.start);
                if at == 0 && self.first_class().is_none() {
                    doc = pick(doc, self.comments.header().and_then(|(_, doc)| doc));
                }
                return self.finish(doc, &annotations);
            }
            if let Some(value) = words.values.iter().find(|v| v.name == name) {
                return value_doc(self.comments, value);
            }
        }
        None
    }

    /// The doc of `field`: its own comment, else that of the source of its
    /// `LIKE`.
    fn field(&self, table: &TempTableDef, field: &TempTableField) -> Option<Doc> {
        let mut table_at = table.name.span.start;
        let mut field = field;
        // Each step goes to a declaration before the last one, so it ends.
        loop {
            if let Some(doc) = field_doc(self.comments, field) {
                return Some(doc);
            }
            let TypeSource::Like { source } = &field.type_source else {
                return None;
            };
            let (table, wanted) = self.pools().ident(*source).rsplit_once('.')?;
            let source = self.temp_table(table, table_at)?;
            field = source
                .fields
                .iter()
                .find(|f| self.pools().ident(f.name).eq_ignore_ascii_case(wanted))?;
            table_at = source.name.span.start;
        }
    }

    /// The temp-table that `written` names, itself or as a buffer of it,
    /// declared before `before`.
    fn temp_table(&self, written: &str, before: u32) -> Option<&'a TempTableDef> {
        let pools = self.pools();
        let mut wanted = written;
        let mut stack = vec![pools.stmts(self.program.statements)];
        let mut tables = Vec::new();
        let mut buffers = Vec::new();
        while let Some(list) = stack.pop() {
            for stmt in list.iter().map(|&id| pools.stmt(id)) {
                if stmt.span.start >= before {
                    break;
                }
                match &stmt.kind {
                    StatementKind::DefineTempTable(def) => tables.push(&**def),
                    StatementKind::DefineBuffer { name, target, .. } => {
                        let (BufferTarget::Table(to) | BufferTarget::TempTable(to)) = target;
                        buffers.push((pools.ident(*name), pools.ident(*to)));
                    }
                    // What a routine declares is of no use outside it.
                    StatementKind::Procedure { .. }
                    | StatementKind::Function { .. }
                    | StatementKind::Method { .. } => {
                        if before < stmt.span.end {
                            child_lists(pools, stmt, |list| stack.push(list));
                        }
                    }
                    _ => child_lists(pools, stmt, |list| stack.push(list)),
                }
            }
        }
        if let Some((_, target)) = buffers
            .iter()
            .find(|(name, _)| name.eq_ignore_ascii_case(written))
        {
            wanted = target;
        }
        tables
            .into_iter()
            .filter(|def| pools.ident(def.name).eq_ignore_ascii_case(wanted))
            .max_by_key(|def| def.name.span.start)
    }

    /// The statement that declares the name at `name`.
    fn find(&self, name: Span) -> Option<Found<'a>> {
        type Entry<'a> = Option<(&'a Statement, &'a [StmtId])>;
        type Inside<'a> = (&'a [StmtId], Entry<'a>, Option<&'a Statement>);
        let pools = self.pools();
        let all = pools.stmts(self.program.statements);
        let mut stack: Vec<Inside<'a>> = vec![(all, None, None)];
        while let Some((list, group, routine)) = stack.pop() {
            let first = list.partition_point(|&id| pools.stmt(id).span.end < name.end);
            let holding = list[first..]
                .iter()
                .map(|&id| pools.stmt(id))
                .take_while(|stmt| stmt.span.start <= name.start);
            for stmt in holding {
                let entry = group.unwrap_or((stmt, list));
                if declares(stmt, name) {
                    return Some(Found {
                        stmt,
                        list,
                        entry,
                        routine,
                    });
                }
                // Several definitions of one statement share what is above it.
                match &stmt.kind {
                    StatementKind::VariableDeclarationList(inner) | StatementKind::Block(inner) => {
                        stack.push((pools.stmts(*inner), Some(entry), routine));
                    }
                    StatementKind::Procedure { .. }
                    | StatementKind::Function { .. }
                    | StatementKind::Method { .. }
                    | StatementKind::Constructor { .. } => {
                        child_lists(pools, stmt, |list| stack.push((list, None, Some(stmt))));
                    }
                    _ => child_lists(pools, stmt, |list| stack.push((list, None, routine))),
                }
            }
        }
        None
    }
}

/// The span that [`DocReader::declaration`] takes for the declaration that
/// `stmt` is.
fn own_name(stmt: &Statement) -> Option<Span> {
    match &stmt.kind {
        StatementKind::Constructor { .. } => Some(Span {
            start: stmt.span.start,
            end: stmt.span.start,
        }),
        StatementKind::DefineParameter { param_type, .. } => match param_type {
            ParameterType::Variable { name, .. }
            | ParameterType::Handle { name, .. }
            | ParameterType::Buffer { name, .. } => Some(name.span),
        },
        kind => declared_name(kind).map(|name| name.span),
    }
}

fn declares(stmt: &Statement, name: Span) -> bool {
    match &stmt.kind {
        StatementKind::Constructor { .. } => {
            name.start == name.end && name.start == stmt.span.start
        }
        StatementKind::DefineTempTable(def) if def.fields.iter().any(|f| f.name.span == name) => {
            true
        }
        StatementKind::DefineParameter { param_type, .. } => match param_type {
            ParameterType::Variable { name: own, .. }
            | ParameterType::Handle { name: own, .. }
            | ParameterType::Buffer { name: own, .. } => own.span == name,
        },
        kind => declared_name(kind).is_some_and(|own| own.span == name),
    }
}
