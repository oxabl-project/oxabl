//! Fields that a statement names with no reference: the entries of an `EXCEPT`
//! list, and the names of a `FORM`, `DEFINE FRAME` or `DEFINE BROWSE`.

use oxabl_lexer::{Kind, Token};

use super::*;

/// The records that may answer one bare name.
type Records = SmallVec<[RecordSource; 4]>;

/// The record a bare name of a frame or a browse takes its field from.
#[derive(Debug, Clone, Copy)]
pub(super) enum Choice {
    None,
    One(RecordSource),
    /// Two records have the name. The compiler refuses that, so the records
    /// seen here are not the records the compiler sees: no field is named.
    Unsure(Option<TableId>),
}

impl ResolveWalker<'_> {
    /// Note the fields that `stmt` names and no reference stands for.
    pub(super) fn note_named_fields(&mut self, stmt: &Statement, scope: ScopeId) {
        if !self.ctx.schema_loaded {
            return;
        }
        let names_a_list = matches!(
            stmt.kind,
            StatementKind::Export { .. }
                | StatementKind::Import { .. }
                | StatementKind::BufferCopy { .. }
                | StatementKind::BufferCompare { .. }
                | StatementKind::Assign { .. }
                | StatementKind::Update { .. }
                | StatementKind::Set { .. }
                | StatementKind::PromptFor { .. }
                | StatementKind::Display { .. }
                | StatementKind::Form { .. }
                | StatementKind::DefineFrame { .. }
                | StatementKind::DefineWidget { .. }
                | StatementKind::Enable { .. }
                | StatementKind::Disable { .. }
                | StatementKind::Skipped { .. }
        );
        if names_a_list && self.source_has_except() {
            // The text of a definition is not modelled: its record is a use of
            // the table that only this walk can place.
            let definition = matches!(
                stmt.kind,
                StatementKind::DefineFrame { .. } | StatementKind::DefineWidget { .. }
            );
            self.note_except_fields(stmt.span, definition, scope);
        }
        match &stmt.kind {
            StatementKind::Form { .. } => self.note_frame_names(stmt.span, scope),
            StatementKind::DefineFrame { raw_span, .. } => {
                self.note_statement_fields(*raw_span, scope);
                self.note_frame_names(*raw_span, scope);
            }
            StatementKind::DefineWidget { .. } => self.note_browse_names(stmt.span, scope),
            _ => {}
        }
    }

    /// Whether the file writes `EXCEPT` at all: most do not, and their
    /// statements are not lexed again.
    fn source_has_except(&mut self) -> bool {
        let source = self.ctx.source;
        *self
            .lazy
            .get_or_insert_with(Default::default)
            .has_except
            .get_or_insert_with(|| {
                source
                    .as_bytes()
                    .windows(6)
                    .any(|word| word.eq_ignore_ascii_case(b"except"))
            })
    }

    /// `record EXCEPT field...`: the compiler refuses the program when the
    /// record does not have a listed field, so the list names each.
    fn note_except_fields(&mut self, span: Span, place_record: bool, scope: ScopeId) {
        let Some(text) = self.ctx.source.get(span.start as usize..span.end as usize) else {
            return;
        };
        let mut tokens = code_tokens(text).peekable();
        let mut record = None;
        while let Some(token) = tokens.peek() {
            if token.kind != Kind::Except {
                match next_name(&mut tokens, text) {
                    Some(name) => record = Some(name),
                    None => {
                        tokens.next();
                    }
                }
                continue;
            }
            tokens.next();
            let Some(name) = record.take() else {
                continue;
            };
            let record_at = Span {
                start: span.start + byte_count(name.start),
                end: span.start + byte_count(name.end),
            };
            let Some(source) = self.record_named(&text[name], record_at, scope) else {
                continue;
            };
            if place_record && let RecordSource::Schema(table) = source {
                self.note_written_table(table, record_at);
            }
            loop {
                tokens.next_if(|t| t.kind == Kind::LeftParen);
                let Some(name) = next_name(&mut tokens, text) else {
                    break;
                };
                let field = text[name.clone()].rsplit('.').next().unwrap_or_default();
                let end = span.start + byte_count(name.end);
                let at = Span {
                    start: end - byte_count(field.len()),
                    end,
                };
                // The first word that is no field of the record ends the list.
                if !self.note_excepted_field(source, field, at) {
                    break;
                }
                if tokens.next_if(|t| t.kind == Kind::LeftBracket).is_some() {
                    tokens.by_ref().find(|t| t.kind == Kind::RightBracket);
                }
                tokens.next_if(|t| t.kind == Kind::Comma);
            }
        }
    }

    /// Note the field `name` of `record` in an `EXCEPT` list. Whether the
    /// record has the field.
    fn note_excepted_field(&mut self, record: RecordSource, name: &str, span: Span) -> bool {
        let RecordSource::Schema(table) = record else {
            return self.note_field_of(record, name, span);
        };
        let position = self.schema_field(table, name, false);
        if let Some(position) = position {
            self.note_lookup(SemanticLookup {
                span,
                table,
                named: Named::ExceptedField(position),
            });
        }
        position.is_some()
    }

    /// The record that `written` names at `span`: a local buffer or temp-table,
    /// or a table of the schema.
    pub(super) fn record_named(
        &mut self,
        written: &str,
        span: Span,
        scope: ScopeId,
    ) -> Option<RecordSource> {
        let records = [NamespaceId::Buffers, NamespaceId::Tables];
        if let Some(sym) = self.lookup_name(written, scope, &records) {
            return self.symbols.record_source(sym);
        }
        if self.ctx.schema.is_multi() {
            return self.record_table(written, span).map(RecordSource::Schema);
        }
        [Some(written), strip_db_qualifier(written)]
            .into_iter()
            .flatten()
            .find_map(|name| self.ctx.schema.resolve_table(&fold_atom(name)))
            .map(RecordSource::Schema)
    }

    /// Note the field `name` of `record`, as a database field or as a field
    /// that a temp-table copies. Whether the record has the field.
    pub(super) fn note_field_of(&mut self, record: RecordSource, name: &str, span: Span) -> bool {
        match record {
            RecordSource::Schema(table) => {
                if self.schema_field(table, name, false).is_none() {
                    return false;
                }
                self.note_written_field(table, name, span);
            }
            RecordSource::TempTable(tt) => match self.temp_table_field(tt, name, 0) {
                Some(FieldHit::Schema(table, _)) => self.note_copied_field(table, name, span),
                Some(FieldHit::Declared(_)) => {}
                None => return false,
            },
        }
        true
    }

    /// The position in its table of the field that `name` names.
    pub(super) fn schema_field(&self, table: TableId, name: &str, exact: bool) -> Option<u16> {
        let row = self.ctx.schema.get_by_id(table)?;
        let atom = fold_atom(name);
        let found = if exact {
            row.get_field(&atom)?
        } else {
            match row.resolve_field(&atom) {
                FieldResolution::Unique(found) => found,
                _ => return None,
            }
        };
        let position = row.fields.iter().position(|f| std::ptr::eq(f, found))?;
        u16::try_from(position).ok()
    }

    /// Note a name of the field of `table` that a temp-table copies with
    /// `LIKE`. It is no access of the database field, but the program does not
    /// compile without that field.
    pub(super) fn note_copied_field(&mut self, table: TableId, name: &str, span: Span) {
        if let Some(position) = self.schema_field(table, name, false) {
            self.note_lookup(SemanticLookup {
                span,
                table,
                named: Named::CopiedField(position),
            });
        }
    }

    /// The fields that the bare names of a `FORM` or a `DEFINE FRAME` take.
    fn note_frame_names(&mut self, span: Span, scope: ScopeId) {
        let Some(text) = self.ctx.source.get(span.start as usize..span.end as usize) else {
            return;
        };
        for name in item_names(text, code_tokens(text)) {
            let at = Span {
                start: span.start + byte_count(name.start),
                end: span.start + byte_count(name.end),
            };
            let written = &text[name];
            match self.frame_choice(written, scope) {
                Choice::None => {}
                Choice::One(record) => {
                    self.note_field_of(record, written, at);
                }
                Choice::Unsure(table) => self.note_unsure_name(table, at),
            }
        }
    }

    /// The columns of `DEFINE BROWSE ... QUERY q ... DISPLAY`, which take their
    /// fields from the records of the query.
    fn note_browse_names(&mut self, span: Span, scope: ScopeId) {
        let Some(text) = self.ctx.source.get(span.start as usize..span.end as usize) else {
            return;
        };
        let mut tokens = code_tokens(text).peekable();
        if !tokens.by_ref().any(|t| t.kind == Kind::Browse) {
            return;
        }
        if !tokens.by_ref().any(|t| t.kind == Kind::Query) {
            return;
        }
        let Some(query) = next_name(&mut tokens, text) else {
            return;
        };
        let query = fold_atom(&text[query]);
        let records = self
            .lazy
            .as_deref()
            .and_then(|lazy| lazy.queries.get(&query).cloned());
        if !tokens.by_ref().any(|t| t.kind == Kind::Display) {
            return;
        }
        for name in item_names(text, tokens) {
            let at = Span {
                start: span.start + byte_count(name.start),
                end: span.start + byte_count(name.end),
            };
            let written = &text[name];
            // A query that no `DEFINE QUERY` before the browse names is shared
            // or written later: the name is judged as one of a frame.
            let choice = match &records {
                _ if self.is_local_name(written, scope) => Choice::None,
                Some(records) => self.choose(records, written),
                None => self.frame_choice(written, scope),
            };
            match choice {
                Choice::None => {}
                Choice::One(record) => {
                    self.note_field_of(record, written, at);
                }
                Choice::Unsure(table) => self.note_unsure_name(table, at),
            }
        }
        // A qualified column names its record.
        self.note_statement_fields(span, scope);
    }

    fn note_unsure_name(&mut self, table: Option<TableId>, span: Span) {
        if let Some(table) = table {
            self.note_lookup(SemanticLookup {
                span,
                table,
                named: Named::UnplacedTable,
            });
        }
    }

    /// The record that a bare name of a frame takes its field from, as the
    /// compiler chooses it: a record of an enclosing `FOR`, else a record that
    /// the code used before, else any table or temp-table.
    pub(super) fn frame_choice(&mut self, written: &str, scope: ScopeId) -> Choice {
        if !self.ctx.schema_loaded || written.contains('.') || self.is_local_name(written, scope) {
            return Choice::None;
        }
        let tree = &self.tree;
        let records = [NamespaceId::Buffers, NamespaceId::Tables];
        let mut blocks = Records::new();
        let mut used = Records::new();
        let mut temp_tables = Records::new();
        for sid in tree.ancestors(scope) {
            for namespace in records {
                let bindings = tree.get(sid).bindings.get(namespace);
                for (_, sym) in bindings.into_iter().flat_map(BindingMap::iter) {
                    let Some(source) = self.symbols.record_source(sym) else {
                        continue;
                    };
                    let symbol = self.symbols.get(sym);
                    if symbol.flags.contains(SymbolFlags::DEFAULT_RECORD) {
                        push_new(&mut blocks, source);
                    }
                    if symbol.read_count + symbol.write_count > 0 {
                        push_new(&mut used, source);
                    }
                    if matches!(source, RecordSource::TempTable(_)) {
                        push_new(&mut temp_tables, source);
                    }
                }
            }
        }
        for (&table, &sym) in &self.synth_buffers {
            let symbol = self.symbols.get(sym);
            if symbol.read_count + symbol.write_count > 0 {
                push_new(&mut used, RecordSource::Schema(table));
            }
        }
        for near in [&blocks, &used] {
            match self.choose(near, written) {
                Choice::None => {}
                found => return found,
            }
        }
        let mut all = temp_tables;
        all.extend(self.tables_with(written));
        self.choose(&all, written)
    }

    /// The one record of `records` with a field `written`. An exact name wins
    /// over an abbreviation.
    fn choose(&self, records: &[RecordSource], written: &str) -> Choice {
        for exact in [true, false] {
            let with: Records = records
                .iter()
                .copied()
                .filter(|record| match *record {
                    RecordSource::Schema(table) => {
                        self.schema_field(table, written, exact).is_some()
                    }
                    RecordSource::TempTable(tt) => self.temp_table_field(tt, written, 0).is_some(),
                })
                .collect();
            match with.as_slice() {
                [] => {}
                [one] => return Choice::One(*one),
                [..] => {
                    let table = with.iter().find_map(|record| match *record {
                        RecordSource::Schema(table) => Some(table),
                        RecordSource::TempTable(_) => None,
                    });
                    return Choice::Unsure(table);
                }
            }
        }
        Choice::None
    }

    /// The tables of the schema with a field `written`, at most two of each
    /// match: two are already no answer. Read once for each name.
    fn tables_with(&mut self, written: &str) -> Records {
        let atom = fold_atom(written);
        if let Some(found) = self
            .lazy
            .as_deref()
            .and_then(|lazy| lazy.tables_with.get(&atom))
        {
            return found.clone();
        }
        let schema = self.ctx.schema;
        let mut found = Records::new();
        for exact in [true, false] {
            found.extend(
                schema
                    .tables()
                    .filter(|(table, _)| self.schema_field(*table, written, exact).is_some())
                    .take(2)
                    .map(|(table, _)| RecordSource::Schema(table)),
            );
            if !found.is_empty() {
                break;
            }
        }
        self.lazy
            .get_or_insert_with(Default::default)
            .tables_with
            .insert(atom, found.clone());
        found
    }

    /// Resolve the bare name `expr` of a `FORM` item. False when the name takes
    /// no field this way, and the expression walk answers for it.
    pub(super) fn walk_frame_item(&mut self, expr: ExprId, scope: ScopeId) -> bool {
        let expr = self.ctx.pools.expr(expr);
        let ExpressionKind::Identifier(id) = &expr.kind else {
            return false;
        };
        let written = self.ctx.pools.ident(*id);
        let resolution = match self.frame_choice(written, scope) {
            Choice::None => return false,
            Choice::One(record) => {
                let atom = self.atom_of(id);
                let hit = match record {
                    RecordSource::Schema(table) => self
                        .schema_field(table, written, false)
                        .and_then(|position| {
                            let row = self.ctx.schema.get_by_id(table)?;
                            row.fields.get(usize::from(position))
                        })
                        .map(|f| FieldHit::Schema(table, ResolvedType::from_schema_field(f))),
                    RecordSource::TempTable(tt) => self.temp_table_field(tt, written, 0),
                };
                let Some(hit) = hit else {
                    return false;
                };
                let symbol = self.field_hit_symbol(hit, &atom, id);
                self.bump_count(symbol, AccessMode::Read);
                Resolution::Resolved(symbol)
            }
            Choice::Unsure(_) => Resolution::Unresolved {
                name: self.atom_of(id),
                reason: UnresolvedReason::External,
            },
        };
        self.note_site_as(expr.span, SiteTarget::Reference(expr.id), AccessMode::Read);
        self.references.insert(expr.id, resolution);
        true
    }
}

fn code_tokens(text: &str) -> impl Iterator<Item = Token> + '_ {
    oxabl_lexer::Lexer::new(text).filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
}

fn push_new(records: &mut Records, record: RecordSource) {
    if !records.contains(&record) {
        records.push(record);
    }
}

/// The unqualified names that are items of a frame or a browse, up to the frame
/// phrase, an `EXCEPT` list or the `ENABLE` list.
fn item_names(
    text: &str,
    tokens: impl Iterator<Item = Token>,
) -> impl Iterator<Item = std::ops::Range<usize>> {
    let mut tokens = tokens.peekable();
    let mut previous = None;
    std::iter::from_fn(move || {
        loop {
            let first = *tokens.peek()?;
            if matches!(first.kind, Kind::With | Kind::Except | Kind::Enable) {
                return None;
            }
            let before = previous.replace(first.kind);
            let Some(name) = next_name(&mut tokens, text) else {
                tokens.next();
                continue;
            };
            let next = tokens.peek().map(|t| t.kind);
            // An attribute, a type, a widget type, a declared frame variable, a
            // function, or the keyword of a format option (`WIDTH 10`).
            let no_item = matches!(
                before,
                Some(Kind::Colon | Kind::KwAs | Kind::Like | Kind::ViewAs)
            ) || matches!(
                next,
                Some(Kind::KwAs | Kind::Like | Kind::LeftParen | Kind::Colon)
            ) || matches!(first.kind, Kind::Skip | Kind::Space)
                || (first.kind != Kind::Identifier
                    && matches!(
                        next,
                        Some(Kind::StringLiteral | Kind::IntegerLiteral | Kind::DecimalLiteral)
                    ));
            if !no_item && !text[name.clone()].contains('.') {
                return Some(name);
            }
        }
    })
}
