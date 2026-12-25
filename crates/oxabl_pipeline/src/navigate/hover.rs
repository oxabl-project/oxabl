//! Hover: what the name or keyword at a position is, as short Markdown.
//!
//! A name is resolved as go to definition resolves it ([`Navigation::innermost`]),
//! so a hover and a definition never disagree about what a name means. The text
//! comes from the declaration as the parser read it: the expanded unit for a
//! local name, the class file for an inherited member, the program for a
//! procedure run through a handle, the loaded schema for a table or field, and
//! the documentation index for a built-in function, a statement keyword or a
//! system handle.
//!
//! A name that does not resolve, or that resolves to more than one thing, has
//! no hover.

use std::path::{Path, PathBuf};

use oxabl_ast::{
    AccessModifier, AstPools, BufferTarget, DataType, HandleParamKind, Identifier, OnKind,
    ParameterType, PropertyDef, Span, Statement, StatementKind, StmtId, StmtList, TempTableDef,
    TempTableField, TypeSource, child_lists, declared_name,
};
use oxabl_common::VirtualSpan;
use oxabl_flow::UnitKind;
use oxabl_lexer::{Kind, Token, tokenize};
use oxabl_semantic::{
    IndexedFileId, Resolution, ResolvedType, SiteTarget, SymbolId, SymbolKind, TableResolution,
    UnresolvedReason,
};

use oxabl_workspace::is_include_fragment;

mod builtin;
mod like;

use super::comments::DocSubject;
use super::folding::{Entry, Folding, Loaded};
use super::{Navigation, Parsed, Target, search};
use crate::effects::{Elsewhere, Routine};
use crate::keyword_docs::{DocKind, FUNCTION_ABBREVIATIONS, KEYWORD_DOCS, KeywordDoc};
use crate::outline::{access_name, data_type_name, direction_name};
use crate::schema_hover::{code, field_in, inline, plain, table_in};

/// The answer to a hover request.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Hover {
    /// Markdown.
    pub contents: String,
    /// The bytes of the hovered word in the hovered file, when the file writes
    /// it there (not when an include argument or a macro supplied it).
    pub span: Option<Span>,
    /// The procedure, function, method or program the name means, whose
    /// database effects a client can add
    /// ([`WorkspaceEffects::routine_markdown`](crate::WorkspaceEffects::routine_markdown)).
    pub routine: Option<Routine>,
    /// The table or the field of the schema that the hover is about.
    subject: Option<Subject>,
    /// Where the doc comment of the name is, which [`Navigation::add_doc`] reads.
    pub(super) doc: Option<DocSubject>,
}

/// A table of the schema, or one field of it, by name: the workspace pass that
/// counts its use reads a schema of its own.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Subject {
    /// `db.table` with two or more databases.
    table: String,
    field: Option<String>,
}

/// What a hover says at one name, before it is placed in a file.
struct Answer {
    contents: String,
    routine: Option<Routine>,
    subject: Option<Subject>,
    doc: Option<DocSubject>,
}

impl Hover {
    /// Add the line about the use of the table or the field that the hover is
    /// about, from the last workspace pass `index` made with `schema`. A hover
    /// about something else, and a name that `schema` does not have, get no
    /// line.
    pub fn add_usage(&mut self, index: &crate::usage::UsageIndex, schema: &oxabl_schema::Schema) {
        let Some(subject) = &self.subject else {
            return;
        };
        let line = crate::usage::exact_table(schema, None, &subject.table)
            .and_then(|id| crate::usage::usage_line(index, schema, id, subject.field.as_deref()));
        if let Some(line) = line {
            self.contents.push_str("\n\n");
            self.contents.push_str(&line);
        }
    }

    /// Add the database effects of the routine the hover names, from
    /// `effects`. Nothing is added when `effects` does not hold the routine.
    /// `unsaved` names the files the summaries read from disk that are open
    /// with other text: their effects are not known, so none are shown.
    pub fn add_effects(&mut self, effects: &crate::WorkspaceEffects, unsaved: &[PathBuf]) {
        let Some(mut text) = self
            .routine
            .as_ref()
            .and_then(|routine| effects.routine_markdown(routine))
        else {
            return;
        };
        if let Some(first) = unsaved.first() {
            let name = first.file_name().map_or_else(
                || first.display().to_string(),
                |n| n.to_string_lossy().into_owned(),
            );
            let more = match unsaved.len() {
                1 => String::new(),
                n => format!(" and {} more files", n - 1),
            };
            text = format!(
                "**Database effects**\n\nNot known: {}{more} has unsaved changes. \
                 Save to see the effects.",
                inline(&name)
            );
        }
        self.contents.push_str("\n\n---\n\n");
        self.contents.push_str(&text);
    }
}

/// Words that may stand between `DEFINE` and what it defines, and between a
/// parameter's direction and `PARAMETER`.
const DEFINE_MODIFIERS: &[&str] = &[
    "NEW",
    "GLOBAL",
    "SHARED",
    "PRIVATE",
    "PROTECTED",
    "PUBLIC",
    "PACKAGE-PRIVATE",
    "PACKAGE-PROTECTED",
    "STATIC",
    "ABSTRACT",
    "OVERRIDE",
    "SERIALIZABLE",
    "NON-SERIALIZABLE",
    "INPUT",
    "OUTPUT",
    "INPUT-OUTPUT",
    "RETURN",
];

/// How many tokens before the hovered one a statement may start for its head
/// to reach the hovered token.
const MAX_HEAD: usize = 6;

/// A signature longer than this, in characters, puts one parameter on a line.
const SIGNATURE_WIDTH: usize = 80;

impl Navigation<'_, '_> {
    /// What the name or keyword at byte `offset` of `file` is. `file` is the
    /// analysed file or an include its expansion read. `None` when there is
    /// nothing to say: no name there, a name that does not resolve, or one
    /// that resolves to several things.
    pub fn hover(&self, file: &Path, offset: u32) -> Option<Hover> {
        oxabl_common::hold_if_injected(oxabl_common::panic_sites::HOVER, &self.expanded.text);
        let file = search::normalize_lexically(file);
        if self.include_at(&file, offset).is_some() {
            return None;
        }
        let ids = self.file_ids(&file);
        // A cursor just after a name, as a click at its end gives, still means it.
        for at in [Some(offset), offset.checked_sub(1)].into_iter().flatten() {
            let Some(virt) = ids
                .iter()
                .find_map(|id| self.expanded.expanded_offset(*id, at))
            else {
                continue;
            };
            let unsettled = self.unsettled_hover(virt).map(Some);
            if let Some(answer) = unsettled.or_else(|| self.hover_at(virt)) {
                return answer.map(|answer| Hover {
                    contents: answer.contents,
                    span: self.word_span(&file, virt),
                    routine: answer.routine,
                    subject: answer.subject,
                    doc: answer.doc,
                });
            }
        }
        None
    }

    /// `None` when nothing at expanded offset `virt` has an answer,
    /// `Some(None)` when what is there has no hover.
    fn hover_at(&self, virt: u32) -> Option<Option<Answer>> {
        let answer = self.innermost(
            virt,
            &|sym| {
                self.symbol_hover(sym).map(|contents| Answer {
                    contents,
                    routine: self.symbol_routine(sym),
                    subject: self.symbol_subject(sym),
                    doc: self.symbol_doc(sym),
                })
            },
            &|target, span| {
                self.site_hover(target, span, virt).map(|hover| {
                    hover.map(|contents| Answer {
                        contents,
                        routine: self.site_routine(target, span),
                        subject: self.site_subject(target, span),
                        doc: self.site_doc(target, span),
                    })
                })
            },
            &Option::is_some,
            || None,
        );
        if answer.is_some() {
            return answer;
        }
        let answer = |contents, doc| {
            Some(Answer {
                contents,
                routine: None,
                subject: None,
                doc,
            })
        };
        if let Some(contents) = self.statement_hover(virt) {
            return Some(answer(contents, None));
        }
        let (contents, doc) = self.unnamed_hover(virt)?;
        Some(answer(contents, Some(DocSubject::Local(doc))))
    }

    /// The hover of a name that no symbol has: of a constructor, and of an
    /// `ENUM` and its values. With it the span that its doc is found by.
    fn unnamed_hover(&self, virt: u32) -> Option<(String, VirtualSpan)> {
        let token = self.token_at(virt)?;
        let word = VirtualSpan::new(token.start, token.end);
        let parsed = self.parsed();
        let source = Source::new(&self.expanded.text, parsed.tokens, &parsed.program.pools);
        let body = parsed
            .program
            .top_level()
            .find_map(|statement| match statement.kind {
                StatementKind::Class { body, .. } => Some(body),
                _ => None,
            });
        let constructor = body.and_then(|body| {
            parsed.program.pools.stmt_iter(body).find(|member| {
                matches!(member.kind, StatementKind::Constructor { .. })
                    && member.span.start <= virt
                    && virt < member.span.end
            })
        });
        if let Some(constructor) = constructor {
            // Its name is the word before its parameters, the first list of the
            // statement. A later word before a list is a call in its body.
            let name = parsed
                .tokens
                .iter()
                .filter(|t| t.kind != Kind::Comment)
                .skip_while(|t| t.start < constructor.span.start)
                .take_while(|t| t.kind != Kind::LeftParen)
                .last()?;
            if name.start == word.start {
                let at = VirtualSpan::new(constructor.span.start, constructor.span.start);
                return Some((code(&source.signature(constructor)?), at));
            }
        }
        let found = oxabl_apimodel::first_enum(&self.expanded.text, parsed.tokens)?;
        let text = |span: Span| &self.expanded.text[span.start as usize..span.end as usize];
        let holds = |span: &Span| span.start <= virt && virt < span.end;
        let at = |span: Span| VirtualSpan::new(span.start, span.end);
        if holds(&found.name) {
            return Some((code(&format!("ENUM {}", text(found.name))), at(found.name)));
        }
        let value = *found.values.iter().find(|value| holds(value))?;
        Some((
            format!(
                "{}\n\nDeclared in {}.",
                code(&format!("DEFINE ENUM {}", text(value))),
                inline(text(found.name))
            ),
            at(value),
        ))
    }

    /// The hover of a record name that no one table answers, or of a field
    /// read through it: each candidate of an ambiguous name, and the table of
    /// the known databases for an uncertain one.
    fn unsettled_hover(&self, virt: u32) -> Option<Answer> {
        let (resolution, field) = self.unsettled_at(virt)?;
        let schema = &self.run.config().schema;
        let shown = |table| match field {
            None => table_in(schema, table),
            Some(name) => self.field_hover(table, name),
        };
        match resolution {
            TableResolution::Uncertain { best, .. } => Some(Answer {
                contents: format!(
                    "{}\n\nNot certain: a database that oxabl does not know could hold this name.",
                    shown(*best)?
                ),
                routine: None,
                subject: self.subject_of(*best, field),
                doc: None,
            }),
            TableResolution::Ambiguous {
                candidates,
                truncated,
            } => {
                let mut parts: Vec<String> = candidates
                    .iter()
                    .filter_map(|table| shown(*table))
                    .collect();
                if parts.is_empty() {
                    return None;
                }
                if *truncated {
                    parts.push("There are more candidates.".to_string());
                }
                parts.push("ambiguous: compile error 425".to_string());
                Some(Answer {
                    contents: parts.join("\n\n---\n\n"),
                    routine: None,
                    subject: None,
                    doc: None,
                })
            }
            TableResolution::One(_) | TableResolution::NotKnown { .. } => None,
        }
    }

    fn subject_of(&self, table: oxabl_schema::TableId, field: Option<&str>) -> Option<Subject> {
        let schema = &self.run.config().schema;
        let def = schema.get_by_id(table)?;
        let field = match field {
            None => None,
            Some(name) => match def.resolve_field_by_name(name) {
                oxabl_schema::FieldResolution::Unique(found) => Some(found.display_name.clone()),
                _ => return None,
            },
        };
        Some(Subject {
            table: schema.qualified_name(table).to_string(),
            field,
        })
    }

    /// The subject of [`Self::symbol_hover`].
    fn symbol_subject(&self, sym: SymbolId) -> Option<Subject> {
        let symbols = &self.model.semantic.symbols;
        let symbol = symbols.get(sym);
        match symbols.field_table(sym) {
            Some(table) => self.subject_of(table, Some(symbol.name.as_ref())),
            None => self.subject_of(self.table_of(symbol)?, None),
        }
    }

    /// The subject of [`Self::site_hover`].
    fn site_subject(&self, target: &SiteTarget, span: VirtualSpan) -> Option<Subject> {
        let sym = match target {
            SiteTarget::Reference(node) | SiteTarget::Run(node) | SiteTarget::Using(node) => {
                match self.model.semantic.references.get(*node)? {
                    Resolution::Resolved(sym) => *sym,
                    Resolution::Unresolved { .. } => return None,
                }
            }
            SiteTarget::Symbol(sym) => *sym,
            SiteTarget::Table(table) => return self.subject_of(*table, None),
            SiteTarget::SchemaField(table) => {
                return self.subject_of(*table, Some(self.text(span)?));
            }
            SiteTarget::Type(_) => return None,
        };
        self.symbol_subject(sym)
    }

    /// Where the doc of what a site names is, as [`Self::site_hover`] reads the
    /// site.
    pub(super) fn site_doc(&self, target: &SiteTarget, span: VirtualSpan) -> Option<DocSubject> {
        let references = &self.model.semantic.references;
        let resolved = |resolution: &Resolution| match resolution {
            Resolution::Resolved(sym) => self.symbol_doc(*sym),
            Resolution::Unresolved { .. } => None,
        };
        match target {
            SiteTarget::Reference(node) | SiteTarget::Using(node) => {
                resolved(references.get(*node)?)
            }
            SiteTarget::Run(node) => {
                let resolution = references.get(*node)?;
                let program = matches!(resolution, Resolution::Resolved(sym)
                    if self.model.semantic.symbols.program_file(*sym).is_some());
                match self.handle_call_targets(span).filter(|_| !program) {
                    Some(targets) => {
                        let [Target { path, .. }] = targets.as_slice() else {
                            return None;
                        };
                        let name = self.text(span)?.trim().trim_matches(['"', '\'']);
                        Some(DocSubject::Procedure {
                            path: path.clone(),
                            name: name.to_string(),
                        })
                    }
                    None => resolved(resolution),
                }
            }
            SiteTarget::Type(resolution) => resolved(resolution),
            SiteTarget::Symbol(sym) => self.symbol_doc(*sym),
            SiteTarget::Table(_) | SiteTarget::SchemaField(_) => None,
        }
    }

    pub(super) fn symbol_doc(&self, sym: SymbolId) -> Option<DocSubject> {
        let symbols = &self.model.semantic.symbols;
        let symbol = symbols.get(sym);
        if symbols.builtin_class(sym).is_some() || symbols.builtin_member(sym).is_some() {
            return None;
        }
        if let Some(file) = symbols.program_file(sym) {
            return Some(DocSubject::Program(self.path_of(file)?));
        }
        if let Some(file) = symbols.class_file(sym) {
            return Some(DocSubject::Class(self.path_of(file)?));
        }
        if let Some(file) = symbols.member_file(sym) {
            return Some(DocSubject::Member {
                path: self.path_of(file)?,
                kind: symbol.kind,
                name: symbol.name.to_string(),
            });
        }
        (symbol.declaration != oxabl_ast::NodeId::DUMMY)
            .then_some(DocSubject::Local(symbol.name_span))
    }

    /// The routine a site names, as [`Self::site_hover`] reads the site.
    fn site_routine(&self, target: &SiteTarget, span: VirtualSpan) -> Option<Routine> {
        let references = &self.model.semantic.references;
        match target {
            SiteTarget::Reference(node) => match references.get(*node)? {
                Resolution::Resolved(sym) => self.symbol_routine(*sym),
                Resolution::Unresolved { .. } => None,
            },
            SiteTarget::Run(node) => match references.get(*node)? {
                Resolution::Resolved(sym)
                    if self.model.semantic.symbols.program_file(*sym).is_some() =>
                {
                    self.symbol_routine(*sym)
                }
                _ if let Some(targets) = self.handle_call_targets(span) => {
                    let [
                        Target {
                            path,
                            span: Some(declared),
                        },
                    ] = targets.as_slice()
                    else {
                        return None;
                    };
                    let name = self.text(span)?.trim().trim_matches(['"', '\'']);
                    // The declaration in the handle's program may be a prototype.
                    let text = self.run.file_system().read(path).ok()?;
                    let parsed = Parsed::of(&text);
                    let source = Source::new(&text, &parsed.tokens, &parsed.program.pools);
                    let found = find_declaration(
                        &parsed.program.pools,
                        parsed.program.statements,
                        VirtualSpan::new(declared.start, declared.end),
                    )?;
                    Some(Routine::Unit {
                        file: path.clone(),
                        kind: UnitKind::Procedure,
                        name: name.to_string(),
                        elsewhere: procedure_elsewhere(&source, found.statement),
                    })
                }
                Resolution::Resolved(sym) => self.symbol_routine(*sym),
                Resolution::Unresolved { .. } => None,
            },
            SiteTarget::Symbol(sym) => self.symbol_routine(*sym),
            _ => None,
        }
    }

    /// The routine `sym` is: a program, or a procedure, function or method
    /// declared in the unit or in a class file.
    fn symbol_routine(&self, sym: SymbolId) -> Option<Routine> {
        let symbols = &self.model.semantic.symbols;
        let symbol = symbols.get(sym);
        if let Some(file) = symbols.program_file(sym) {
            return Some(Routine::Program(self.path_of(file)?));
        }
        if !matches!(symbol.kind, SymbolKind::Procedure | SymbolKind::Function) {
            return None;
        }
        if let Some(file) = symbols.member_file(sym) {
            let path = self.path_of(file)?;
            let name = symbol.name.as_ref();
            let text = self.run.file_system().read(&path).ok()?;
            let parsed = Parsed::of(&text);
            let source = Source::new(&text, &parsed.tokens, &parsed.program.pools);
            let elsewhere = method_elsewhere(&source, parsed.program.statements, name, None);
            return Some(Routine::Unit {
                file: path,
                kind: UnitKind::Method,
                name: name.to_string(),
                elsewhere,
            });
        }
        if symbol.declaration == oxabl_ast::NodeId::DUMMY {
            return None;
        }
        let parsed = self.parsed();
        let found = find_declaration(
            &parsed.program.pools,
            parsed.program.statements,
            symbol.name_span,
        )?;
        let (kind, name) = match &found.statement.kind {
            StatementKind::Procedure { name, .. } => (UnitKind::Procedure, name),
            StatementKind::Function { name, .. } => (UnitKind::Function, name),
            StatementKind::Method { name, .. } => (UnitKind::Method, name),
            _ => return None,
        };
        let source = Source::new(&self.expanded.text, parsed.tokens, &parsed.program.pools);
        let elsewhere = match &found.statement.kind {
            StatementKind::Method { .. } => method_elsewhere(
                &source,
                parsed.program.statements,
                source.name(name),
                Some(found.statement.span),
            ),
            StatementKind::Procedure { .. } => procedure_elsewhere(&source, found.statement),
            _ => None,
        };
        Some(Routine::Unit {
            file: self.root_path()?,
            kind,
            name: source.name(name).to_string(),
            elsewhere,
        })
    }

    fn site_hover(
        &self,
        target: &SiteTarget,
        span: VirtualSpan,
        virt: u32,
    ) -> Option<Option<String>> {
        let references = &self.model.semantic.references;
        match target {
            // A member of a .NET type of the catalog resolves to no symbol, so
            // the catalog is asked before the reference is read as a built-in
            // function.
            SiteTarget::Reference(node) if let Some(text) = self.dotnet_member_hover(*node) => {
                Some(Some(text))
            }
            SiteTarget::Reference(node) => match references.get(*node)? {
                Resolution::Resolved(sym) => Some(self.symbol_hover(*sym)),
                Resolution::Unresolved {
                    name,
                    reason: UnresolvedReason::External,
                } => Some(self.builtin_function_hover(*node, name.as_ref(), span, virt)),
                Resolution::Unresolved { .. } => Some(None),
            },
            SiteTarget::Run(node) => match references.get(*node)? {
                Resolution::Resolved(sym)
                    if self.model.semantic.symbols.program_file(*sym).is_some() =>
                {
                    Some(self.symbol_hover(*sym))
                }
                _ if let Some(targets) = self.handle_call_targets(span) => {
                    Some(self.handle_call_hover(&targets))
                }
                Resolution::Resolved(sym) => Some(self.symbol_hover(*sym)),
                Resolution::Unresolved { .. } => Some(None),
            },
            SiteTarget::Using(node) => match references.get(*node)? {
                Resolution::Resolved(sym) => Some(self.symbol_hover(*sym)),
                Resolution::Unresolved { .. } => Some(None),
            },
            SiteTarget::Type(Resolution::Unresolved {
                reason: UnresolvedReason::External,
                ..
            }) if let Some(text) = self.dotnet_type_hover(span) => Some(Some(text)),
            SiteTarget::Type(resolution) => match resolution {
                Resolution::Resolved(sym) => Some(self.symbol_hover(*sym)),
                Resolution::Unresolved { .. } => Some(None),
            },
            SiteTarget::Symbol(sym) => Some(self.symbol_hover(*sym)),
            SiteTarget::Table(table) => Some(self.table_hover(*table)),
            SiteTarget::SchemaField(table) => Some(
                self.text(span)
                    .and_then(|name| self.field_hover(*table, name)),
            ),
        }
    }

    /// The member of the catalog of .NET types that the member access or call
    /// `node` resolved to: its signature, every declaration of its name on the
    /// type that declares it, and where it is declared.
    fn dotnet_member_hover(&self, node: oxabl_ast::NodeId) -> Option<String> {
        let catalog = self.run.config().dotnet.as_ref()?.catalog();
        let found = self.model.semantic.symbols.dotnet_member(node)?;
        let owner = catalog.type_at(found.owner)?;
        let member = found.member(catalog)?;
        let overloads: Vec<&oxabl_dotnet::DotnetMember> = owner
            .members_named(&member.name)
            .filter(|other| other.kind == member.kind && !std::ptr::eq(*other, member))
            .collect();
        Some(crate::dotnet::member_hover(owner, member, &overloads))
    }

    /// The type of the catalog of .NET types that the type name at `span` is,
    /// read through the file's own `USING` statements as the resolve pass reads
    /// them.
    fn dotnet_type_hover(&self, span: VirtualSpan) -> Option<String> {
        let catalog = self.run.config().dotnet.as_ref()?.catalog();
        let raw = self.text(span)?.trim();
        let imports = self
            .model
            .semantic
            .symbols
            .imports()
            .cloned()
            .unwrap_or_default();
        let id = imports.dotnet_type(catalog, raw)?;
        Some(crate::dotnet::type_hover(catalog.type_at(id)?))
    }

    pub(crate) fn symbol_hover(&self, sym: SymbolId) -> Option<String> {
        let symbols = &self.model.semantic.symbols;
        let symbol = symbols.get(sym);
        if let Some(ty) = symbols.builtin_class(sym) {
            return Some(builtin::type_hover(ty));
        }
        if let Some(row) = symbols.builtin_member(sym) {
            return Some(builtin::member_hover(symbols, sym, row, &|row| {
                self.builtin_member_docs(row)
            }));
        }
        if let Some(file) = symbols.program_file(sym) {
            return self.program_hover(file);
        }
        if let Some(file) = symbols.class_file(sym) {
            return self.class_hover(file);
        }
        if let Some(file) = symbols.member_file(sym) {
            return self.member_hover(file, symbol.kind, symbol.name.as_ref());
        }
        if let Some(table) = symbols.field_table(sym) {
            return self.field_hover(table, symbol.name.as_ref());
        }
        if let Some(table) = self.table_of(symbol) {
            return self.table_hover(table);
        }
        if symbol.kind == SymbolKind::BuiltIn {
            return find_doc(DocKind::SystemHandle, symbol.name.as_ref()).map(doc_markdown);
        }
        if symbol.declaration == oxabl_ast::NodeId::DUMMY {
            return None;
        }
        let parsed = self.parsed();
        let folding = self.folding();
        let source =
            Source::new(&self.expanded.text, parsed.tokens, &parsed.program.pools).folded(&folding);
        let found = find_declaration(
            &parsed.program.pools,
            parsed.program.statements,
            symbol.name_span,
        )?;
        let mut out = source.declaration(&found)?;
        if found.field.is_none()
            && symbol.kind == SymbolKind::TempTable
            && let Some(shape) =
                self.temp_table_shape(found.statement, &parsed.program.pools, Some(sym))
        {
            out.push_str("\n\n");
            out.push_str(&shape);
        }
        if let Some(note) = self.like_note(&found, symbol.data_type.as_ref()) {
            out.push_str("\n\n");
            out.push_str(&note);
        }
        if let Some(overloads) = symbols.method_overloads(sym)
            && overloads.len() > 1
        {
            out.push_str(&format!("\n\n{} overloads", overloads.len()));
        }
        Some(out)
    }

    /// The type a `LIKE` declaration takes, when the analysis knows it: the
    /// declared symbol's type, or the type of what the name after `LIKE`
    /// resolved to.
    fn like_note(&self, found: &Declaration, data_type: Option<&ResolvedType>) -> Option<String> {
        let like = match found.statement_kind_type_source()? {
            TypeSource::Like { source } => source,
            TypeSource::Explicit(_) => return None,
        };
        let known = |t: &&ResolvedType| !matches!(t, ResolvedType::Unknown | ResolvedType::Error);
        let schema = &self.run.config().schema;
        let shown = match data_type.filter(known) {
            Some(data_type) => data_type
                .display_abl(&self.model.semantic.symbols, schema)
                .to_string(),
            None => self.like_source_type(like.span)?,
        };
        Some(format!(
            "{} is {}.",
            inline(&format!(
                "LIKE {}",
                self.parsed().program.pools.ident(*like)
            )),
            inline(&shown)
        ))
    }

    /// The type of the field or variable that the name at `span` (after a
    /// `LIKE`) resolved to.
    fn like_source_type(&self, span: Span) -> Option<String> {
        let symbols = &self.model.semantic.symbols;
        let schema = &self.run.config().schema;
        let mut sites: Vec<_> = symbols
            .sites()
            .iter()
            .filter(|site| span.start <= site.span.start && site.span.end <= span.end)
            .collect();
        // The field is the last part of the name.
        sites.sort_by_key(|site| std::cmp::Reverse(site.span.start));
        sites.into_iter().find_map(|site| {
            let data_type = match &site.target {
                SiteTarget::SchemaField(table) => {
                    let table = schema.get_by_id(*table)?;
                    match table.resolve_field_by_name(self.text(site.span)?) {
                        oxabl_schema::FieldResolution::Unique(field) => {
                            ResolvedType::from_schema_field(field)
                        }
                        _ => return None,
                    }
                }
                SiteTarget::Reference(node) => match self.model.semantic.references.get(*node)? {
                    Resolution::Resolved(sym) => symbols.get(*sym).data_type.clone()?,
                    Resolution::Unresolved { .. } => return None,
                },
                SiteTarget::Symbol(sym) => symbols.get(*sym).data_type.clone()?,
                _ => return None,
            };
            (!matches!(data_type, ResolvedType::Unknown | ResolvedType::Error))
                .then(|| data_type.display_abl(symbols, schema).to_string())
        })
    }

    /// A built-in function, when the cursor is on its name.
    ///
    /// The name must be written as a call (`name(`). The analysis leaves a
    /// name unresolved when it cannot see where it is declared (an include
    /// analysed alone, a class whose ancestor oxabl did not read), so a bare
    /// `interval` may be a variable or a property. There, a call may also be a
    /// user function of the includer or an inherited method (`Compare(...)`),
    /// so only a reserved name, which no routine can have, is a built-in.
    fn builtin_function_hover(
        &self,
        node: oxabl_ast::NodeId,
        name: &str,
        span: VirtualSpan,
        virt: u32,
    ) -> Option<String> {
        self.builtin_function_doc(node, name, span, virt)
            .map(doc_markdown)
    }

    /// The documentation entry of the built-in function that the call at
    /// `virt` names, under the rules of [`Self::builtin_function_hover`].
    pub(super) fn builtin_function_doc(
        &self,
        node: oxabl_ast::NodeId,
        name: &str,
        span: VirtualSpan,
        virt: u32,
    ) -> Option<&'static KeywordDoc> {
        let token = self.token_at(virt)?;
        if token.start != span.start {
            return None;
        }
        let tokens = &self.parsed().tokens;
        let at = tokens.partition_point(|t| t.start < token.start);
        let called = tokens[at + 1..]
            .iter()
            .find(|t| t.kind != Kind::Comment)
            .is_some_and(|t| t.kind == Kind::LeftParen);
        if !called {
            return None;
        }
        let doc = find_doc(DocKind::Function, full_function_name(name))?;
        if !doc.reserved && self.may_hide_routines(node) {
            return None;
        }
        Some(doc)
    }

    /// Whether a routine that this unit cannot see may have the name of the
    /// call `node`: the unit is an include analysed alone, it misses the text
    /// of an include, or the call is in a class with an ancestor that was not
    /// read.
    pub(super) fn may_hide_routines(&self, node: oxabl_ast::NodeId) -> bool {
        self.run.file().is_some_and(is_include_fragment)
            || self.expanded.lost_include_text()
            || self.model.semantic.symbols.may_be_member_call(node)
    }

    /// The statement whose head holds the token at `virt`.
    fn statement_hover(&self, virt: u32) -> Option<String> {
        self.statement_doc(virt).map(doc_markdown)
    }

    /// The documentation entry of the statement whose head holds the token at
    /// `virt`.
    pub(super) fn statement_doc(&self, virt: u32) -> Option<&'static KeywordDoc> {
        let parsed = self.parsed();
        let source = Source::new(&self.expanded.text, parsed.tokens, &parsed.program.pools);
        let words: Vec<&Token> = parsed
            .tokens
            .iter()
            .filter(|t| t.kind != Kind::Comment)
            .collect();
        let at = words.iter().position(|t| t.start <= virt && virt < t.end)?;
        let starts = statement_starts(&parsed.program.pools, parsed.program.statements);
        for first in (at.saturating_sub(MAX_HEAD)..=at).rev() {
            if starts.binary_search(&{ words[first].start }).is_ok() {
                let (doc, end) = longest_statement(&source, &words[first..])?;
                return (at < first + end).then_some(doc);
            }
        }
        None
    }

    /// The token of the expanded unit that holds `virt`.
    fn token_at(&self, virt: u32) -> Option<&Token> {
        let tokens = &self.parsed().tokens;
        let at = tokens.partition_point(|t| t.end <= virt);
        tokens
            .get(at)
            .filter(|t| t.start <= virt && t.kind != Kind::Comment)
    }

    /// The bytes in `file` of the token at `virt`.
    fn word_span(&self, file: &Path, virt: u32) -> Option<Span> {
        let token = self.token_at(virt)?;
        let span = VirtualSpan::new(token.start, token.end);
        let Target { path, span } = self.place(span)?;
        (path == file).then_some(span).flatten()
    }

    fn program_hover(&self, file: IndexedFileId) -> Option<String> {
        let path = self.path_of(file)?;
        Some(code(&format!("RUN {}", self.shown_path(&path))))
    }

    /// `path` relative to the include path entry that holds it.
    fn shown_path(&self, path: &Path) -> String {
        let config = self.run.config();
        let entries = config.include_paths_from(self.search_base.as_deref());
        entries
            .iter()
            .filter_map(|entry| path.strip_prefix(search::normalize_lexically(entry)).ok())
            .min_by_key(|relative| relative.components().count())
            .unwrap_or(path)
            .to_string_lossy()
            .replace('\\', "/")
    }

    fn class_hover(&self, file: IndexedFileId) -> Option<String> {
        let path = self.path_of(file)?;
        let text = self.run.file_system().read(&path).ok()?;
        let parsed = Parsed::of(&text);
        let source = Source::new(&text, &parsed.tokens, &parsed.program.pools);
        parsed
            .program
            .top_level()
            .find_map(|statement| class_header(&source, statement))
            .or_else(|| {
                let found = oxabl_apimodel::first_enum(&text, &parsed.tokens)?;
                let header = &text[found.header.start as usize..found.header.end as usize];
                let words: Vec<&str> = header.trim_end_matches(':').split_whitespace().collect();
                Some(words.join(" "))
            })
            .map(|header| code(&header))
    }

    /// Each declaration of member `name` in the class file `file`.
    pub(crate) fn member_hover(
        &self,
        file: IndexedFileId,
        kind: SymbolKind,
        name: &str,
    ) -> Option<String> {
        let path = self.path_of(file)?;
        let text = self.run.file_system().read(&path).ok()?;
        let loaded = Loaded::new(text.clone(), Parsed::of(&text));
        // A parameter list that holds an include shows it as one entry, when
        // the file's expansion is whole.
        let expand = loaded
            .class_scan()
            .is_some_and(|scan| scan.includes.in_parameters);
        let view = loaded
            .view(self, &path, expand)
            .or_else(|| loaded.view(self, &path, false))?;
        let source = view.source();
        let class =
            view.pools
                .stmt_iter(view.statements)
                .find_map(|statement| match &statement.kind {
                    StatementKind::Class { name, body, .. }
                    | StatementKind::Interface { name, body, .. } => Some((name, body)),
                    _ => None,
                });
        let Some((class_name, body)) = class else {
            return enum_value_hover(&text, &loaded.parsed.tokens, name);
        };
        let lines: Vec<String> = view
            .pools
            .stmt_iter(*body)
            .filter(|member| {
                member_named(&source, member, kind, name) && view.written_here(member.span.start)
            })
            .filter_map(|member| {
                let mut text = source.declaration(&Declaration {
                    statement: member,
                    routine: None,
                    field: None,
                    trigger_buffer: None,
                })?;
                if let Some(shape) = self.temp_table_shape(member, view.pools, None) {
                    text.push_str("\n\n");
                    text.push_str(&shape);
                }
                Some(text)
            })
            .collect();
        if lines.is_empty() {
            return None;
        }
        Some(format!(
            "{}\n\nDeclared in {}.",
            lines.join("\n\n"),
            inline(source.name(class_name))
        ))
    }

    /// The procedure that `RUN p IN h` runs, when the handle runs one program
    /// and its text declares `p` once.
    fn handle_call_hover(&self, targets: &[Target]) -> Option<String> {
        let [
            Target {
                path,
                span: Some(span),
            },
        ] = targets
        else {
            return None;
        };
        let text = self.run.file_system().read(path).ok()?;
        let loaded = Loaded::new(text.clone(), Parsed::of(&text));
        let raw = Source::new(
            &loaded.text,
            &loaded.parsed.tokens,
            &loaded.parsed.program.pools,
        );
        let written = find_declaration(
            &loaded.parsed.program.pools,
            loaded.parsed.program.statements,
            VirtualSpan::new(span.start, span.end),
        )?;
        // An include in the procedure shows as one entry of its parameters,
        // when the file's expansion is whole.
        let expand = !raw
            .includes_in(
                written.statement.span.start,
                written.statement.span.end,
                &[],
            )
            .is_empty();
        let signature = expand
            .then(|| {
                let view = loaded.view(self, path, true)?;
                let found = find_declaration(view.pools, view.statements, view.locate(*span)?)?;
                view.source().declaration(&found)
            })
            .flatten()
            .or_else(|| raw.declaration(&written))?;
        Some(format!(
            "{signature}\n\nIn {}.",
            inline(&self.shown_path(path))
        ))
    }

    fn table_hover(&self, table: oxabl_schema::TableId) -> Option<String> {
        table_in(&self.run.config().schema, table)
    }

    fn field_hover(&self, table: oxabl_schema::TableId, name: &str) -> Option<String> {
        let schema = &self.run.config().schema;
        match schema.get_by_id(table)?.resolve_field_by_name(name) {
            oxabl_schema::FieldResolution::Unique(field) => field_in(schema, table, field),
            _ => None,
        }
    }
}

/// A declaration found in a parsed text: the statement, the procedure,
/// function or method that holds it, and the temp-table field it names.
pub(super) struct Declaration<'a> {
    pub(super) statement: &'a Statement,
    routine: Option<&'a Statement>,
    field: Option<&'a TempTableField>,
    trigger_buffer: Option<TriggerBuffer<'a>>,
}

/// A `NEW BUFFER` or `OLD BUFFER` name of a database trigger.
#[derive(Clone, Copy)]
struct TriggerBuffer<'a> {
    /// `NEW` or `OLD`.
    which: &'static str,
    name: &'a Identifier,
    table: &'a Identifier,
}

impl Declaration<'_> {
    /// Whether an `&IF` chooses the declared type.
    fn chosen_type(&self) -> bool {
        let property = match &self.statement.kind {
            StatementKind::Property(def) => Some(&def.data_type),
            _ => None,
        };
        let explicit = match self.statement_kind_type_source() {
            Some(TypeSource::Explicit(data_type)) => Some(data_type),
            _ => property,
        };
        matches!(explicit, Some(DataType::PreprocIf(_)))
    }

    fn statement_kind_type_source(&self) -> Option<&TypeSource> {
        if let Some(field) = self.field {
            return Some(&field.type_source);
        }
        match &self.statement.kind {
            StatementKind::VariableDeclaration { type_source, .. } => Some(type_source),
            StatementKind::DefineParameter {
                param_type: ParameterType::Variable { type_source, .. },
                ..
            } => Some(type_source),
            _ => None,
        }
    }
}

/// The statement that declares the name at `name`, found by the span of the
/// declared name.
pub(super) fn find_declaration<'a>(
    pools: &'a AstPools,
    statements: StmtList,
    name: VirtualSpan,
) -> Option<Declaration<'a>> {
    let span = Span {
        start: name.start,
        end: name.end,
    };
    let mut stack: Vec<(&[StmtId], Option<&Statement>)> = vec![(pools.stmts(statements), None)];
    while let Some((list, routine)) = stack.pop() {
        for statement in list.iter().map(|&id| pools.stmt(id)) {
            if statement.span.start > span.start || span.end > statement.span.end {
                continue;
            }
            if let Some(found) = declares(statement, span, routine) {
                return Some(found);
            }
            let inner = match &statement.kind {
                StatementKind::Procedure { .. }
                | StatementKind::Function { .. }
                | StatementKind::Method { .. }
                | StatementKind::Constructor { .. }
                | StatementKind::Property { .. }
                | StatementKind::DefineEvent { .. } => Some(statement),
                _ => routine,
            };
            if let StatementKind::VariableDeclarationList(list) = &statement.kind {
                stack.push((pools.stmts(*list), inner));
            }
            child_lists(pools, statement, |list| stack.push((list, inner)));
        }
    }
    None
}

/// `statement` as the declaration of the name at `span`, when it declares it.
fn declares<'a>(
    statement: &'a Statement,
    span: Span,
    routine: Option<&'a Statement>,
) -> Option<Declaration<'a>> {
    let found = |field| Declaration {
        statement,
        routine,
        field,
        trigger_buffer: None,
    };
    let trigger = match &statement.kind {
        StatementKind::On {
            kind:
                OnKind::DbEvent {
                    target,
                    referencing,
                    ..
                },
        } => Some((target, &**referencing)),
        StatementKind::TriggerProcedure(def) => Some((&def.target, &def.referencing)),
        _ => None,
    };
    if let Some((table, referencing)) = trigger {
        let names = [
            ("NEW", &referencing.new_buffer),
            ("OLD", &referencing.old_buffer),
        ];
        return names.into_iter().find_map(|(which, name)| {
            let name = name.as_ref().filter(|name| name.span == span)?;
            Some(Declaration {
                trigger_buffer: Some(TriggerBuffer { which, name, table }),
                ..found(None)
            })
        });
    }
    if let StatementKind::DefineTempTable(def) = &statement.kind
        && let Some(field) = def.fields.iter().find(|field| field.name.span == span)
    {
        return Some(found(Some(field)));
    }
    let name = declared_name(&statement.kind)?;
    (name.span == span).then(|| found(None))
}

/// Where the body of a `PROCEDURE` prototype runs: `IN SUPER` in a super
/// procedure, `IN h` in the procedure the handle names. `None` for a
/// definition with a body, and for `EXTERNAL`, a library entry point that
/// touches no database.
fn procedure_elsewhere(source: &Source, statement: &Statement) -> Option<Elsewhere> {
    let StatementKind::Procedure {
        is_prototype: true,
        is_external: false,
        ..
    } = &statement.kind
    else {
        return None;
    };
    let tail = source.prototype_tail(statement);
    let words: Vec<&str> = tail.split_whitespace().collect();
    if words.len() >= 2
        && words[0].eq_ignore_ascii_case("IN")
        && words[1].eq_ignore_ascii_case("SUPER")
    {
        Some(Elsewhere::SuperProcedure)
    } else {
        Some(Elsewhere::Handle)
    }
}

/// Whether a call of method `name` of the class in `statements` may run
/// another body: an interface method's body is its implementation's; a
/// class method's may be a subclass's when the class is not `FINAL` and a
/// method of that name (the one at `at`, or any overload) is not `FINAL`,
/// `PRIVATE` or `STATIC`. No class found counts as an override.
fn method_elsewhere(
    source: &Source,
    statements: StmtList,
    name: &str,
    at: Option<Span>,
) -> Option<Elsewhere> {
    let pools = source.pools();
    let class = pools.stmt_iter(statements).find(|statement| {
        matches!(
            statement.kind,
            StatementKind::Class { .. } | StatementKind::Interface { .. }
        ) && at.is_none_or(|at| statement.span.start <= at.start && at.end <= statement.span.end)
    });
    let body = match class.map(|c| &c.kind) {
        Some(StatementKind::Class { is_final, body, .. }) => {
            if *is_final {
                return None;
            }
            body
        }
        Some(StatementKind::Interface { .. }) => return Some(Elsewhere::Implementation),
        _ => return Some(Elsewhere::Override),
    };
    let overridable = pools.stmt_iter(*body).any(|member| {
        let StatementKind::Method {
            name: declared,
            access,
            is_static,
            ..
        } = &member.kind
        else {
            return false;
        };
        source.name(declared).eq_ignore_ascii_case(name)
            && at.is_none_or(|at| member.span == at)
            && !*is_static
            && *access != AccessModifier::Private
            && !source.method_is_final(member)
    });
    overridable.then_some(Elsewhere::Override)
}

/// Whether class member `member` declares `name` as a symbol of `kind`.
pub(super) fn member_named(
    source: &Source,
    member: &Statement,
    kind: SymbolKind,
    name: &str,
) -> bool {
    let declared = match (&member.kind, kind) {
        (StatementKind::Method { name, .. }, SymbolKind::Function) => name,
        (StatementKind::Property(def), SymbolKind::Property) => &def.name,
        (StatementKind::VariableDeclaration { name, .. }, SymbolKind::Variable) => name,
        (StatementKind::DefineEvent { name, .. }, SymbolKind::Event) => name,
        (StatementKind::DefineBuffer { name, .. }, SymbolKind::Buffer) => name,
        (StatementKind::DefineTempTable(def), SymbolKind::TempTable) => &def.name,
        (StatementKind::DefineDataset(def), SymbolKind::Dataset) => &def.name,
        _ => return false,
    };
    source.name(declared).eq_ignore_ascii_case(name)
}

/// The value `name` of the `ENUM` of a class file.
fn enum_value_hover(text: &str, tokens: &[Token], name: &str) -> Option<String> {
    let found = oxabl_apimodel::first_enum(text, tokens)?;
    let word = |span: Span| &text[span.start as usize..span.end as usize];
    let value = found
        .values
        .iter()
        .map(|&v| word(v))
        .find(|v| v.eq_ignore_ascii_case(name))?;
    Some(format!(
        "{}\n\nDeclared in {}.",
        code(&format!("DEFINE ENUM {value}")),
        inline(word(found.name))
    ))
}

/// `CLASS a.B INHERITS a.Base IMPLEMENTS a.I`, or the `INTERFACE` header.
fn class_header(source: &Source, statement: &Statement) -> Option<String> {
    match &statement.kind {
        StatementKind::Class {
            name,
            inherits,
            implements,
            is_abstract,
            is_final,
            ..
        } => {
            let mut header = format!("CLASS {}", source.name(name));
            if let Some(parent) = inherits {
                header.push_str(&format!(" INHERITS {}", source.name(parent)));
            }
            if !implements.is_empty() {
                let names: Vec<&str> = implements.iter().map(|i| source.name(i)).collect();
                header.push_str(&format!(" IMPLEMENTS {}", names.join(", ")));
            }
            if *is_abstract {
                header.push_str(" ABSTRACT");
            }
            if *is_final {
                header.push_str(" FINAL");
            }
            Some(header)
        }
        StatementKind::Interface { name, inherits, .. } => {
            let mut header = format!("INTERFACE {}", source.name(name));
            if !inherits.is_empty() {
                let names: Vec<&str> = inherits.iter().map(|i| source.name(i)).collect();
                header.push_str(&format!(" INHERITS {}", names.join(", ")));
            }
            Some(header)
        }
        _ => None,
    }
}

/// The start of every statement, sorted.
fn statement_starts(pools: &AstPools, statements: StmtList) -> Vec<u32> {
    let mut starts = Vec::new();
    let mut stack = vec![pools.stmts(statements)];
    while let Some(list) = stack.pop() {
        for statement in list.iter().map(|&id| pools.stmt(id)) {
            starts.push(statement.span.start);
            if let StatementKind::VariableDeclarationList(list) = &statement.kind {
                stack.push(pools.stmts(*list));
            }
            child_lists(pools, statement, |list| stack.push(list));
        }
    }
    starts.sort_unstable();
    starts
}

/// The documented statement with the most words that `words` start with, and
/// how many tokens its head takes.
fn longest_statement<'d>(source: &Source, words: &[&Token]) -> Option<(&'d KeywordDoc, usize)> {
    let first = words.first()?;
    let spells = |token: &Token, word: &str| word_matches(token, source.token_text(token), word);
    let mut best: Option<(&KeywordDoc, usize)> = None;
    for doc in KEYWORD_DOCS
        .iter()
        .filter(|doc| doc.kind == DocKind::Statement && spells(first, doc.words[0]))
    {
        let mut at = 1;
        let mut matched = true;
        for word in &doc.words[1..] {
            while let Some(token) = words.get(at)
                && !spells(token, word)
                && (token.kind == Kind::Comma || DEFINE_MODIFIERS.iter().any(|m| spells(token, m)))
            {
                at += 1;
            }
            match words.get(at) {
                Some(token) if spells(token, word) => at += 1,
                _ => {
                    matched = false;
                    break;
                }
            }
        }
        if matched && best.is_none_or(|(kept, _)| doc.words.len() > kept.words.len()) {
            best = Some((doc, at));
        }
    }
    best
}

/// Whether `token`, written as `text`, spells `word`: the same text, or the
/// same keyword through an abbreviation (`DEF` for `DEFINE`).
fn word_matches(token: &Token, text: &str, word: &str) -> bool {
    if text.eq_ignore_ascii_case(word) {
        return true;
    }
    if token.kind == Kind::Identifier {
        return false;
    }
    let lexed = tokenize(word);
    matches!(lexed.first(), Some(first) if first.kind == token.kind && first.end as usize == word.len())
}

/// The full name of a built-in function written as `name`, which may be an
/// abbreviation.
pub(super) fn full_function_name(name: &str) -> &str {
    let lower = name.to_ascii_lowercase();
    match FUNCTION_ABBREVIATIONS.binary_search_by(|(abbrev, _)| (*abbrev).cmp(lower.as_str())) {
        Ok(at) => FUNCTION_ABBREVIATIONS[at].1,
        Err(_) => name,
    }
}

pub(super) fn find_doc(kind: DocKind, name: &str) -> Option<&'static KeywordDoc> {
    KEYWORD_DOCS.iter().find(|doc| {
        doc.kind == kind && doc.words.len() == 1 && doc.words[0].eq_ignore_ascii_case(name)
    })
}

pub(crate) fn doc_markdown(doc: &KeywordDoc) -> String {
    let what = match doc.kind {
        DocKind::Statement => "An ABL statement.",
        DocKind::Function => "An ABL built-in function.",
        DocKind::SystemHandle => "An ABL system handle.",
    };
    format!(
        "**{}**\n\n{what} [Progress documentation]({})",
        plain(doc.title),
        doc.url
    )
}

/// Whether byte `at` lies in one of `ranges`, which are in order with none
/// inside another.
fn skipped(ranges: &[(u32, u32)], at: u32) -> bool {
    let next = ranges.partition_point(|&(start, _)| start <= at);
    next > 0 && at < ranges[next - 1].1
}

/// A parsed text, for rendering the declarations in it.
pub(super) struct Source<'t> {
    text: &'t str,
    tokens: &'t [Token],
    /// The names and expressions of the parse of `text`.
    pools: &'t AstPools,
    /// How the includes of a parameter list group. `None` lists every
    /// parameter as the parser read it.
    folding: Option<&'t Folding<'t>>,
}

impl<'t> Source<'t> {
    pub(super) fn new(text: &'t str, tokens: &'t [Token], pools: &'t AstPools) -> Self {
        Source {
            text,
            tokens,
            pools,
            folding: None,
        }
    }

    /// The pools of the parse of the text.
    pub(super) fn pools(&self) -> &'t AstPools {
        self.pools
    }

    /// The name `ident` holds, as written.
    pub(super) fn name(&self, ident: &Identifier) -> &'t str {
        self.pools.ident(*ident)
    }

    pub(super) fn folded(self, folding: &'t Folding<'t>) -> Self {
        Source {
            folding: Some(folding),
            ..self
        }
    }

    /// The parameters of one declaration as it writes them: each include as
    /// one entry. `None` when the declaration is not known whole.
    pub(super) fn entries<'a>(&self, parameters: Vec<&'a Statement>) -> Option<Vec<Entry<'a>>> {
        match self.folding {
            Some(folding) => folding.entries(parameters),
            None => Some(parameters.into_iter().map(Entry::Param).collect()),
        }
    }

    /// As [`entries`](Self::entries) for a declaration that is not known
    /// whole: each include as written, with no count.
    pub(super) fn entries_as_written<'a>(
        &self,
        parameters: Vec<&'a Statement>,
    ) -> Option<Vec<Entry<'a>>> {
        match self.folding {
            Some(folding) => folding.entries_as_written(parameters),
            None => Some(parameters.into_iter().map(Entry::Param).collect()),
        }
    }

    /// An entry as a signature writes it.
    pub(super) fn entry_text(&self, entry: &Entry) -> Option<String> {
        match entry {
            Entry::Param(statement) => self.parameter(statement),
            Entry::Include(group) => Some(group.label()),
        }
    }

    /// The bytes of the parenthesised parameter list of a method or
    /// constructor, from `(` to `)`.
    pub(super) fn parameter_list(&self, member: &Statement) -> Option<(u32, u32)> {
        let mut depth = 0u32;
        let mut open = None;
        for (_, token) in self.tokens_in(member.span.start, member.span.end) {
            match token.kind {
                Kind::LeftParen => {
                    if depth == 0 {
                        open = Some(token.start);
                    }
                    depth += 1;
                }
                Kind::RightParen => {
                    depth = depth.saturating_sub(1);
                    if depth == 0
                        && let Some(open) = open
                    {
                        return Some((open, token.end));
                    }
                }
                _ => {}
            }
        }
        None
    }

    /// The `{...}` and `{N}` references that start in `from..to`, outside the
    /// `skip` ranges (in order, none inside another).
    pub(super) fn includes_in(&self, from: u32, to: u32, skip: &[(u32, u32)]) -> Vec<Span> {
        debug_assert!(skip.windows(2).all(|pair| pair[0].1 <= pair[1].0));
        self.tokens_in(from, to)
            .filter(|(_, t)| matches!(t.kind, Kind::IncludeReference | Kind::IncludeArgReference))
            .filter(|(_, t)| !skipped(skip, t.start))
            .map(|(_, t)| Span {
                start: t.start,
                end: t.end,
            })
            .collect()
    }

    fn token_text(&self, token: &Token) -> &'t str {
        self.text.get(token.range()).unwrap_or_default()
    }

    fn slice(&self, span: Span) -> &'t str {
        self.text
            .get(span.start as usize..span.end as usize)
            .unwrap_or_default()
    }

    /// Whether a token in `from..to`, outside the `skip` ranges, may expand to
    /// other text: a `{&name}` reference, `&IF`, and when `includes` is set an
    /// include. The text then shows only part of what the compiler reads. The
    /// `skip` ranges are in order, none inside another.
    pub(super) fn may_expand(
        &self,
        from: u32,
        to: u32,
        skip: &[(u32, u32)],
        includes: bool,
    ) -> bool {
        debug_assert!(skip.windows(2).all(|pair| pair[0].1 <= pair[1].0));
        self.tokens_in(from, to).any(|(_, t)| {
            let expands = t.kind == Kind::PreprocIf
                || (includes
                    && matches!(t.kind, Kind::IncludeReference | Kind::IncludeArgReference))
                || self.token_text(t).starts_with("{&");
            expands && !skipped(skip, t.start)
        })
    }

    /// The tokens that start in `from..to`, comments left out.
    fn tokens_in(&self, from: u32, to: u32) -> impl Iterator<Item = (usize, &'t Token)> {
        let first = self.tokens.partition_point(|t| t.start < from);
        self.tokens[first..]
            .iter()
            .enumerate()
            .take_while(move |(_, t)| t.start < to)
            .filter(|(_, t)| t.kind != Kind::Comment)
            .map(move |(n, t)| (first + n, t))
    }

    /// The end of the options after a declared name: the first `GET`, `SET` or
    /// `:` of a property, else `to`.
    fn options_end(&self, from: u32, to: u32) -> u32 {
        self.tokens_in(from, to)
            .find(|(_, t)| matches!(t.kind, Kind::Get | Kind::Set | Kind::Colon))
            .map_or(to, |(_, t)| t.start)
    }

    /// ` EXTENT n` as written in `from..to`.
    fn extent(&self, from: u32, to: u32) -> Option<String> {
        let mut tokens = self.tokens_in(from, to).map(|(_, t)| t);
        tokens.find(|t| t.kind == Kind::Extent)?;
        match tokens.next() {
            Some(t) if matches!(t.kind, Kind::IntegerLiteral | Kind::Preprop) => {
                Some(format!(" EXTENT {}", self.token_text(t)))
            }
            _ => Some(" EXTENT".to_string()),
        }
    }

    /// ` INITIAL v` as written in `from..to`: one constant, or a bracketed list.
    fn initial(&self, from: u32, to: u32) -> Option<String> {
        let mut tokens = self.tokens_in(from, to).map(|(_, t)| t);
        tokens.find(|t| t.kind == Kind::Initial)?;
        let first = tokens.next()?;
        let end = match first.kind {
            Kind::LeftBracket => {
                let mut depth = 1;
                let mut end = first.end;
                for t in tokens.by_ref() {
                    end = t.end;
                    match t.kind {
                        Kind::LeftBracket => depth += 1,
                        Kind::RightBracket => depth -= 1,
                        _ => {}
                    }
                    if depth == 0 {
                        break;
                    }
                }
                end
            }
            Kind::Minus => tokens.next().map_or(first.end, |t| t.end),
            _ => first.end,
        };
        let written = self.text.get(first.start as usize..end as usize)?;
        Some(format!(
            " INITIAL {}",
            written.split_whitespace().collect::<Vec<_>>().join(" ")
        ))
    }

    /// ` AS INTEGER` or ` LIKE Customer.Name`; empty for a type that an
    /// `&IF` chooses, which has no one name.
    fn type_text(&self, type_source: &TypeSource) -> String {
        match type_source {
            TypeSource::Explicit(data_type) => type_name(data_type)
                .map(|name| format!(" AS {name}"))
                .unwrap_or_default(),
            TypeSource::Like { source } => format!(" LIKE {}", self.name(source)),
        }
    }

    /// The hover of a declaration: a code block, and a line on where it is.
    fn declaration(&self, found: &Declaration) -> Option<String> {
        let statement = found.statement;
        let span = statement.span;
        if let Some(buffer) = found.trigger_buffer {
            let line = format!(
                "DEFINE BUFFER {} FOR {}",
                self.name(buffer.name),
                self.name(buffer.table)
            );
            return Some(format!(
                "{}\n\nThe `{} BUFFER` of a trigger.",
                code(&line),
                buffer.which
            ));
        }
        if let (Some(field), StatementKind::DefineTempTable(def)) = (found.field, &statement.kind) {
            let options = (field.name.span.end, field.span.end.max(field.name.span.end));
            let mut line = format!(
                "FIELD {}{}",
                self.name(&field.name),
                self.type_text(&field.type_source)
            );
            line.push_str(&self.extent(options.0, options.1).unwrap_or_default());
            line.push_str(&self.initial(options.0, options.1).unwrap_or_default());
            return Some(format!(
                "{}\n\nField of temp-table {}.",
                code(&line),
                inline(self.name(&def.name))
            ));
        }
        let text = match &statement.kind {
            StatementKind::VariableDeclaration {
                name,
                type_source,
                no_undo,
                extent,
                access,
                is_static,
                is_new_shared,
                is_shared,
                is_new_global_shared,
                ..
            } => {
                let mut line = String::from("DEFINE");
                if *is_new_global_shared {
                    line.push_str(" NEW GLOBAL SHARED");
                } else if *is_new_shared {
                    line.push_str(" NEW SHARED");
                } else if *is_shared {
                    line.push_str(" SHARED");
                }
                push_access(&mut line, *access, *is_static);
                line.push_str(&format!(
                    " VARIABLE {}{}",
                    self.name(name),
                    self.type_text(type_source)
                ));
                let written = self.extent(name.span.end, span.end).or(match extent {
                    Some(0) => Some(" EXTENT".to_string()),
                    Some(n) => Some(format!(" EXTENT {n}")),
                    None => None,
                });
                line.push_str(&written.unwrap_or_default());
                line.push_str(&self.initial(name.span.end, span.end).unwrap_or_else(|| {
                    initial_value_text(self, &statement.kind).unwrap_or_default()
                }));
                if *no_undo {
                    line.push_str(" NO-UNDO");
                }
                code(&line)
            }
            StatementKind::DefineParameter {
                direction,
                param_type,
            } => {
                let inline_form = matches!(
                    found.routine.map(|r| &r.kind),
                    Some(
                        StatementKind::Function { .. }
                            | StatementKind::Method { .. }
                            | StatementKind::Constructor { .. }
                            | StatementKind::Property { .. }
                            | StatementKind::DefineEvent { .. }
                    )
                );
                let mut line = if inline_form {
                    self.parameter(statement)?
                } else {
                    let direction = direction_name(direction);
                    match param_type {
                        ParameterType::Buffer { name, target } => {
                            format!(
                                "DEFINE PARAMETER BUFFER {} FOR {}",
                                self.name(name),
                                self.name(target)
                            )
                        }
                        ParameterType::Handle { name, .. } => format!(
                            "DEFINE {direction} PARAMETER {}{}",
                            self.parameter_tail(param_type),
                            self.passing(name.span.end, span.end)
                        ),
                        ParameterType::Variable { name, .. } => format!(
                            "DEFINE {direction} PARAMETER {}{}",
                            self.parameter_tail(param_type),
                            self.extent(name.span.end, span.end).unwrap_or_default()
                        ),
                    }
                };
                if let ParameterType::Variable { no_undo: true, .. } = param_type {
                    line.push_str(" NO-UNDO");
                }
                let mut out = code(&line);
                if let Some(owner) = found.routine.and_then(|r| routine_label(self, r)) {
                    out.push_str(&format!("\n\nParameter of {}.", inline(&owner)));
                }
                out
            }
            StatementKind::Property(def) => {
                let PropertyDef {
                    access,
                    is_static,
                    name,
                    data_type,
                    no_undo,
                    ..
                } = &**def;
                let mut line = String::from("DEFINE");
                push_access(&mut line, Some(*access), *is_static);
                line.push_str(&format!(" PROPERTY {}", self.name(name)));
                if let Some(type_name) = type_name(data_type) {
                    line.push_str(&format!(" AS {type_name}"));
                }
                let end = self.options_end(name.span.end, span.end);
                line.push_str(&self.extent(name.span.end, end).unwrap_or_default());
                line.push_str(&self.initial(name.span.end, end).unwrap_or_default());
                if *no_undo {
                    line.push_str(" NO-UNDO");
                }
                line.push_str(&self.accessors(statement));
                code(&line)
            }
            StatementKind::Procedure { .. }
            | StatementKind::Function { .. }
            | StatementKind::Method { .. } => code(&self.signature(statement)?),
            StatementKind::DefineTempTable(def) => {
                let TempTableDef {
                    name,
                    like_table,
                    no_undo,
                    ..
                } = &**def;
                let mut line = format!("DEFINE TEMP-TABLE {}", self.name(name));
                if let Some(like) = like_table {
                    line.push_str(&format!(" LIKE {}", self.name(like)));
                }
                if *no_undo {
                    line.push_str(" NO-UNDO");
                }
                code(&line)
            }
            StatementKind::DefineBuffer { name, target, .. } => code(&match target {
                BufferTarget::Table(table) => {
                    format!("DEFINE BUFFER {} FOR {}", self.name(name), self.name(table))
                }
                BufferTarget::TempTable(table) => {
                    format!(
                        "DEFINE BUFFER {} FOR TEMP-TABLE {}",
                        self.name(name),
                        self.name(table)
                    )
                }
            }),
            StatementKind::DefineDataset(def) => {
                code(&format!("DEFINE DATASET {}", self.name(&def.name)))
            }
            StatementKind::DefineDataSource { name, .. } => {
                code(&format!("DEFINE DATA-SOURCE {}", self.name(name)))
            }
            StatementKind::DefineEvent { name, .. } => {
                code(&format!("DEFINE EVENT {}", self.name(name)))
            }
            StatementKind::DefineStream { name } => {
                code(&format!("DEFINE STREAM {}", self.name(name)))
            }
            StatementKind::DefineFrame { name, .. } => {
                code(&format!("DEFINE FRAME {}", self.name(name)))
            }
            StatementKind::Class { .. } | StatementKind::Interface { .. } => {
                code(&class_header(self, statement)?)
            }
            _ => return None,
        };
        if found.chosen_type() {
            return Some(format!("{text}\n\nAn `&IF` chooses the type."));
        }
        Some(text)
    }

    /// `PROCEDURE p (INPUT a AS CHARACTER)`, `FUNCTION f RETURNS INTEGER (...)`
    /// or `METHOD PUBLIC VOID m (...)`.
    fn signature(&self, statement: &Statement) -> Option<String> {
        let (head, parameters): (String, Vec<&Statement>) = match &statement.kind {
            StatementKind::Procedure { name, body, .. } => (
                format!("PROCEDURE {}", self.name(name)),
                parameters_of(self.pools, *body),
            ),
            StatementKind::Constructor {
                access,
                is_static,
                parameters,
                ..
            } => {
                let mut head = String::from("CONSTRUCTOR");
                push_access(&mut head, Some(*access), *is_static);
                (head, parameters_of(self.pools, *parameters))
            }
            StatementKind::Function {
                name,
                return_type,
                body,
                prototype_parameters,
            } => {
                let list = if prototype_parameters.is_empty() {
                    body
                } else {
                    prototype_parameters
                };
                let mut head = format!("FUNCTION {}", self.name(name));
                if let Some(returns) = type_name(return_type) {
                    head.push_str(&format!(" RETURNS {returns}"));
                }
                (head, parameters_of(self.pools, *list))
            }
            StatementKind::Method {
                access,
                is_static,
                is_abstract,
                is_override,
                return_type,
                name,
                parameters,
                ..
            } => {
                let mut head = String::from("METHOD");
                push_access(&mut head, Some(*access), *is_static);
                if *is_abstract {
                    head.push_str(" ABSTRACT");
                }
                if *is_override {
                    head.push_str(" OVERRIDE");
                }
                if self.method_is_final(statement) {
                    head.push_str(" FINAL");
                }
                match return_type {
                    None => head.push_str(" VOID"),
                    Some(data_type) => {
                        if let Some(returns) = type_name(data_type) {
                            head.push(' ');
                            head.push_str(&returns);
                        }
                    }
                }
                head.push_str(&format!(" {}", self.name(name)));
                (head, parameters_of(self.pools, *parameters))
            }
            _ => return None,
        };
        // The parameters of an include that is not known whole are not what
        // every compile declares, so the include shows as written.
        let entries = self
            .entries(parameters.clone())
            .or_else(|| self.entries_as_written(parameters))?;
        let parameters: Vec<String> = entries
            .iter()
            .filter(|entry| !matches!(entry, Entry::Include(group) if group.count() == 0))
            .filter_map(|entry| self.entry_text(entry))
            .collect();
        let tail = self.prototype_tail(statement);
        let is_method = matches!(statement.kind, StatementKind::Method { .. });
        if parameters.is_empty() {
            let parens = if is_method { " ()" } else { "" };
            return Some(format!("{head}{parens}{tail}"));
        }
        let one_line = format!("{head} ({}){tail}", parameters.join(", "));
        if one_line.chars().count() <= SIGNATURE_WIDTH {
            return Some(one_line);
        }
        Some(format!(
            "{head} (\n    {}){tail}",
            parameters.join(",\n    ")
        ))
    }

    /// What a declaration without an ABL body writes after its parameters,
    /// as written: ` IN SUPER`, ` FORWARD`, ` MAP TO x IN h`,
    /// ` EXTERNAL "lib.so" CDECL`. Empty for a definition with a body.
    fn prototype_tail(&self, statement: &Statement) -> String {
        let (name, prototype) = match &statement.kind {
            StatementKind::Procedure {
                name,
                is_prototype,
                is_external,
                ..
            } => (name, *is_prototype || *is_external),
            StatementKind::Function { name, body, .. } => (name, body.is_empty()),
            _ => return String::new(),
        };
        if !prototype {
            return String::new();
        }
        let mut depth = 0usize;
        let mut start = None;
        let mut end = statement.span.end;
        for (_, token) in self.tokens_in(name.span.end, statement.span.end) {
            match token.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth = depth.saturating_sub(1),
                Kind::Colon | Kind::Period if depth == 0 => {
                    end = token.start;
                    break;
                }
                _ => {}
            }
            let text = self.token_text(token);
            let opens = token.kind == Kind::External
                || token.kind == Kind::KwIn
                || ["FORWARD", "MAP"]
                    .iter()
                    .any(|w| text.eq_ignore_ascii_case(w));
            if depth == 0 && start.is_none() && opens {
                start = Some(token.start);
            }
        }
        match start {
            Some(start) if start < end => {
                let written = self.slice(Span { start, end });
                format!(
                    " {}",
                    written.split_whitespace().collect::<Vec<_>>().join(" ")
                )
            }
            _ => String::new(),
        }
    }

    /// Whether the header of a `METHOD` writes `FINAL`.
    fn method_is_final(&self, statement: &Statement) -> bool {
        let StatementKind::Method { name, .. } = &statement.kind else {
            return false;
        };
        self.tokens_in(statement.span.start, name.span.start)
            .any(|(_, t)| t.kind == Kind::Final)
    }

    /// ` GET. PRIVATE SET.`: the accessors of a property, each with the access
    /// modifier written before it.
    fn accessors(&self, statement: &Statement) -> String {
        let StatementKind::Property(def) = &statement.kind else {
            return String::new();
        };
        let PropertyDef {
            name,
            get_body,
            set_body,
            ..
        } = &**def;
        let mut out = String::new();
        let mut from = self.options_end(name.span.end, statement.span.end);
        for (body, kind, word) in [(get_body, Kind::Get, "GET"), (set_body, Kind::Set, "SET")] {
            let Some(body) = body else {
                continue;
            };
            let tokens: Vec<(usize, &Token)> = self.tokens_in(from, statement.span.end).collect();
            let Some(at) = tokens.iter().position(|(_, t)| t.kind == kind) else {
                continue;
            };
            out.push(' ');
            if at > 0
                && matches!(
                    tokens[at - 1].1.kind,
                    Kind::Private
                        | Kind::Protected
                        | Kind::Public
                        | Kind::PackagePrivate
                        | Kind::PackageProtected
                )
            {
                out.push_str(&self.token_text(tokens[at - 1].1).to_ascii_uppercase());
                out.push(' ');
            }
            out.push_str(word);
            out.push('.');
            // The next accessor starts after this one's body.
            from = self
                .pools
                .stmts(*body)
                .last()
                .map_or(tokens[at].1.end, |&last| self.pools.stmt(last).span.end);
        }
        out
    }

    /// A parameter as a signature writes it: `INPUT a AS CHARACTER`.
    pub(super) fn parameter(&self, statement: &Statement) -> Option<String> {
        let StatementKind::DefineParameter {
            direction,
            param_type,
        } = &statement.kind
        else {
            return None;
        };
        if let ParameterType::Buffer { name, target } = param_type {
            return Some(format!(
                "BUFFER {} FOR {}",
                self.name(name),
                self.name(target)
            ));
        }
        let mut text = format!(
            "{} {}",
            direction_name(direction),
            self.parameter_tail(param_type)
        );
        match param_type {
            ParameterType::Variable { name, .. } => text.push_str(
                &self
                    .extent(name.span.end, statement.span.end)
                    .unwrap_or_default(),
            ),
            ParameterType::Handle { name, .. } => {
                text.push_str(&self.passing(name.span.end, statement.span.end));
            }
            ParameterType::Buffer { .. } => {}
        }
        Some(text)
    }

    /// What follows the direction: `a AS CHARACTER`, `TABLE FOR tt`.
    fn parameter_tail(&self, param_type: &ParameterType) -> String {
        match param_type {
            ParameterType::Variable {
                name, type_source, ..
            } => {
                let type_text = self.type_text(type_source);
                // The parser names an unnamed prototype parameter `$N`.
                if self.name(name).starts_with('$') {
                    type_text.trim_start().to_string()
                } else {
                    format!("{}{type_text}", self.name(name))
                }
            }
            ParameterType::Handle { kind, name, .. } => match kind {
                HandleParamKind::Table => format!("TABLE FOR {}", self.name(name)),
                HandleParamKind::TableHandle => format!("TABLE-HANDLE {}", self.name(name)),
                HandleParamKind::Dataset => format!("DATASET FOR {}", self.name(name)),
                HandleParamKind::DatasetHandle => format!("DATASET-HANDLE {}", self.name(name)),
            },
            ParameterType::Buffer { name, target } => {
                format!("BUFFER {} FOR {}", self.name(name), self.name(target))
            }
        }
    }
}

impl Source<'_> {
    /// ` APPEND BIND BY-VALUE BY-REFERENCE` as written after a table or
    /// dataset parameter's name, in `from..to`.
    fn passing(&self, from: u32, to: u32) -> String {
        let mut out = String::new();
        for (_, token) in self.tokens_in(from, to) {
            if matches!(
                token.kind,
                Kind::Append | Kind::Bind | Kind::ByValue | Kind::ByReference
            ) {
                out.push(' ');
                out.push_str(&self.token_text(token).to_ascii_uppercase());
            }
        }
        out
    }
}

/// The `INITIAL` expression the parser kept, as written.
fn initial_value_text(source: &Source, kind: &StatementKind) -> Option<String> {
    let StatementKind::VariableDeclaration {
        initial_value: Some(value),
        ..
    } = kind
    else {
        return None;
    };
    let written = source.slice(source.pools().expr(*value).span);
    (!written.is_empty()).then(|| {
        format!(
            " INITIAL {}",
            written.split_whitespace().collect::<Vec<_>>().join(" ")
        )
    })
}

/// The parameter definitions that lead a routine's statement list.
pub(super) fn parameters_of(pools: &AstPools, list: StmtList) -> Vec<&Statement> {
    pools
        .stmt_iter(list)
        .filter(|s| matches!(s.kind, StatementKind::DefineParameter { .. }))
        .collect()
}

/// `PROCEDURE p`, `FUNCTION f` or `METHOD m`, for the routine that owns a
/// parameter.
fn routine_label(source: &Source, routine: &Statement) -> Option<String> {
    let name = |ident: &Identifier| source.name(ident);
    match &routine.kind {
        StatementKind::Procedure { name: n, .. } => Some(format!("PROCEDURE {}", name(n))),
        StatementKind::Function { name: n, .. } => Some(format!("FUNCTION {}", name(n))),
        StatementKind::Method { name: n, .. } => Some(format!("METHOD {}", name(n))),
        StatementKind::Property(def) => Some(format!("PROPERTY {}", name(&def.name))),
        StatementKind::DefineEvent { name: n, .. } => Some(format!("EVENT {}", name(n))),
        StatementKind::Constructor { .. } => Some("CONSTRUCTOR".to_string()),
        _ => None,
    }
}

fn push_access(line: &mut String, access: Option<AccessModifier>, is_static: bool) {
    if let Some(access) = access {
        line.push(' ');
        line.push_str(access_name(access));
    }
    if is_static {
        line.push_str(" STATIC");
    }
}

/// The type as ABL writes it; `None` for a type an `&IF` chooses.
pub(super) fn type_name(data_type: &DataType) -> Option<String> {
    data_type_name(data_type)
}
