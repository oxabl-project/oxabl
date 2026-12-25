//! Go to definition and document links: what a name in a file refers to, and
//! the file and bytes that declare it.
//!
//! A [`Navigation`] holds one analysis of a compilation unit with its navigation
//! sites recorded ([`SymbolTable::sites`](oxabl_semantic::SymbolTable::sites)).
//! Every answer is in the bytes of a physical file: a declaration written in an
//! include is placed in that include, never in the expanded text.
//!
//! An answer never guesses. A name that does not resolve, or that is computed at
//! run time (`RUN VALUE(...)`, `DYNAMIC-NEW`), has no target. A `RUN` target or
//! a class name that more than one file on the search path supplies has each of
//! them as a target. A link is only made to a file that the name resolves to
//! alone.
//!
//! `RUN p IN h` goes to `p` in the program the handle runs when the static call
//! graph knows it ([`CallTarget::InProgram`]): every `RUN ... PERSISTENT SET h`
//! of the file runs one program and nothing else writes `h`.

use std::cell::{Cell, OnceCell, RefCell};
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::{Arc, OnceLock};

use oxabl_analyze::{ExpandedFile, analyze_for_navigation_parsed};
use oxabl_ast::{NodeId, Span};
use oxabl_common::{FileId, VirtualSpan};
use oxabl_index::calls::{
    CallKind, CallTarget, FileCalls, ProgramAnswer, UnknownCall, resolve_program,
};
use oxabl_index::search::{self, NameKind};
use oxabl_schema::{FieldResolution, TableId};
use oxabl_semantic::builtin::{BuiltinMemberKind, BuiltinNameId, BuiltinTypeId, Catalog};
use oxabl_semantic::{
    ClassResolution, ImportContext, IndexName, IndexedFileId, Resolution, ScopeKind, Semantic,
    SequenceResolution, SiteTarget, SourceContext, SymbolFlags, SymbolId, SymbolKind,
    TableResolution, UnresolvedReason,
};
use oxabl_workspace::is_include_fragment;

use crate::builtin_source::ClassSource;
use crate::{ExpandedUnit, Expansion, LintPipeline, OutlineKind, OutlineSymbol};

mod comments;
mod declarations;
mod deprecated;
pub use deprecated::FileOf;
pub(crate) use deprecated::{LazyUses, ReadUses, SilentFiles, read_uses};
mod doc_inherit;
mod doc_items;
mod doc_links;
mod doc_signature;
pub(crate) use doc_links::Places;
mod doc_entry;
pub(crate) use doc_entry::class_page_url;
mod folding;
pub(crate) mod hover;
mod semantic;
mod signature;

pub use declarations::same_declarations;
pub use doc_entry::{
    DocBundle, DocEntry, DocEntryKind, DocMember, DocMemberKind, member_doc_entry,
};
pub use doc_items::ItemDoc;
pub use doc_signature::SignatureDocAt;
pub use hover::Hover;
pub use semantic::{SemanticKind, SemanticModifiers, SemanticToken};
pub use signature::{
    ArgumentKeyword, CallAt, Callee, CalleeParameter, SignatureHelp, SignatureInfo, close_open_call,
};

/// Where a name is declared: a file, and the declaring name's bytes in it.
/// `span` is `None` when the target is the file itself (a program, an include).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Target {
    // The first field: two places mostly differ here, and two paths compare
    // component by component.
    pub span: Option<Span>,
    pub path: PathBuf,
}

/// What a name refers to, as navigation finds it. Two names refer to one
/// thing when they have one key.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(crate) enum Key {
    /// A declaration, a file, or a place in a file.
    At(Target),
    /// Internal procedure `procedure` (folded) of `program`, whose text does
    /// not declare it: a super procedure of the program can supply it.
    Undeclared { program: PathBuf, procedure: String },
    /// Member `name` (folded) of the class in `class`, whose declaration
    /// neither the class file nor its expansion shows.
    Member { class: PathBuf, name: String },
    /// Field `name` (as the schema spells it) of the temp-table declared at
    /// `table`, which copies it from a database table with `LIKE`. Go to
    /// definition goes to `schema`, the field in the `.df`.
    TableField {
        table: Target,
        name: String,
        schema: Option<Target>,
    },
}

impl Key {
    /// The place go to definition shows: the program for an undeclared
    /// procedure.
    pub(crate) fn into_target(self) -> Target {
        match self {
            Key::At(target) => target,
            Key::TableField { table, schema, .. } => schema.unwrap_or(table),
            Key::Undeclared { program: path, .. } | Key::Member { class: path, .. } => {
                Target { path, span: None }
            }
        }
    }
}

/// A part of the analysed file that names another file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Link {
    /// The bytes of the reference, in the analysed file.
    pub span: Span,
    pub target: PathBuf,
}

/// One use of a name in the analysed file: the bytes of the name and whether
/// the statement changes its value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Highlight {
    pub span: Span,
    pub write: bool,
}

/// What a name stands for, in terms two uses can share. Two uses highlight
/// each other when they have the same identity.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Identity {
    /// A program or a class: its file.
    File(PathBuf),
    /// A member that a class file declares, by lower-case name.
    Member(PathBuf, String),
    /// A schema field, by table and full lower-case name.
    Field(TableId, String),
    Table(TableId),
    /// A declaration written in the unit. Each expansion of an include declares
    /// its own symbols, so the symbol, not the place of its name, is the identity.
    Declared(SymbolId),
    /// A target from a lookup that found one or several files.
    At(Target),
    /// A built-in type.
    BuiltinType(BuiltinTypeId),
    /// A member of a built-in type: the declaring type and the name. Each use of a name
    /// through one receiver reads the same row, and an overload set shares its name.
    BuiltinMember(BuiltinTypeId, BuiltinNameId),
}

/// The analysis of one expansion with its navigation sites recorded, apart from
/// the borrowed state of a [`Navigation`], so a caller can keep it for as long
/// as the expansion is current. The unit's calls are extracted on the first
/// `RUN` site asked about and kept with it.
pub struct NavigationModel {
    pub(crate) semantic: Semantic,
    /// Where the parser first recovered from an error in the expanded text.
    pub(crate) recovered: Option<VirtualSpan>,
    calls: OnceLock<FileCalls>,
    /// The tokens of the expanded text, for a request that reads no tree.
    tokens: OnceLock<Vec<oxabl_lexer::Token>>,
}

/// Which sites a highlight may search the file system for.
#[derive(Clone, Copy)]
enum Spelling<'t> {
    /// Every site: the cursor's own.
    Any,
    /// Sites written like this name.
    Of(&'t str),
    /// No site.
    None,
}

/// One compilation unit analysed for navigation. See the module docs.
pub struct Navigation<'s, 'a> {
    pub(crate) run: &'s LintPipeline<'a>,
    pub(crate) expanded: &'s ExpandedFile,
    search_base: Option<PathBuf>,
    pub(crate) model: Arc<NavigationModel>,
    file_of: &'s dyn Fn(IndexedFileId) -> Option<PathBuf>,
    /// The tokens and the tree of the expanded text.
    parse: NavigationParse,
    /// The identity of each symbol a highlight asked about.
    identities: RefCell<HashMap<SymbolId, Option<Identity>>>,
    /// The outline of each file read for an answer, by path. `None` when the
    /// file cannot be read or outlined.
    outlines: RefCell<HashMap<PathBuf, Option<Arc<[OutlineSymbol]>>>>,
    /// The routines of the expanded text, outlined on first use, sorted by
    /// start, each with the index of the innermost routine that holds it.
    pub(crate) routines: OnceCell<(Vec<OutlineSymbol>, Vec<Option<usize>>)>,
    /// The declarations of each program or class file as its expansion shows
    /// them, by path. `None` when the file cannot be expanded.
    expanded_outlines: RefCell<HashMap<PathBuf, Option<Declarations>>>,
    /// The members of each class file its expansion shows, by path.
    members: RefCell<HashMap<PathBuf, Members>>,
    /// The class source of each built-in type a request asked about, read from the `dlc` folder
    /// once. `None` when the type has no source there.
    class_sources: RefCell<HashMap<BuiltinTypeId, Option<Rc<ClassSource>>>>,
    /// The navigation sites, by start.
    site_index: OnceCell<SpanIndex>,
    declares_class: OnceCell<bool>,
    /// The declared symbols of the unit, and an index of them by the start of
    /// their name.
    declarations: OnceCell<(Vec<SymbolId>, SpanIndex)>,
    /// The `RUN` navigation sites, by start.
    pub(crate) run_sites: OnceCell<Vec<usize>>,
    /// The methods of the expanded unit: the folded name at each name's
    /// span, and the name spans of each folded name.
    methods: OnceCell<Methods>,
    /// The keys of each symbol asked about: a unit names one symbol at many
    /// sites, and a key of a declaration costs a path.
    symbol_keys: RefCell<HashMap<SymbolId, Vec<Key>>>,
    /// What the grouping of the includes of a parameter list keeps, built on the
    /// first signature that needs it.
    folding_cache: folding::FoldingCache,
}

/// See [`Navigation::methods`].
type Methods = (
    HashMap<(u32, u32), String>,
    HashMap<String, Vec<VirtualSpan>>,
);

/// The members of a class file by folded name, each with its places.
type Members = Rc<HashMap<String, Vec<Target>>>;

/// One declaration of an expanded file: the name, the outline kind, the kind
/// of the symbol that holds it, and where the name is written.
type Declaration = (String, OutlineKind, Option<OutlineKind>, Target);

/// The declarations of an expanded file.
type Declarations = Rc<[Declaration]>;

/// Spans sorted by start, so the ones that hold an offset are found without a
/// scan of all of them.
#[derive(Default)]
pub(crate) struct SpanIndex {
    /// Start, end and the caller's index of each span.
    spans: Vec<(u32, u32, usize)>,
    longest: u32,
}

impl SpanIndex {
    pub(crate) fn new(spans: impl Iterator<Item = (VirtualSpan, usize)>) -> SpanIndex {
        let mut spans: Vec<(u32, u32, usize)> =
            spans.map(|(span, at)| (span.start, span.end, at)).collect();
        spans.sort_unstable();
        let longest = spans
            .iter()
            .map(|(start, end, _)| end.saturating_sub(*start))
            .max()
            .unwrap_or(0);
        SpanIndex { spans, longest }
    }

    /// The indices, in order, of the spans that wholly hold one of the
    /// `places`, which are sorted and `length` bytes each. Only the spans that
    /// start close enough to a place to hold it are read, each once.
    pub(crate) fn holding_any(&self, places: &[u32], length: u32) -> Vec<usize> {
        // The spans before this one are done: a span that starts at or before
        // a place and ends inside it holds no later place either.
        let mut from = 0;
        let mut found = Vec::new();
        for &at in places {
            let end = at.saturating_add(length);
            let low = end.saturating_sub(self.longest);
            from += self.spans[from..].partition_point(|&(start, _, _)| start < low);
            while let Some(&(start, span_end, index)) = self.spans.get(from)
                && start <= at
            {
                oxabl_common::test_tally::count(oxabl_common::test_tally::SPAN_SCAN);
                if end <= span_end {
                    found.push(index);
                }
                from += 1;
            }
        }
        found.sort_unstable();
        found
    }

    /// The indices of the spans that hold `at`.
    pub(crate) fn holding(&self, at: u32) -> impl Iterator<Item = usize> + '_ {
        let end = self.spans.partition_point(|(start, _, _)| *start <= at);
        let from = at.saturating_sub(self.longest);
        let begin = self.spans[..end].partition_point(|(start, _, _)| *start < from);
        self.spans[begin..end]
            .iter()
            .filter(move |(start, end, _)| {
                oxabl_common::test_tally::count(oxabl_common::test_tally::SPAN_SCAN);
                *start <= at && at < *end
            })
            .map(|(_, _, index)| *index)
    }
}

/// Where a [`Navigation`] reads the tokens and the tree of its expanded text.
enum NavigationParse {
    /// The caller's unit.
    Unit(Arc<ExpandedUnit>),
    /// Lexed and parsed again, on the first request that needs them.
    Lazy(OnceCell<Box<Parsed>>),
}

/// The tokens and the tree of a text, owned or borrowed from a unit.
#[derive(Clone, Copy)]
pub(crate) struct ParsedView<'p> {
    pub(crate) tokens: &'p [oxabl_lexer::Token],
    pub(crate) program: &'p oxabl_parser::Program,
}

/// One text lexed and parsed.
struct Parsed {
    tokens: Vec<oxabl_lexer::Token>,
    program: oxabl_parser::Program,
}

impl Parsed {
    fn of(text: &str) -> Parsed {
        oxabl_common::test_tally::count(oxabl_common::test_tally::NAVIGATION_PARSE);
        let tokens = oxabl_lexer::tokenize(text);
        let program = oxabl_parser::Parser::new(&tokens, text)
            .without_comments()
            .parse_program();
        Parsed { tokens, program }
    }
}

impl<'a> LintPipeline<'a> {
    /// Analyse `expansion` for navigation. `None` when its preprocessing failed.
    ///
    /// `file_of` names the file behind an index id when the handle's index is
    /// one the caller supplied ([`with_index`](Self::with_index)); a handle with
    /// its own index answers that itself.
    ///
    /// **Unguarded** like [`collect`](Self::collect): the caller contains a panic.
    pub fn navigation<'s>(
        &'s self,
        expansion: &'s Expansion,
        file_of: &'s dyn Fn(IndexedFileId) -> Option<PathBuf>,
    ) -> Option<Navigation<'s, 'a>> {
        let expanded = expansion.expanded()?;
        let parsed = Box::new(Parsed::of(&expanded.text));
        let model = self.model_over(expanded, &parsed.tokens, &parsed.program);
        let parse = NavigationParse::Lazy(OnceCell::from(parsed));
        self.navigation_over(expansion, parse, Arc::new(model), file_of)
    }

    /// The analysis [`navigation`](Self::navigation) runs, for a caller that
    /// keeps it. `None` when the preprocessing of `expansion` failed.
    ///
    /// **Unguarded** like [`collect`](Self::collect).
    pub fn navigation_model(&self, expansion: &Expansion) -> Option<NavigationModel> {
        let expanded = expansion.expanded()?;
        let parsed = Parsed::of(&expanded.text);
        Some(self.model_over(expanded, &parsed.tokens, &parsed.program))
    }

    /// [`navigation_model`](Self::navigation_model) over the tokens and the
    /// tree of `unit`, which is not lexed or parsed again.
    ///
    /// **Unguarded** like [`collect`](Self::collect).
    pub fn navigation_model_of(&self, unit: &ExpandedUnit) -> NavigationModel {
        self.model_over(unit.expanded(), unit.tokens(), unit.program())
    }

    fn model_over(
        &self,
        expanded: &ExpandedFile,
        tokens: &[oxabl_lexer::Token],
        program: &oxabl_parser::Program,
    ) -> NavigationModel {
        oxabl_common::test_tally::count(oxabl_common::test_tally::NAVIGATION_MODEL);
        let source_context = if self.file().is_some_and(is_include_fragment) {
            SourceContext::IncludeFragment
        } else {
            SourceContext::CompilationUnit
        };
        let (semantic, recovered) = self.with_run_index(|index| {
            analyze_for_navigation_parsed(
                oxabl_analyze::ParsedExpanded {
                    expanded,
                    tokens,
                    program,
                },
                &self.config().schema,
                self.config().schema_loaded,
                index,
                source_context,
            )
        });
        NavigationModel {
            semantic,
            recovered,
            tokens: OnceLock::new(),
            calls: OnceLock::new(),
        }
    }

    /// A [`Navigation`] over a `model` that [`navigation_model`](Self::navigation_model)
    /// made from this `expansion`. `None` when its preprocessing failed. The
    /// navigation lexes and parses the expanded text again when a request
    /// needs its statements; [`navigation_with_unit`](Self::navigation_with_unit)
    /// does not.
    pub fn navigation_with<'s>(
        &'s self,
        expansion: &'s Expansion,
        model: Arc<NavigationModel>,
        file_of: &'s dyn Fn(IndexedFileId) -> Option<PathBuf>,
    ) -> Option<Navigation<'s, 'a>> {
        self.navigation_over(
            expansion,
            NavigationParse::Lazy(OnceCell::new()),
            model,
            file_of,
        )
    }

    /// [`navigation_with`](Self::navigation_with) that reads the tokens and
    /// the tree of `unit`, the unit of this `expansion`, and does not lex or
    /// parse the expanded text again.
    pub fn navigation_with_unit<'s>(
        &'s self,
        expansion: &'s Expansion,
        unit: &Arc<ExpandedUnit>,
        model: Arc<NavigationModel>,
        file_of: &'s dyn Fn(IndexedFileId) -> Option<PathBuf>,
    ) -> Option<Navigation<'s, 'a>> {
        let expanded = expansion.expanded()?;
        assert!(
            unit.expanded().text == expanded.text,
            "the unit is not the unit of the expansion"
        );
        let parse = NavigationParse::Unit(Arc::clone(unit));
        self.navigation_over(expansion, parse, model, file_of)
    }

    fn navigation_over<'s>(
        &'s self,
        expansion: &'s Expansion,
        parse: NavigationParse,
        model: Arc<NavigationModel>,
        file_of: &'s dyn Fn(IndexedFileId) -> Option<PathBuf>,
    ) -> Option<Navigation<'s, 'a>> {
        let expanded = expansion.expanded()?;
        Some(Navigation {
            run: self,
            expanded,
            search_base: expansion.search_base().map(Path::to_path_buf),
            model,
            file_of,
            parse,
            identities: RefCell::new(HashMap::new()),
            outlines: RefCell::new(HashMap::new()),
            routines: OnceCell::new(),
            expanded_outlines: RefCell::new(HashMap::new()),
            members: RefCell::new(HashMap::new()),
            class_sources: RefCell::new(HashMap::new()),
            site_index: OnceCell::new(),
            declares_class: OnceCell::new(),
            declarations: OnceCell::new(),
            run_sites: OnceCell::new(),
            methods: OnceCell::new(),
            symbol_keys: RefCell::new(HashMap::new()),
            folding_cache: folding::FoldingCache::default(),
        })
    }
}

impl Navigation<'_, '_> {
    /// The declarations the name at byte `offset` of `file` refers to. `file`
    /// is the analysed file or an include its expansion read. Empty when the
    /// name has none, or the offset is on no name.
    pub fn definitions(&self, file: &Path, offset: u32) -> Vec<Target> {
        let found = dedupe(
            self.keys_at(file, offset)
                .into_iter()
                .map(Key::into_target)
                .collect(),
        );
        if found.is_empty() {
            return self.unsettled_definitions(file, offset);
        }
        found
    }

    /// Where a record name that no one table answers goes, in a schema of two
    /// or more databases: every candidate of an ambiguous name, and the table
    /// that the known databases give for an uncertain one. A field read
    /// through such a name goes to that field of each.
    fn unsettled_definitions(&self, file: &Path, offset: u32) -> Vec<Target> {
        if !self.run.config().schema.is_multi() {
            return Vec::new();
        }
        let file = search::normalize_lexically(file);
        for at in [Some(offset), offset.checked_sub(1)].into_iter().flatten() {
            let Some(virt) = self.expanded_at(&file, at) else {
                continue;
            };
            let Some((resolution, field)) = self.unsettled_at(virt) else {
                continue;
            };
            let tables: &[oxabl_schema::TableId] = match resolution {
                TableResolution::Uncertain { best, .. } => std::slice::from_ref(best),
                TableResolution::Ambiguous { candidates, .. } => candidates,
                TableResolution::One(_) | TableResolution::NotKnown { .. } => &[],
            };
            let mut targets = Vec::new();
            for &table in tables {
                match field {
                    None => targets.extend(self.table_target(table)),
                    Some(name) => targets.extend(self.field_target(table, name)),
                }
            }
            return dedupe(targets);
        }
        Vec::new()
    }

    /// The answer of the record name at expanded offset `virt` that no one
    /// table answers, and the field when `virt` is on a field read through it.
    /// `None` elsewhere, and with one database.
    pub(crate) fn unsettled_at(&self, virt: u32) -> Option<(&TableResolution, Option<&str>)> {
        if let Some(found) = self.unsettled_name(|span| span.start <= virt && virt < span.end) {
            return Some((found, None));
        }
        let sites = self.model.semantic.symbols.sites();
        self.site_index()
            .holding(virt)
            .map(|at| &sites[at])
            .find_map(|site| {
                // `record.field`: the record name ends just before the dot.
                // After a `:` the name is a member of the record's handle.
                let dot = site.span.start.checked_sub(1)?;
                let before = VirtualSpan::new(dot, site.span.start);
                if self.text(before) != Some(".") {
                    return None;
                }
                let found = self.unsettled_name(|span| span.end == dot)?;
                Some((found, Some(self.text(site.span)?)))
            })
    }

    /// The answer of the ambiguous or uncertain record name whose span
    /// `is_wanted`.
    fn unsettled_name(&self, is_wanted: impl Fn(&Span) -> bool) -> Option<&TableResolution> {
        // Filled with two or more databases only.
        self.model
            .semantic
            .table_resolutions()
            .iter()
            .filter(|(span, _)| is_wanted(span))
            .map(|(_, (resolution, _))| resolution)
            .find(|resolution| {
                matches!(
                    resolution,
                    TableResolution::Uncertain { .. } | TableResolution::Ambiguous { .. }
                )
            })
    }

    /// [`definitions`](Self::definitions), and for a built-in `OpenEdge.*` or `Ccs.*` type or
    /// member that no workspace class supplies, its place in the class file under the `dlc`
    /// folder. Empty for such a name when the folder, or the file in it, or the member in the
    /// file, is missing. A name that a workspace class supplies never has the built-in place.
    pub fn definitions_with_sources(&self, file: &Path, offset: u32) -> Vec<Target> {
        let found = self.definitions(file, offset);
        if found.is_empty() {
            return self.source_definitions(file, offset);
        }
        found
    }

    /// The places of the built-in type or member at byte `offset` of `file` in its class source.
    fn source_definitions(&self, file: &Path, offset: u32) -> Vec<Target> {
        if self.run.config().dlc_sources.is_none() {
            return Vec::new();
        }
        let catalog = Catalog::shipped();
        let file = search::normalize_lexically(file);
        for at in [Some(offset), offset.checked_sub(1)].into_iter().flatten() {
            let Some(virt) = self.expanded_at(&file, at) else {
                continue;
            };
            let identities = self.innermost(
                virt,
                &|sym| self.symbol_identities(sym),
                &|target, span| self.site_identities(target, span, Spelling::None),
                &|identities| !identities.is_empty(),
                Vec::new,
            );
            let mut targets = Vec::new();
            for identity in identities.into_iter().flatten() {
                match identity {
                    Identity::BuiltinType(ty) => {
                        targets.extend(self.class_source(ty).and_then(|s| s.type_target()));
                    }
                    Identity::BuiltinMember(owner, name) => {
                        let Some(source) = self.class_source(owner) else {
                            continue;
                        };
                        let kinds = member_kinds(owner, name);
                        let text = catalog.name_text(name);
                        for kind in kinds {
                            targets.extend(source.member_targets(text, kind));
                        }
                    }
                    _ => {}
                }
            }
            if targets.is_empty()
                && let Some((ty, _)) = self.builtin_type_id_at(&file, at)
            {
                targets.extend(self.class_source(ty).and_then(|s| s.type_target()));
            }
            if !targets.is_empty() {
                return dedupe(targets);
            }
        }
        Vec::new()
    }

    /// The class source of the built-in type `ty` under the `dlc` folder, read through the file
    /// system of the run. Only a type that a request asks about is read, and each once.
    pub(crate) fn class_source(&self, ty: BuiltinTypeId) -> Option<Rc<ClassSource>> {
        let dlc = self.run.config().dlc_sources.as_deref()?;
        if let Some(known) = self.class_sources.borrow().get(&ty) {
            return known.clone();
        }
        let name = Catalog::shipped().ty(ty).name();
        let found = ClassSource::read(self.run.file_system(), dlc, name).map(Rc::new);
        self.class_sources.borrow_mut().insert(ty, found.clone());
        found
    }

    /// The doc comments of the declarations of the built-in member `row` in the class source of
    /// its declaring type. Empty when the type has no source, or the file shows no such
    /// declaration or no comment on it.
    pub(crate) fn builtin_member_docs(
        &self,
        row: oxabl_semantic::builtin::BuiltinMemberId,
    ) -> Vec<String> {
        let member = Catalog::shipped().member(row);
        match self.class_source(member.owner()) {
            Some(source) => source.member_docs(member.name(), member.kind()),
            None => Vec::new(),
        }
    }

    /// What the name at byte `offset` of `file` refers to, as
    /// [`definitions`](Self::definitions) finds it.
    pub(crate) fn keys_at(&self, file: &Path, offset: u32) -> Vec<Key> {
        let file = search::normalize_lexically(file);
        if let Some(target) = self.include_at(&file, offset) {
            return vec![Key::At(target)];
        }
        // A cursor just after a name, as a click at its end gives, still means it.
        for at in [Some(offset), offset.checked_sub(1)].into_iter().flatten() {
            if let Some(virt) = self.expanded_at(&file, at)
                && let Some(keys) = self.answer_at(virt)
            {
                return dedupe(keys);
            }
        }
        Vec::new()
    }

    /// `span` of the expanded text as bytes of `file`: the root, or an include
    /// that the expansion read.
    fn physical(&self, span: VirtualSpan, file: &Path) -> Option<Span> {
        let span = to_span(span);
        if let Some(root) = self.expanded.resolve_root_span(span) {
            return (self.root_path().as_deref() == Some(file)).then_some(root);
        }
        let (path, span, _) = self.expanded.resolve_include_span(span)?;
        (search::normalize_lexically(path) == file).then_some(span)
    }

    /// What the site names, for [`highlights`](Self::highlights). The shape of
    /// the answer is that of [`site_keys`](Self::site_keys), with each key as its target. A name that
    /// only a file search can answer (a `RUN` through a handle, a name with
    /// several candidates) is searched for when `spelling` allows it; otherwise
    /// the site has no answer here.
    fn site_identities(
        &self,
        target: &SiteTarget,
        span: VirtualSpan,
        spelling: Spelling<'_>,
    ) -> Option<Vec<Identity>> {
        let symbols = &self.model.semantic.symbols;
        let resolved = match target {
            SiteTarget::Symbol(sym) => Some(*sym),
            SiteTarget::Reference(node) => match self.model.semantic.references.get(*node)? {
                Resolution::Resolved(sym) => Some(*sym),
                Resolution::Unresolved { .. } => return Some(Vec::new()),
            },
            SiteTarget::Run(node) => match self.model.semantic.references.get(*node)? {
                Resolution::Resolved(sym)
                    if symbols.program_file(*sym).is_some()
                        || self.handle_call_target(span).is_none() =>
                {
                    Some(*sym)
                }
                _ => None,
            },
            SiteTarget::Using(node) => match self.model.semantic.references.get(*node)? {
                Resolution::Resolved(sym) => Some(*sym),
                Resolution::Unresolved { .. } => None,
            },
            SiteTarget::Type(Resolution::Resolved(sym)) => Some(*sym),
            SiteTarget::Type(_) => None,
            SiteTarget::Table(table) => return Some(vec![Identity::Table(*table)]),
            SiteTarget::SchemaField(table) => {
                let name = self.text(span)?;
                return Some(vec![self.field_identity(*table, name)]);
            }
        };
        if let Some(sym) = resolved {
            return Some(self.symbol_identities(sym));
        }
        let searched = match spelling {
            Spelling::Any => true,
            Spelling::None => false,
            Spelling::Of(wanted) => self.text(span).is_some_and(|text| {
                let bare = |name: &str| name.trim().trim_matches(['"', '\'']).to_ascii_lowercase();
                bare(text) == bare(wanted)
            }),
        };
        if !searched {
            return None;
        }
        let keys = self.site_keys(target, span)?;
        Some(
            keys.into_iter()
                .map(|key| Identity::At(key.into_target()))
                .collect(),
        )
    }

    /// The expanded offsets to try for a cursor at byte `offset` of a file, the
    /// likelier name first. A cursor at the end of a word means that word, as a
    /// click or a typed character at its end gives, and not what encloses it.
    fn cursor_candidates(&self, ids: &[FileId], offset: u32) -> Vec<u32> {
        let virt = |at: u32| {
            ids.iter()
                .find_map(|id| self.expanded.expanded_offset(*id, at))
        };
        let here = virt(offset);
        let before = offset.checked_sub(1).and_then(virt);
        let bytes = self.expanded.text.as_bytes();
        let word = |at: Option<u32>| {
            at.and_then(|at| bytes.get(at as usize))
                .is_some_and(|byte| {
                    byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_') || *byte >= 0x80
                })
        };
        match (here, before) {
            (Some(here), Some(before)) if word(Some(before)) && !word(Some(here)) => {
                vec![before, here]
            }
            (here, before) => here.into_iter().chain(before).collect(),
        }
    }

    /// What the symbol stands for. Empty when oxabl cannot say where it is
    /// declared.
    fn symbol_identities(&self, sym: SymbolId) -> Vec<Identity> {
        let cached = self.identities.borrow().get(&sym).cloned();
        let identity = cached.unwrap_or_else(|| {
            let identity = self.symbol_identity(sym);
            self.identities.borrow_mut().insert(sym, identity.clone());
            identity
        });
        identity.into_iter().collect()
    }

    fn symbol_identity(&self, sym: SymbolId) -> Option<Identity> {
        let symbols = &self.model.semantic.symbols;
        let symbol = symbols.get(sym);
        if let Some(ty) = symbols.builtin_class(sym) {
            return Some(Identity::BuiltinType(ty));
        }
        if let Some(row) = symbols.builtin_member(sym) {
            let row = Catalog::shipped().member(row);
            return Some(Identity::BuiltinMember(row.owner(), row.name_id()));
        }
        if let Some(file) = symbols
            .program_file(sym)
            .or_else(|| symbols.class_file(sym))
        {
            return self.path_of(file).map(Identity::File);
        }
        if let Some(file) = symbols.member_file(sym) {
            let name = str::to_ascii_lowercase(&symbol.name);
            return self.path_of(file).map(|path| Identity::Member(path, name));
        }
        if let Some(table) = symbols.field_table(sym) {
            return Some(self.field_identity(table, symbol.name.as_ref()));
        }
        // Only the default buffer of a table is the table. `FOR EACH` of a
        // database table scopes that buffer to its block, so its symbol is the
        // table too. A buffer the code declares (`DEFINE BUFFER`, a parameter
        // buffer) is its own record scope, whatever it is named.
        if symbol.declaration == NodeId::DUMMY {
            return self.table_of(symbol).map(Identity::Table);
        }
        if let Some(table) = symbol.table_id.filter(|_| self.scopes_its_block(symbol)) {
            return Some(Identity::Table(table));
        }
        Some(Identity::Declared(sym))
    }

    /// The field by its full name, so an abbreviation names the same field.
    fn field_identity(&self, table: TableId, name: &str) -> Identity {
        let full = self.run.config().schema.get_by_id(table).and_then(|found| {
            match found.resolve_field_by_name(name) {
                FieldResolution::Unique(field) => Some(str::to_ascii_lowercase(&field.name)),
                _ => None,
            }
        });
        Identity::Field(table, full.unwrap_or_else(|| str::to_ascii_lowercase(name)))
    }

    /// What the innermost name at expanded offset `virt` refers to.
    pub(crate) fn keys_in_expanded(&self, virt: u32) -> Vec<Key> {
        self.answer_at(virt).map(dedupe).unwrap_or_default()
    }

    /// Where byte `offset` of `file` (the root or an include the expansion
    /// read) lies in the expanded text.
    pub(crate) fn expanded_at(&self, file: &Path, offset: u32) -> Option<u32> {
        self.file_ids(file)
            .iter()
            .find_map(|id| self.expanded.expanded_offset(*id, offset))
    }

    /// The documented built-in type whose name is at byte `offset` of `file`,
    /// as the file's imports read it, and where the name is written in `file`.
    /// `None` on any other name, and on a name that a workspace class supplies
    /// (go to definition finds that one).
    pub fn builtin_type_at(&self, file: &Path, offset: u32) -> Option<(&'static str, Span)> {
        let (id, span) = self.builtin_type_id_at(file, offset)?;
        Some((Catalog::shipped().ty(id).name(), span))
    }

    /// [`Navigation::builtin_type_at`], with the type as its id in the shipped
    /// catalog.
    pub(crate) fn builtin_type_id_at(
        &self,
        file: &Path,
        offset: u32,
    ) -> Option<(BuiltinTypeId, Span)> {
        let file = search::normalize_lexically(file);
        for at in [Some(offset), offset.checked_sub(1)].into_iter().flatten() {
            let Some(virt) = self.expanded_at(&file, at) else {
                continue;
            };
            let symbols = &self.model.semantic.symbols;
            let site = self.innermost(
                virt,
                &|_| None,
                &|target, span| match target {
                    // A sure built-in name resolves to the symbol of the built-in type.
                    SiteTarget::Type(Resolution::Resolved(sym)) => symbols
                        .builtin_class(*sym)
                        .map(|known| Some((span, Some(known)))),
                    SiteTarget::Type(Resolution::Unresolved { .. }) => Some(Some((span, None))),
                    _ => None,
                },
                &|answer: &Option<(VirtualSpan, Option<BuiltinTypeId>)>| answer.is_some(),
                || None,
            );
            let Some((span, known)) = site.flatten() else {
                continue;
            };
            if let Some(known) = known {
                return Some((known, self.physical(span, &file)?));
            }
            let written = self.text(span)?;
            let imports = ImportContext::from_statements(
                self.parsed().program.statements,
                &self.parsed().program.pools,
            );
            let resolved = self
                .run
                .with_run_index(|index| imports.resolve_class(written, index));
            return match resolved {
                ClassResolution::Builtin(known) => Some((known, self.physical(span, &file)?)),
                _ => None,
            };
        }
        None
    }

    /// The uses of the name at byte `offset` of `file` that are written in
    /// `file`, in order, each once. The name is the one go to definition would
    /// answer for, and a use counts when it resolves to the same declaration.
    /// Empty when the name does not resolve, the offset is on no name, or the
    /// name has more than one possible declaration.
    ///
    /// The cost is one pass over the recorded sites. A site is compared by what
    /// its resolution already holds; only the cursor's own name, and with it
    /// the sites that spell the same name, ask the file system.
    pub fn highlights(&self, file: &Path, offset: u32) -> Vec<Highlight> {
        let file = search::normalize_lexically(file);
        let ids = self.file_ids(&file);
        let spelled = Cell::new(None);
        let mut wanted = None;
        for virt in self.cursor_candidates(&ids, offset) {
            if let Some(found) = self.innermost(
                virt,
                &|sym| self.symbol_identities(sym),
                &|target, span| {
                    let found = self.site_identities(target, span, Spelling::Any);
                    if found.as_ref().is_some_and(|found| !found.is_empty()) {
                        spelled.set(Some(span));
                    }
                    found
                },
                &|identities| !identities.is_empty(),
                Vec::new,
            ) {
                wanted = Some(found);
                break;
            }
        }
        // Fail closed: a name with several declarations marks none of them.
        let Some([wanted]) = wanted.as_deref() else {
            return Vec::new();
        };
        let wanted = wanted.clone();
        let same_spelling = match (&wanted, spelled.get().and_then(|span| self.text(span))) {
            (Identity::At(_), Some(text)) => Spelling::Of(text),
            _ => Spelling::None,
        };
        let symbols = &self.model.semantic.symbols;
        let mut uses: Vec<(VirtualSpan, bool)> = Vec::new();
        for site in symbols.sites() {
            let found = self.site_identities(&site.target, site.span, same_spelling);
            if found.as_deref() == Some(std::slice::from_ref(&wanted)) {
                uses.push((site.span, site.write));
            }
        }
        for (sym, symbol) in symbols.iter() {
            if symbol.declaration != NodeId::DUMMY
                && self.symbol_identities(sym) == std::slice::from_ref(&wanted)
            {
                // A buffer holds no value of its own: naming it declares no write.
                uses.push((symbol.name_span, symbol.kind != SymbolKind::Buffer));
            }
        }
        let mut found: Vec<Highlight> = innermost(uses)
            .into_iter()
            .filter_map(|(span, write)| {
                let span = self.physical(span, &file)?;
                Some(Highlight { span, write })
            })
            .collect();
        found.sort_by_key(|highlight| (highlight.span.start, highlight.span.end));
        let mut merged: Vec<Highlight> = Vec::with_capacity(found.len());
        for highlight in found {
            match merged.last_mut() {
                Some(last) if last.span == highlight.span => last.write |= highlight.write,
                _ => merged.push(highlight),
            }
        }
        merged
    }

    /// The include references, literal `RUN` targets and `USING` names written
    /// in the analysed file itself that name exactly one file. Text in a branch
    /// of `&IF` the preprocessor did not take is not analysed, so it has none.
    pub fn links(&self) -> Vec<Link> {
        let mut links: Vec<Link> = Vec::new();
        for expansion in self.expanded.include_expansions() {
            if expansion.parent.is_some() {
                continue;
            }
            if let Some(site) = expansion.site {
                links.push(Link {
                    span: site,
                    target: search::normalize_lexically(expansion.path),
                });
            }
        }
        let symbols = &self.model.semantic.symbols;
        for site in symbols.sites() {
            let (SiteTarget::Run(node) | SiteTarget::Using(node)) = site.target else {
                continue;
            };
            let Some(Resolution::Resolved(sym)) = self.model.semantic.references.get(node) else {
                continue;
            };
            let file = symbols
                .program_file(*sym)
                .or_else(|| symbols.class_file(*sym));
            let Some(target) = file.and_then(|file| self.path_of(file)) else {
                continue;
            };
            let Some(span) = self.expanded.resolve_root_span(to_span(site.span)) else {
                continue;
            };
            links.push(Link { span, target });
        }
        links.sort_by_key(|link| (link.span.start, link.span.end));
        links.dedup();
        links
    }

    /// The include whose `{...}` reference in `file` holds `offset`.
    fn include_at(&self, file: &Path, offset: u32) -> Option<Target> {
        self.include_holding(file, offset, 0)
    }

    /// As [`include_at`](Self::include_at), but a cursor directly before the
    /// `{` is outside the reference.
    pub(super) fn include_inside(&self, file: &Path, offset: u32) -> Option<Target> {
        self.include_holding(file, offset, 1)
    }

    /// The include whose reference holds `offset`, with the first `skip` bytes
    /// of the reference left out.
    fn include_holding(&self, file: &Path, offset: u32, skip: u32) -> Option<Target> {
        let expansions = self.expanded.include_expansions();
        expansions.iter().find_map(|expansion| {
            let site = expansion.site?;
            if offset < site.start + skip || offset >= site.end {
                return None;
            }
            let parent = match expansion.parent {
                None => self.root_path()?,
                Some(at) => search::normalize_lexically(expansions.get(at)?.path),
            };
            (parent == file).then(|| Target {
                path: search::normalize_lexically(expansion.path),
                span: None,
            })
        })
    }

    /// The file ids under which the expansion holds the bytes of `file`: the
    /// root, or each expansion of an include.
    pub(crate) fn file_ids(&self, file: &Path) -> Vec<FileId> {
        if self.root_path().as_deref() == Some(file) {
            return vec![self.expanded.root_file()];
        }
        self.expanded
            .include_expansions()
            .iter()
            .filter(|expansion| search::normalize_lexically(expansion.path) == file)
            .filter_map(|expansion| expansion.file)
            .collect()
    }

    pub(crate) fn root_path(&self) -> Option<PathBuf> {
        self.run.file().map(search::normalize_lexically)
    }

    /// The targets of the innermost name at expanded offset `virt`. `None` when
    /// no name there has an answer, `Some(empty)` when the name has no target.
    fn answer_at(&self, virt: u32) -> Option<Vec<Key>> {
        self.innermost(
            virt,
            &|sym| self.declaration_keys(sym),
            &|target, span| self.site_keys(target, span),
            &|keys| !keys.is_empty(),
            Vec::new,
        )
    }

    /// What the innermost name at expanded offset `virt` refers to, as
    /// `symbol` and `site` answer for it. `found` tells an answer from an
    /// answer of "nothing"; `nothing` makes the latter. `None` when no name
    /// there has an answer.
    fn innermost<T>(
        &self,
        virt: u32,
        symbol: &dyn Fn(SymbolId) -> T,
        site: &dyn Fn(&SiteTarget, VirtualSpan) -> Option<T>,
        found: &dyn Fn(&T) -> bool,
        nothing: fn() -> T,
    ) -> Option<T> {
        let all = self.model.semantic.symbols.sites();
        let site_index = self.site_index();
        let mut sites: Vec<_> = site_index.holding(virt).map(|at| &all[at]).collect();
        sites.sort_by_key(|site| (site.span.end - site.span.start, site.span.start));
        let declaration = self.declaration_at(virt);
        // Sites of one length name one thing; the first with an answer wins, and
        // one that answers "nothing" only stops the search when none has one.
        let mut at = 0;
        while at < sites.len() {
            let length = sites[at].span.end - sites[at].span.start;
            if let Some((sym, symbol_at)) = declaration
                && symbol_at.name_span.end - symbol_at.name_span.start <= length
            {
                return Some(symbol(sym));
            }
            let mut answered = false;
            while at < sites.len() && sites[at].span.end - sites[at].span.start == length {
                match site(&sites[at].target, sites[at].span) {
                    Some(answer) if found(&answer) => return Some(answer),
                    Some(_) => answered = true,
                    None => {}
                }
                at += 1;
            }
            if answered {
                return Some(nothing());
            }
        }
        declaration.map(|(sym, _)| symbol(sym))
    }

    /// The declaration whose own name holds expanded offset `virt`.
    fn declaration_at(&self, virt: u32) -> Option<(SymbolId, &oxabl_semantic::Symbol)> {
        let symbols = &self.model.semantic.symbols;
        let (declared, declaration_index) = self.declarations.get_or_init(|| {
            let declared: Vec<SymbolId> = symbols
                .iter()
                .filter(|(_, symbol)| {
                    symbol.declaration != NodeId::DUMMY
                        // `TABLE FOR tt` names the temp-table; the parameter
                        // symbol is no place of its own.
                        && !symbol.flags.contains(SymbolFlags::PARAM_TABLE_LIKE)
                })
                .map(|(sym, _)| sym)
                .collect();
            let index = SpanIndex::new(
                declared
                    .iter()
                    .enumerate()
                    .map(|(at, sym)| (symbols.get(*sym).name_span, at)),
            );
            (declared, index)
        });
        declaration_index
            .holding(virt)
            .map(|at| (declared[at], symbols.get(declared[at])))
            .min_by_key(|(sym, symbol)| (symbol.name_span.end - symbol.name_span.start, sym.raw()))
    }

    /// The tokens of the expanded text, lexed once for the model and with no
    /// parse. [`parsed`](Self::parsed) is for a request that reads the tree.
    pub(crate) fn tokens(&self) -> &[oxabl_lexer::Token] {
        match &self.parse {
            NavigationParse::Unit(unit) => unit.tokens(),
            NavigationParse::Lazy(parsed) => match parsed.get() {
                Some(parsed) => &parsed.tokens,
                None => self
                    .model
                    .tokens
                    .get_or_init(|| oxabl_lexer::tokenize(&self.expanded.text)),
            },
        }
    }

    /// The tokens and the tree of the expanded text.
    pub(crate) fn parsed(&self) -> ParsedView<'_> {
        match &self.parse {
            NavigationParse::Unit(unit) => ParsedView {
                tokens: unit.tokens(),
                program: unit.program(),
            },
            NavigationParse::Lazy(parsed) => {
                let parsed = parsed.get_or_init(|| Box::new(Parsed::of(&self.expanded.text)));
                ParsedView {
                    tokens: &parsed.tokens,
                    program: &parsed.program,
                }
            }
        }
    }

    /// The navigation sites, indexed by start once.
    pub(crate) fn site_index(&self) -> &SpanIndex {
        self.site_index.get_or_init(|| {
            let all = self.model.semantic.symbols.sites();
            SpanIndex::new(all.iter().enumerate().map(|(at, site)| (site.span, at)))
        })
    }

    /// The temp-table that the qualifier of the field at `span` reads
    /// (`tt.field`, `buffer.field`), when it is one.
    fn qualifier_temp_table(&self, span: VirtualSpan) -> Option<SymbolId> {
        let dot = span.start.checked_sub(1)?;
        if self.expanded.text.as_bytes().get(dot as usize) != Some(&b'.') {
            return None;
        }
        let all = self.model.semantic.symbols.sites();
        self.site_index()
            .holding(dot.checked_sub(1)?)
            .map(|at| &all[at])
            .filter(|site| site.span.end == dot)
            .find_map(|site| match site.target {
                SiteTarget::Symbol(sym) => Some(sym),
                SiteTarget::Reference(node) => match self.model.semantic.references.get(node)? {
                    Resolution::Resolved(sym) => Some(*sym),
                    Resolution::Unresolved { .. } => None,
                },
                _ => None,
            })
            .and_then(|sym| self.model.semantic.symbols.temp_table_of(sym))
    }

    /// What the declaration of `sym` itself names: its own place. One
    /// overload, not the others of its name.
    fn declaration_keys(&self, sym: SymbolId) -> Vec<Key> {
        self.symbol_targets(sym).into_iter().map(Key::At).collect()
    }

    pub(crate) fn symbol_keys(&self, sym: SymbolId) -> Vec<Key> {
        if let Some(keys) = self.symbol_keys.borrow().get(&sym) {
            return keys.clone();
        }
        let keys = self.computed_symbol_keys(sym);
        self.symbol_keys.borrow_mut().insert(sym, keys.clone());
        keys
    }

    fn computed_symbol_keys(&self, sym: SymbolId) -> Vec<Key> {
        oxabl_common::test_tally::count(oxabl_common::test_tally::SYMBOL_KEYS);
        let symbols = &self.model.semantic.symbols;
        if let Some(file) = symbols.member_file(sym)
            && let Some(path) = self.path_of(file)
        {
            let name = symbols.get(sym).name.as_ref();
            // Each overload: those the class file writes, and those its
            // includes write, which only the expansion places.
            let mut keys: Vec<Key> = self
                .member_spans(&path, name)
                .into_iter()
                .map(|span| {
                    Key::At(Target {
                        path: path.clone(),
                        span: Some(span),
                    })
                })
                .collect();
            let members = self.included_members(&path);
            for target in members
                .get(&name.to_ascii_lowercase())
                .into_iter()
                .flatten()
            {
                let key = Key::At(target.clone());
                if !keys.contains(&key) {
                    keys.push(key);
                }
            }
            if keys.is_empty() {
                keys.push(Key::Member {
                    class: path,
                    name: name.to_ascii_lowercase(),
                });
            }
            return keys;
        }
        let symbol = symbols.get(sym);
        if symbol.declaration != NodeId::DUMMY {
            // A method of this unit's class: each overload, also one an
            // include writes.
            let (at_span, by_name) = self.unit_methods();
            if let Some(name) = at_span.get(&(symbol.name_span.start, symbol.name_span.end)) {
                let mut keys: Vec<Key> = Vec::new();
                for span in by_name.get(name).into_iter().flatten() {
                    if let Some(place) = self.place(*span) {
                        let key = Key::At(place);
                        if !keys.contains(&key) {
                            keys.push(key);
                        }
                    }
                }
                if !keys.is_empty() {
                    return keys;
                }
            }
        }
        self.symbol_targets(sym).into_iter().map(Key::At).collect()
    }

    /// The methods of the expanded unit, indexed once.
    fn unit_methods(&self) -> &Methods {
        self.methods.get_or_init(|| {
            let mut at_span = HashMap::new();
            let mut by_name: HashMap<String, Vec<VirtualSpan>> = HashMap::new();
            for routine in self.routines() {
                if routine.kind != OutlineKind::Method {
                    continue;
                }
                let name = routine.name.to_ascii_lowercase();
                let span = routine.selection_span;
                at_span.insert((span.start, span.end), name.clone());
                by_name.entry(name).or_default().push(VirtualSpan {
                    start: span.start,
                    end: span.end,
                });
            }
            (at_span, by_name)
        })
    }

    /// What the name at a site refers to. `None` when the site has no answer,
    /// `Some(empty)` when its name has no target.
    pub(crate) fn site_keys(&self, target: &SiteTarget, span: VirtualSpan) -> Option<Vec<Key>> {
        oxabl_common::test_tally::count("references.site_keys");
        let at = |targets: Vec<Target>| targets.into_iter().map(Key::At).collect();
        match target {
            SiteTarget::Reference(node) => match self.model.semantic.references.get(*node)? {
                Resolution::Resolved(sym) => Some(
                    self.bare_like_field_key(*sym, span)
                        .unwrap_or_else(|| self.symbol_keys(*sym)),
                ),
                Resolution::Unresolved { .. } => Some(Vec::new()),
            },
            SiteTarget::Run(node) => match self.model.semantic.references.get(*node)? {
                // A program is never run through a handle.
                Resolution::Resolved(sym)
                    if self.model.semantic.symbols.program_file(*sym).is_some() =>
                {
                    Some(self.symbol_keys(*sym))
                }
                _ if let Some(keys) = self.handle_call_keys(span) => Some(keys),
                Resolution::Resolved(sym) => Some(self.symbol_keys(*sym)),
                Resolution::Unresolved {
                    reason: UnresolvedReason::Unknowable,
                    ..
                } => Some(at(self.candidates(span, NameKind::Program))),
                Resolution::Unresolved { .. } => Some(Vec::new()),
            },
            SiteTarget::Using(node) => self
                .type_targets(self.model.semantic.references.get(*node)?, span)
                .map(at),
            SiteTarget::Type(resolution) => self.type_targets(resolution, span).map(at),
            SiteTarget::Symbol(sym) => Some(self.symbol_keys(*sym)),
            SiteTarget::Table(table) => Some(at(self.table_target(*table).into_iter().collect())),
            SiteTarget::SchemaField(table) => {
                let name = self.text(span)?;
                if let Some(temp_table) = self.qualifier_temp_table(span)
                    && let Some(key) = self.like_field_key(temp_table, *table, name)
                {
                    return Some(vec![key]);
                }
                let targets = self.field_target(*table, name);
                Some(at(targets))
            }
        }
    }

    /// `tt.field` and a bare `field` of a temp-table `LIKE` a database table
    /// are the temp-table's own field, not the database field.
    fn like_field_key(
        &self,
        temp_table: SymbolId,
        table: oxabl_schema::TableId,
        name: &str,
    ) -> Option<Key> {
        let field = self.schema_field_name(table, name)?;
        let place = self.place(self.model.semantic.symbols.get(temp_table).name_span)?;
        Some(Key::TableField {
            table: place,
            name: field,
            schema: self.field_target(table, name).into_iter().next(),
        })
    }

    /// The key of the unqualified field at `span`, when `sym` is the database
    /// field that a temp-table copies.
    fn bare_like_field_key(&self, sym: SymbolId, span: VirtualSpan) -> Option<Vec<Key>> {
        let temp_table = self.model.semantic.symbols.like_field_owner(span)?;
        let table = self.model.semantic.symbols.field_table(sym)?;
        self.like_field_key(temp_table, table, self.text(span)?)
            .map(|key| vec![key])
    }

    fn type_targets(&self, resolution: &Resolution, span: VirtualSpan) -> Option<Vec<Target>> {
        Some(match resolution {
            Resolution::Resolved(sym) => self.symbol_targets(*sym),
            Resolution::Unresolved {
                reason: UnresolvedReason::Unknowable,
                ..
            } => self.candidates(span, NameKind::Class),
            Resolution::Unresolved { .. } => Vec::new(),
        })
    }

    /// The targets of a `RUN p IN h` whose name is at `span`. `None` when the
    /// `RUN` there names no handle, or names `THIS-PROCEDURE`.
    fn handle_call_keys(&self, span: VirtualSpan) -> Option<Vec<Key>> {
        match self.handle_call_target(span)? {
            CallTarget::InProgram { program, procedure } => {
                Some(self.procedure_keys(program, procedure))
            }
            _ => Some(Vec::new()),
        }
    }

    /// The call at `span` when it is a `RUN p IN h` through a handle: the
    /// handle's program is known, or the handle cannot be followed. `None` for
    /// every other `RUN`, `THIS-PROCEDURE` included.
    fn handle_call_target(&self, span: VirtualSpan) -> Option<&CallTarget> {
        let calls = self.calls();
        // `RUN` statements do not nest, so the nearest `RUN` that starts at or
        // before the name is the only one that can hold it.
        let before = calls
            .sites
            .partition_point(|site| site.at.start <= span.start);
        let site = calls.sites[..before].iter().rev().find(|site| {
            matches!(
                site.kind,
                CallKind::Run | CallKind::Persistent | CallKind::Remote
            )
        })?;
        if !(site.at.start <= span.start && span.end <= site.at.end) {
            return None;
        }
        match &site.target {
            target @ (CallTarget::InProgram { .. }
            | CallTarget::Unknown {
                reason: UnknownCall::Handle,
                ..
            }) => Some(target),
            _ => None,
        }
    }

    /// The places of a `RUN p IN h` whose name is at `span`, as
    /// [`handle_call_keys`](Self::handle_call_keys) finds them.
    pub(crate) fn handle_call_targets(&self, span: VirtualSpan) -> Option<Vec<Target>> {
        self.handle_call_keys(span)
            .map(|keys| dedupe(keys.into_iter().map(Key::into_target).collect()))
    }

    /// The calls of the expanded unit, extracted once.
    pub(crate) fn calls(&self) -> &FileCalls {
        self.model.calls.get_or_init(|| {
            let parsed = self.parsed();
            FileCalls::extract(
                parsed.program.statements,
                &parsed.program.pools,
                &self.expanded.text,
                parsed.tokens,
            )
        })
    }

    /// Internal procedure `procedure` in each file that supplies `program`, or
    /// the program when its text declares no such procedure.
    fn procedure_keys(&self, program: &str, procedure: &str) -> Vec<Key> {
        let paths = match self
            .run
            .with_run_index(|index| resolve_program(index, program))
        {
            ProgramAnswer::Found(file) => self.path_of(file).into_iter().collect(),
            ProgramAnswer::Unknown(UnknownCall::Ambiguous) => self
                .candidates_named(program, NameKind::Program)
                .into_iter()
                .map(|target| target.path)
                .collect(),
            ProgramAnswer::Unknown(_) => Vec::new(),
        };
        let procedure = procedure.trim_matches(['"', '\'']);
        let mut keys = Vec::new();
        for path in paths {
            let declared: Vec<Target> = self
                .program_procedures(&path)
                .into_iter()
                .filter(|(name, _)| name.eq_ignore_ascii_case(procedure))
                .map(|(_, target)| target)
                .collect();
            if declared.is_empty() {
                keys.push(Key::Undeclared {
                    program: path,
                    procedure: procedure.to_ascii_lowercase(),
                });
                continue;
            }
            keys.extend(declared.into_iter().map(Key::At));
        }
        keys
    }

    /// The internal procedures a program declares, in its own text or in an
    /// include it expands, each at its name in the file that writes it. The
    /// program's own outline when it cannot be expanded.
    fn program_procedures(&self, path: &Path) -> Vec<(String, Target)> {
        let procedure =
            |(name, kind, parent, target): &(String, OutlineKind, Option<OutlineKind>, Target)| {
                (*kind == OutlineKind::Procedure && parent.is_none())
                    .then(|| (name.clone(), target.clone()))
            };
        if let Some(found) = self.expanded_declarations(path) {
            return found.iter().filter_map(procedure).collect();
        }
        self.outline_of(path)
            .as_deref()
            .unwrap_or_default()
            .iter()
            .filter(|symbol| symbol.kind == OutlineKind::Procedure)
            .map(|symbol| {
                let target = Target {
                    path: path.to_path_buf(),
                    span: Some(symbol.selection_span),
                };
                (symbol.name.clone(), target)
            })
            .collect()
    }

    /// The members of the class in `path`, by folded name, as its expansion
    /// shows them. Empty for a class file that names no include and no
    /// preprocessor value (no `{`): its own outline shows every member. Built
    /// once per file and analysis.
    fn included_members(&self, path: &Path) -> Members {
        if let Some(known) = self.members.borrow().get(path) {
            return Rc::clone(known);
        }
        let mut members: HashMap<String, Vec<Target>> = HashMap::new();
        let expands = self
            .run
            .file_system()
            .read(path)
            .is_ok_and(|text| text.contains('{'));
        if expands {
            for (name, kind, parent, target) in self
                .expanded_declarations(path)
                .as_deref()
                .unwrap_or_default()
            {
                let member = is_member_kind(*kind)
                    && matches!(
                        parent,
                        Some(OutlineKind::Class | OutlineKind::Interface | OutlineKind::Enum)
                    );
                if member {
                    members
                        .entry(name.to_ascii_lowercase())
                        .or_default()
                        .push(target.clone());
                }
            }
        }
        let members = Rc::new(members);
        self.members
            .borrow_mut()
            .insert(path.to_path_buf(), Rc::clone(&members));
        members
    }

    /// The declarations of a program or class file as its expansion shows
    /// them, each at its name in the file that writes it. Expanded once per
    /// file and analysis. `None` when the file cannot be read or expanded.
    fn expanded_declarations(&self, path: &Path) -> Option<Declarations> {
        if let Some(known) = self.expanded_outlines.borrow().get(path) {
            return known.clone();
        }
        let found: Option<Declarations> = self.expand_declarations(path).map(Rc::from);
        self.expanded_outlines
            .borrow_mut()
            .insert(path.to_path_buf(), found.clone());
        found
    }

    fn expand_declarations(&self, path: &Path) -> Option<Vec<Declaration>> {
        let text = self.run.file_system().read(path).ok()?;
        let run = LintPipeline::new(self.run.config(), self.run.file_system());
        let file = run.with_file(path);
        let expansion = file.expand(&text);
        if expansion.preprocessing_failed() {
            return None;
        }
        let expanded = expansion.expanded()?;
        let root = search::normalize_lexically(path);
        let mut found = Vec::new();
        let outlined = self.run.search_outlines().expanded(path, &expanded.text)?;
        let mut stack: Vec<(&OutlineSymbol, Option<OutlineKind>)> =
            outlined.iter().map(|symbol| (symbol, None)).collect();
        while let Some((symbol, parent)) = stack.pop() {
            stack.extend(
                symbol
                    .children
                    .iter()
                    .map(|child| (child, Some(symbol.kind))),
            );
            let span = symbol.selection_span;
            let target = match expanded.resolve_root_span(span) {
                Some(span) => Target {
                    path: root.clone(),
                    span: Some(span),
                },
                None => {
                    let Some((file, span, _)) = expanded.resolve_include_span(span) else {
                        continue;
                    };
                    Target {
                        path: search::normalize_lexically(file),
                        span: Some(span),
                    }
                }
            };
            found.push((symbol.name.clone(), symbol.kind, parent, target));
        }
        Some(found)
    }

    /// Every file on the search path that the name written at `span` could
    /// mean, for a name the index declined to choose for.
    fn candidates(&self, span: VirtualSpan, kind: NameKind) -> Vec<Target> {
        match self.text(span) {
            Some(raw) => self.candidates_named(raw, kind),
            None => Vec::new(),
        }
    }

    fn candidates_named(&self, raw: &str, kind: NameKind) -> Vec<Target> {
        let raw = raw.trim().trim_matches(['"', '\'']);
        if raw.is_empty() {
            return Vec::new();
        }
        let config = self.run.config();
        let paths = config.include_paths_from(self.search_base.as_deref());
        search::find_candidates_with(
            self.run.file_system(),
            &paths,
            &IndexName::new(raw),
            kind,
            &config.run_extensions,
        )
        .into_iter()
        .map(|path| {
            let span = match kind {
                NameKind::Class => self.class_span(&path),
                NameKind::Program => None,
            };
            Target { path, span }
        })
        .collect()
    }

    /// The expanded text at `span`.
    pub(crate) fn text(&self, span: VirtualSpan) -> Option<&str> {
        self.expanded
            .text
            .get(span.start as usize..span.end as usize)
    }

    /// Where `sym` is declared. A buffer named like the table it reads (the
    /// buffer `FOR EACH customer` declares) means the table.
    fn symbol_targets(&self, sym: SymbolId) -> Vec<Target> {
        let symbols = &self.model.semantic.symbols;
        let symbol = symbols.get(sym);
        if let Some(file) = symbols.program_file(sym) {
            return self.file_target(file, |_| None);
        }
        if let Some(file) = symbols.class_file(sym) {
            return self.file_target(file, |path| self.class_span(path));
        }
        if let Some(file) = symbols.member_file(sym) {
            let Some(path) = self.path_of(file) else {
                return Vec::new();
            };
            let spans = self.member_spans(&path, symbol.name.as_ref());
            if spans.is_empty() {
                return vec![Target { path, span: None }];
            }
            return spans
                .into_iter()
                .map(|span| Target {
                    path: path.clone(),
                    span: Some(span),
                })
                .collect();
        }
        if let Some(table) = symbols.field_table(sym) {
            return self.field_target(table, symbol.name.as_ref());
        }
        if symbol.kind == SymbolKind::Sequence {
            return self.sequence_target(symbol).into_iter().collect();
        }
        if let Some(table) = self.table_of(symbol) {
            return self.table_target(table).into_iter().collect();
        }
        if symbol.declaration == NodeId::DUMMY {
            return Vec::new();
        }
        self.place(symbol.name_span).into_iter().collect()
    }

    /// The schema table a buffer means: one the analysis made for a table name
    /// (`FOR EACH customer`), or one named like the table it reads.
    fn table_of(&self, symbol: &oxabl_semantic::Symbol) -> Option<oxabl_schema::TableId> {
        let table_named = matches!(symbol.kind, SymbolKind::Buffer | SymbolKind::TempTable)
            && (symbol.declaration == NodeId::DUMMY || self.names_its_table(symbol));
        symbol.table_id.filter(|_| table_named)
    }

    /// Whether `symbol` is the buffer of a `FOR EACH`: the resolver declares it
    /// in the block that the statement opens.
    fn scopes_its_block(&self, symbol: &oxabl_semantic::Symbol) -> bool {
        let scope = self.model.semantic.scope_tree.get(symbol.declared_in);
        symbol.kind == SymbolKind::Buffer
            && scope.kind() == ScopeKind::Block
            && scope.owner_node() == symbol.declaration
    }

    /// Whether a buffer's name is the name of the table it reads, so the name at
    /// its declaration names the table.
    fn names_its_table(&self, symbol: &oxabl_semantic::Symbol) -> bool {
        let Some(table) = symbol
            .table_id
            .and_then(|id| self.run.config().schema.get_by_id(id))
        else {
            return false;
        };
        let written = self.text(symbol.name_span).unwrap_or_default();
        let unqualified = written.rsplit('.').next().unwrap_or(written);
        unqualified.eq_ignore_ascii_case(table.name.as_ref())
            || self.implicit_abbreviation(symbol, unqualified, table.name.as_ref())
    }

    /// Whether the buffer is the one that a record phrase makes for a table
    /// that it names by an abbreviation (`FOR EACH cust`): the name written
    /// there is a proper start of the table's name, and no `DEFINE BUFFER` or
    /// `BUFFER` parameter gave the buffer a name of its own.
    fn implicit_abbreviation(
        &self,
        symbol: &oxabl_semantic::Symbol,
        written: &str,
        table: &str,
    ) -> bool {
        let proper_start = !written.is_empty()
            && written.len() < table.len()
            && table.as_bytes()[..written.len()].eq_ignore_ascii_case(written.as_bytes());
        if symbol.kind != SymbolKind::Buffer || !proper_start {
            return false;
        }
        let tokens = self.parsed().tokens;
        let at = tokens.partition_point(|token| token.start < symbol.name_span.start);
        at > 0
            && tokens
                .get(at)
                .is_some_and(|token| token.start == symbol.name_span.start)
            && tokens[at - 1].kind != oxabl_lexer::Kind::Buffer
    }

    fn file_target(
        &self,
        file: IndexedFileId,
        span: impl FnOnce(&Path) -> Option<Span>,
    ) -> Vec<Target> {
        let Some(path) = self.path_of(file) else {
            return Vec::new();
        };
        let span = span(&path);
        vec![Target { path, span }]
    }

    pub(crate) fn path_of(&self, file: IndexedFileId) -> Option<PathBuf> {
        self.run
            .indexed_path(file)
            .or_else(|| (self.file_of)(file))
            .map(|path| search::normalize_lexically(&path))
    }

    fn table_target(&self, table: oxabl_schema::TableId) -> Option<Target> {
        let (path, table) = self.run.config().schema.table_source(table)?;
        Some(Target {
            path: path.to_path_buf(),
            span: Some(table.source.span),
        })
    }

    /// The declaration of the database sequence `name` in its `.df`.
    fn sequence_target(&self, symbol: &oxabl_semantic::Symbol) -> Option<Target> {
        let schema = &self.run.config().schema;
        let (path, sequence) = if schema.is_multi() {
            // The symbol stands at the first use of its sequence, whose answer
            // names the database.
            let first_use = Span {
                start: symbol.name_span.start,
                end: symbol.name_span.end,
            };
            let (SequenceResolution::One(id), _) =
                self.model.semantic.sequence_resolutions().get(&first_use)?
            else {
                return None;
            };
            schema.sequence_source_by_id(*id)?
        } else {
            schema.sequence_source(&oxabl_schema::fold_atom(symbol.name.as_ref()))?
        };
        Some(Target {
            path: path.to_path_buf(),
            span: Some(sequence.source.span),
        })
    }

    /// The name of the field of `table` that `name` means, as the schema
    /// spells it.
    fn schema_field_name(&self, table: oxabl_schema::TableId, name: &str) -> Option<String> {
        let table = self.run.config().schema.get_by_id(table)?;
        match table.resolve_field_by_name(name) {
            oxabl_schema::FieldResolution::Unique(field) => Some(field.name.to_string()),
            _ => None,
        }
    }

    pub(crate) fn field_target(&self, table: oxabl_schema::TableId, name: &str) -> Vec<Target> {
        let Some((path, table)) = self.run.config().schema.table_source(table) else {
            return Vec::new();
        };
        match table.resolve_field_by_name(name) {
            oxabl_schema::FieldResolution::Unique(field) => vec![Target {
                path: path.to_path_buf(),
                span: Some(field.source.span),
            }],
            _ => Vec::new(),
        }
    }

    /// A span of the expanded text in the file that wrote it.
    pub(crate) fn place(&self, span: VirtualSpan) -> Option<Target> {
        let span = to_span(span);
        if let Some(root) = self.expanded.resolve_root_span(span) {
            return Some(Target {
                path: self.root_path()?,
                span: Some(root),
            });
        }
        let (path, span, _) = self.expanded.resolve_include_span(span)?;
        Some(Target {
            path: search::normalize_lexically(path),
            span: Some(span),
        })
    }

    /// The name of the class, interface or enum a `.cls` file declares.
    pub(crate) fn class_span(&self, path: &Path) -> Option<Span> {
        let symbols = self.outline_of(path)?;
        symbols
            .iter()
            .find(|symbol| {
                matches!(
                    symbol.kind,
                    OutlineKind::Class | OutlineKind::Interface | OutlineKind::Enum
                )
            })
            .map(|symbol| symbol.selection_span)
    }

    /// Each declaration of member `name` in the class of a `.cls` file: one per
    /// overload of a method.
    pub(crate) fn member_spans(&self, path: &Path, name: &str) -> Vec<Span> {
        let Some(symbols) = self.outline_of(path) else {
            return Vec::new();
        };
        let mut spans = Vec::new();
        for class in symbols.iter() {
            for member in &class.children {
                if names_a_member(member.kind) && member.name.eq_ignore_ascii_case(name) {
                    spans.push(member.selection_span);
                }
            }
        }
        spans
    }

    /// The outline of a file, read once per analysis and outlined once per
    /// search ([`crate::SearchOutlines`]).
    pub(crate) fn outline_of(&self, path: &Path) -> Option<Arc<[OutlineSymbol]>> {
        if let Some(known) = self.outlines.borrow().get(path) {
            return known.clone();
        }
        let outlined = self
            .run
            .file_system()
            .read(path)
            .ok()
            .and_then(|text| self.run.search_outlines().written(path, &text));
        self.outlines
            .borrow_mut()
            .insert(path.to_path_buf(), outlined.clone());
        outlined
    }
}

/// Whether a child of a class in an outline of this kind is a member.
pub(crate) fn names_a_member(kind: OutlineKind) -> bool {
    matches!(
        kind,
        OutlineKind::Method
            | OutlineKind::Property
            | OutlineKind::Event
            | OutlineKind::Variable
            | OutlineKind::Buffer
            | OutlineKind::TempTable
            | OutlineKind::Dataset
            | OutlineKind::DataSource
            | OutlineKind::EnumMember
    )
}

/// Whether a class member of this kind can be named from another file.
pub(crate) fn is_member_kind(kind: OutlineKind) -> bool {
    matches!(
        kind,
        OutlineKind::Method
            | OutlineKind::Property
            | OutlineKind::Event
            | OutlineKind::Variable
            | OutlineKind::TempTable
            | OutlineKind::Buffer
            | OutlineKind::Dataset
            | OutlineKind::DataSource
            | OutlineKind::EnumMember
    )
}

/// The kinds of the rows that the built-in type `owner` declares with the member name `name`.
fn member_kinds(owner: BuiltinTypeId, name: BuiltinNameId) -> Vec<BuiltinMemberKind> {
    let catalog = Catalog::shipped();
    let mut kinds: Vec<BuiltinMemberKind> = Vec::new();
    for row in catalog.members_named(owner, name) {
        let kind = catalog.member(row).kind();
        if !kinds.contains(&kind) {
            kinds.push(kind);
        }
    }
    kinds
}

fn to_span(span: VirtualSpan) -> Span {
    Span {
        start: span.start,
        end: span.end,
    }
}

/// The spans of `uses` that contain no other span of it, one per span, a write
/// when any use of it writes. A call site covers its whole call as well as its
/// name; only the name is a use.
fn innermost(mut uses: Vec<(VirtualSpan, bool)>) -> Vec<(VirtualSpan, bool)> {
    uses.sort_by_key(|(span, _)| (span.start, std::cmp::Reverse(span.end)));
    let mut merged: Vec<(VirtualSpan, bool)> = Vec::with_capacity(uses.len());
    for (span, write) in uses {
        match merged.last_mut() {
            Some((last, last_write)) if *last == span => *last_write |= write,
            _ => merged.push((span, write)),
        }
    }
    // Later entries start at or after an entry's start, so the entry contains
    // one when the least end after it is within its own end.
    let mut least_end = u32::MAX;
    let mut keep = vec![false; merged.len()];
    for (at, (span, _)) in merged.iter().enumerate().rev() {
        keep[at] = least_end > span.end;
        least_end = least_end.min(span.end);
    }
    merged
        .into_iter()
        .zip(keep)
        .filter_map(|(use_, keep)| keep.then_some(use_))
        .collect()
}

fn dedupe<T: PartialEq>(targets: Vec<T>) -> Vec<T> {
    let mut kept: Vec<T> = Vec::with_capacity(targets.len());
    for target in targets {
        if !kept.contains(&target) {
            kept.push(target);
        }
    }
    kept
}

#[cfg(test)]
mod span_index_tests {
    use oxabl_common::{VirtualSpan, test_tally};

    use super::SpanIndex;

    #[test]
    fn one_walk_finds_the_spans_that_hold_a_place() {
        // Every start and length in a short text, nested and crossing, and
        // some twice, in an order that is not that of the starts.
        let spans: Vec<(u32, u32)> = (0..200_u32)
            .map(|at| at * 37 % 101)
            .map(|at| (at % 12, at % 12 + at % 7))
            .collect();
        let index = SpanIndex::new(
            spans
                .iter()
                .enumerate()
                .map(|(at, &(start, end))| (VirtualSpan::new(start, end), at)),
        );
        for length in 1..5 {
            // Every set of places in the first twelve bytes.
            for set in 0..1_u32 << 12 {
                let places: Vec<u32> = (0..12).filter(|at| set & (1 << at) != 0).collect();
                let expected: Vec<usize> = (0..spans.len())
                    .filter(|&at| {
                        let (start, end) = spans[at];
                        places
                            .iter()
                            .any(|&place| start <= place && place + length <= end)
                    })
                    .collect();
                assert_eq!(
                    index.holding_any(&places, length),
                    expected,
                    "{length} bytes at {places:?}"
                );
            }
        }
    }

    #[test]
    fn a_walk_reads_only_the_spans_near_a_place() {
        let index = SpanIndex::new(
            (0..1000_u32).map(|at| (VirtualSpan::new(at * 10, at * 10 + 4), at as usize)),
        );
        let label = "two places in a thousand spans";
        let found =
            test_tally::within(|| label.to_string(), || index.holding_any(&[5000, 9000], 3));
        assert_eq!(found, [500, 900]);
        let read: usize = test_tally::counts()
            .expect("the test build counts events")
            .into_iter()
            .filter(|(held, event, _)| held == label && *event == test_tally::SPAN_SCAN)
            .map(|(.., count)| count)
            .sum();
        assert_eq!(read, 2, "the spans that start within four bytes of a place");
    }
}
