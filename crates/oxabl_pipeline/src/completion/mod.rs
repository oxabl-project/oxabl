//! Code completion: the items for the cursor in a document. See
//! `docs/design/completion.md`.
//!
//! The context comes from the tokens of the current text ([`context`]); the
//! names, scopes and types come from a base, one analysis of the compilation
//! unit, which can be of an older text ([`base`]). The engine needs no salsa:
//! the daemon keeps the bases and hands one in.
//!
//! Completion fails closed. When oxabl does not know the context at the
//! cursor, the answer is `None`. A list that can miss items says so with
//! [`CompletionList::incomplete`].

mod base;
mod call_fill;
pub(crate) mod case;
mod context;
mod databases;
mod handles;
mod header;
mod joins;
mod keywords;
mod listing_cache;
mod members;
mod names;
mod paths;
mod rank;
mod records;
mod snippets;
pub(crate) mod tokens;
pub(crate) mod types;

use std::cell::OnceCell;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_lexer::Kind;
use oxabl_semantic::{ClassListing, ScopeId, ScopeKind};
use oxabl_style::KeywordCase;
use oxabl_workspace::{DirEntry, FileSystem};

pub use call_fill::{
    CallArguments, CallFillRequest, DeclaredCallees, ItemAction, OpenedCall, fill_call, open_call,
};
pub use databases::{REPLAYED, SPELLED};
pub use handles::{STORED_AT, reference_documentation};
pub use header::{ClassHeader, class_header};
pub use listing_cache::{CachedListing, LISTING_TTL, ListingCache, MAX_LISTINGS};
pub(crate) use members::member_kind;
pub use members::{ClassMemo, MemoView, member_documentation};
pub use oxabl_lexer::Token;
pub use tokens::Prior;

use crate::keyword_docs::KEYWORD_DOCS;
use crate::relations::Relations;
use crate::{Navigation, PipelineConfig};
use base::Mapped;
use case::Case;
use context::{Context, Found};
use keywords::{Keyword, Place};
use names::Wanted;
use rank::{Quality, fit, nearness};

/// The most items one answer holds. A longer list is cut after ranking and is
/// incomplete.
pub const LIMIT: usize = 200;

/// One completion request: the document as the editor holds it, and the
/// cursor.
pub struct CompletionRequest<'r> {
    /// The current text of the document.
    pub text: &'r str,
    /// The byte of the cursor in `text`.
    pub offset: u32,
    /// The document's path, as the base's expansion names it.
    pub path: &'r Path,
    /// `keyword_case` of the file's `[workspace.style]`.
    pub keyword_case: KeywordCase,
    /// Whether the client takes snippet items.
    pub snippets: bool,
    /// What a call item inserts after its name: `docs/design/call-fill.md`.
    pub call_arguments: CallArguments,
    /// The character the person typed that made the client ask, when it
    /// asked for that reason.
    pub trigger: Option<char>,
    /// The configuration of the document: the include paths and the
    /// extensions of `RUN`, and the schema when no base is read.
    pub config: &'r PipelineConfig,
    /// What lists the directories of the include paths.
    pub listing: &'r dyn DirListing,
    /// The classes of the include paths, for the types. `None`: no class is
    /// listed and a list of types is incomplete.
    pub classes: Option<&'r dyn ClassCatalog>,
    /// The relations between the tables of the schema, for the join items
    /// after `WHERE` and the `OF` items after a record. `None`: no join item.
    /// [`Needs::relations`] says whether a request reads them.
    pub relations: Option<&'r Relations>,
}

/// The classes, interfaces and enums of the include paths, for type
/// completion. The workspace listing of the daemon is one catalog; the
/// built-in classes of #154 are another.
pub trait ClassCatalog {
    /// The classes of the include path `entries`: one list for each entry, in
    /// order, with the qualified name of a class under its entry. The first
    /// entry that holds a name wins, so a later list can repeat it.
    fn classes(&self, entries: &[PathBuf]) -> ListedClasses;
}

/// The answer of [`ClassCatalog::classes`].
#[derive(Debug, Clone, Default)]
pub struct ListedClasses {
    pub lists: Vec<Arc<[ClassListing]>>,
    /// False while the catalog is being made, and when it stopped at its
    /// limit.
    pub complete: bool,
}

/// The entries of a directory, for the paths of `RUN` and `{`.
pub trait DirListing {
    /// The entries of `dir`, sorted by name; `None` when they cannot be
    /// listed (as [`FileSystem::list_dir`]), never for an empty directory.
    fn list(&self, dir: &Path) -> Option<Arc<[DirEntry]>>;
}

/// A [`DirListing`] that lists each directory through a file system when it
/// is asked, with no cache.
pub struct FreshListing<'f>(pub &'f dyn FileSystem);

impl DirListing for FreshListing<'_> {
    fn list(&self, dir: &Path) -> Option<Arc<[DirEntry]>> {
        sorted_listing(self.0, dir)
    }
}

/// The entries of `dir` that `fs` lists, sorted by name.
pub fn sorted_listing(fs: &dyn FileSystem, dir: &Path) -> Option<Arc<[DirEntry]>> {
    let mut entries = fs.list_dir(dir)?;
    entries.sort_by(|a, b| a.name.cmp(&b.name));
    Some(entries.into())
}

/// The analysis completion reads, with the text of the document it was made
/// from.
pub struct CompletionBase<'b, 's, 'a> {
    pub navigation: &'b Navigation<'s, 'a>,
    /// The text of the document that the analysis read.
    pub text: &'b str,
    /// The document is an include analysed alone: the names of its includer
    /// are not known.
    pub fragment: bool,
    /// The base is older than the text of a file it read other than the
    /// document (the root of an include, or another include): its names can
    /// be out of date.
    pub stale: bool,
    /// The tokens of `text`, as [`lex`] gives them. A request lexes only what
    /// differs from them. `None`: the request lexes the whole current text.
    pub tokens: Option<&'b [Token]>,
    /// The answers about other classes that earlier requests of this base
    /// read, so a request parses no class file again. `None`: each request
    /// asks the index.
    pub classes: Option<MemoView<'b>>,
    /// The declarations of the routines of the analysis, for the call fill.
    /// `None`: a call item asks for its fill after the insert.
    pub callees: Option<&'b DeclaredCallees>,
}

impl CompletionBase<'_, '_, '_> {
    fn prior(&self) -> Option<Prior<'_>> {
        self.tokens.map(|tokens| Prior {
            text: self.text,
            tokens,
        })
    }
}

/// The tokens of `text`, for [`CompletionBase::tokens`].
pub fn lex(text: &str) -> Vec<Token> {
    oxabl_lexer::tokenize(text)
}

/// The answer to a [`CompletionRequest`]. Offsets are bytes of the current
/// text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompletionList {
    /// The list can miss items, or change as the person types: the client
    /// asks again at each key.
    pub incomplete: bool,
    pub items: Vec<CompletionItem>,
    /// The start of the word an item replaces.
    pub word_start: u32,
    /// The end of the word after the cursor.
    pub word_end: u32,
    /// The cursor.
    pub cursor: u32,
}

/// One item of a [`CompletionList`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompletionItem {
    pub label: String,
    pub kind: ItemKind,
    pub detail: Option<String>,
    /// Orders the items: see `docs/design/completion.md`, "Match, rank and
    /// limit".
    pub sort_text: String,
    /// The text that replaces the word.
    pub insert: String,
    /// `insert` is in snippet syntax.
    pub snippet: bool,
    /// What `completionItem/resolve` reads.
    pub data: ItemData,
    /// What the client does after it inserts the item.
    pub action: ItemAction,
    /// Text the item inserts elsewhere in the document when it is accepted: the
    /// `USING` line of a type.
    pub additional_edits: Vec<Insertion>,
}

/// Text inserted at one place of the current text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Insertion {
    /// The byte of the current text.
    pub at: u32,
    pub text: String,
}

/// What an item is, for its icon.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ItemKind {
    Keyword,
    Snippet,
    Variable,
    Property,
    Method,
    Function,
    Struct,
    Field,
    Class,
    Interface,
    Enum,
    EnumMember,
    Event,
    Module,
    File,
    Folder,
    Constant,
}

/// What resolve reads for an item.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ItemData {
    None,
    /// An entry of the keyword documentation index.
    Doc(u16),
    /// A symbol of the base the item came from, by its raw id.
    Symbol(u32),
    /// A table of the base's schema, by its raw id.
    Table(u32),
    /// Field `field` (its place in the table) of table `table` of the base's
    /// schema.
    Field {
        table: u32,
        field: u32,
    },
    /// A program or include file. Boxed, so the other items stay small.
    Path(Box<PathData>),
    /// A member of a class of the workspace. Boxed, so the other items stay
    /// small.
    Member(Box<MemberData>),
    /// A class, an interface or an enum, by its full name. Only an item of an
    /// answer has it.
    Class(Box<str>),
    /// The item adds a `USING` line when it is accepted. The answer moves the
    /// insertion to [`CompletionItem::additional_edits`]; resolve reads no
    /// data of it.
    Using(Box<Insertion>),
    /// A table name that is not written yet: the answer spells it for the
    /// items that it keeps, and gives each the data of `symbol`, or else of
    /// `table`. No item of an answer has it.
    Spelled {
        table: u32,
        symbol: Option<u32>,
    },
    /// An attribute or a method of a handle type, or a member of a built-in
    /// class, by a key that [`reference_documentation`] reads. It needs no
    /// base: the tables are static.
    Reference(String),
}

/// A member of a class file of the workspace, by the class that declares it.
/// Resolve finds the file again by the name of the class: the ids of the
/// index are valid in one run only.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemberData {
    /// The qualified name of the declaring class.
    pub class: String,
    /// What the member is: a code that [`member_documentation`] reads.
    pub kind: &'static str,
    pub name: String,
}

/// A program or include file of an item: its path as the item writes it,
/// and the include path entry it is under.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PathData {
    pub path: String,
    pub entry: PathBuf,
}

/// An item before it is ranked.
struct Candidate {
    label: String,
    kind: ItemKind,
    detail: Option<String>,
    insert: String,
    snippet: bool,
    data: ItemData,
    /// How well the item fits the place: [`fit`].
    fit: u8,
    nearness: u8,
}

impl Candidate {
    fn keyword(keyword: &Keyword, case: Case) -> Candidate {
        let label = case.apply(keyword.word);
        Candidate {
            insert: label.clone(),
            label,
            kind: ItemKind::Keyword,
            detail: keyword.title.map(str::to_string),
            snippet: false,
            data: keyword_doc(keyword).map_or(ItemData::None, ItemData::Doc),
            fit: fit::OTHER,
            nearness: nearness::KEYWORD,
        }
    }
}

/// The entry of the documentation index that a keyword item resolves to.
fn keyword_doc(keyword: &Keyword) -> Option<u16> {
    let title = keyword.title?;
    KEYWORD_DOCS
        .iter()
        .position(|doc| doc.title == title)
        .map(|at| at as u16)
}

/// The documentation of entry `doc` of the keyword documentation index, as
/// hover shows it.
pub fn keyword_documentation(doc: u16) -> Option<String> {
    KEYWORD_DOCS
        .get(doc as usize)
        .map(crate::navigate::hover::doc_markdown)
}

/// The documentation of symbol `symbol` (raw id) of the base `navigation`
/// reads, as the hover of its declaration shows it.
pub fn symbol_documentation(navigation: &Navigation<'_, '_>, symbol: u32) -> Option<String> {
    if symbol as usize >= navigation.model.semantic.symbols.len() {
        return None;
    }
    navigation.symbol_hover(oxabl_semantic::SymbolId::new(symbol))
}

/// The documentation of table `table` (raw id) of `schema`, or of its field
/// at place `field`, as hover shows them.
pub fn table_documentation(
    schema: &oxabl_schema::Schema,
    table: u32,
    field: Option<u32>,
) -> Option<String> {
    let id = oxabl_schema::TableId::new(table);
    match field {
        None => crate::schema_hover::table_in(schema, id),
        Some(at) => {
            let field = schema.get_by_id(id)?.fields.get(at as usize)?;
            crate::schema_hover::field_in(schema, id, field)
        }
    }
}

/// The documentation of a program or include file: its path relative to the
/// include path entry `entry`.
pub fn path_documentation(path: &str, entry: &Path) -> String {
    format!(
        "`{path}`\n\nIn the include path entry `{}`",
        entry.display()
    )
}

/// The items for `request`. `base` is the analysis of the document, `None`
/// when none could be made. `None` when oxabl does not know what the cursor
/// needs.
pub fn complete(
    request: &CompletionRequest<'_>,
    base: Option<&CompletionBase<'_, '_, '_>>,
) -> Option<CompletionList> {
    let text = request.text;
    let cursor = request.offset.min(text.len() as u32);
    let tokens = tokens::of_request(text, cursor, base.and_then(CompletionBase::prior));
    let found = context::find(text, &tokens, cursor)?;
    if let Some(trigger) = request.trigger
        && !found.context.takes_trigger(trigger)
    {
        return None;
    }
    let word = &text[found.word_start as usize..cursor as usize];
    let case = Case::of(request.keyword_case, word, text, &tokens, found.before);
    // Inside a `{...}` reference the cursor has no place of its own: the
    // reference is where the text before it ends.
    let (at, reference) = if found.context.in_reference() {
        (found.window_start, true)
    } else {
        (cursor, false)
    };
    let mapped = match base {
        Some(base) => Some(base::map(
            base,
            request.path,
            text,
            &tokens,
            at,
            &found,
            reference,
        )?),
        None => None,
    };
    let engine = Engine {
        request,
        base,
        mapped: mapped.as_ref(),
        tokens: &tokens,
        found: &found,
        case,
        speller: OnceCell::new(),
        table_choice: OnceCell::new(),
    };
    let (candidates, incomplete) = engine.collect()?;
    Some(engine.finish(candidates, incomplete, word, cursor))
}

/// What makes the items of one context.
type Collector = fn(&Engine<'_, '_, '_, '_>, &Context) -> Option<(Vec<Candidate>, bool)>;

/// The collector of `context`. `None` when no collector answers it yet: the
/// answer is `null`, and no base is needed.
fn collector(context: &Context) -> Option<Collector> {
    Some(match context {
        Context::StatementStart => |engine, _| engine.statement_start(),
        Context::DefineKeywords { .. } => |engine, context| match context {
            Context::DefineKeywords { modifiers } => engine.define_keywords(modifiers),
            _ => None,
        },
        Context::Values { .. } => |engine, _| engine.names(Wanted::Values),
        Context::Where => |engine, _| engine.where_names(),
        Context::RecordOptions => |engine, _| engine.record_options(),
        Context::PhraseOptions(_) => |engine, context| match context {
            Context::PhraseOptions(phrase) => Some((
                keywords::phrase_options(phrase)
                    .iter()
                    .map(|keyword| Candidate::keyword(keyword, engine.case))
                    .collect(),
                false,
            )),
            _ => None,
        },
        Context::Records(_) => |engine, context| match context {
            Context::Records(after) => engine.names(Wanted::Records(*after)),
            _ => None,
        },
        Context::Qualified { .. } => |engine, context| match context {
            Context::Qualified {
                qualifier,
                after_record,
            } => engine.qualified(*qualifier, *after_record),
            _ => None,
        },
        Context::Run => |engine, _| engine.run_targets(),
        Context::IncludeFiles => |engine, _| engine.include_files(),
        Context::PreprocessorNames => |engine, _| engine.preprocessor_names(),
        Context::IncludeArguments => |engine, _| engine.include_arguments(),
        Context::Members => |engine, _| engine.members(),
        Context::Types(_) => |engine, context| match context {
            Context::Types(slot) => engine.types(*slot),
            _ => None,
        },
    })
}

/// What the answer to a request reads besides its text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Needs {
    /// An analysis of the document: see [`wants_base`].
    pub base: bool,
    /// The relations between tables: the cursor is where the join items of
    /// `WHERE` and `OF` come.
    pub relations: bool,
}

/// Whether the answer to `request` reads a base, so the caller needs one.
/// False when the text at the cursor asks for nothing completion answers, when
/// the trigger character does not start the context (the answer is `null`
/// whatever the base), and when the context reads no analysis (the tables of a
/// database after `FIND FIRST shop.`, the include files of a procedure file):
/// then the caller makes no base and asks with none. A window after an include
/// always reads a base: the expanded text says whether the reference ended a
/// statement.
///
/// `prior` is an older analysis' text and tokens, when the caller has one: the
/// request then lexes only what the edit changed.
pub fn wants_base(request: &CompletionRequest<'_>, prior: Option<Prior<'_>>) -> bool {
    needs(request, prior).base
}

/// What `request` reads: [`wants_base`], and whether the relations are read.
pub fn needs(request: &CompletionRequest<'_>, prior: Option<Prior<'_>>) -> Needs {
    let text = request.text;
    let cursor = request.offset.min(text.len() as u32);
    let tokens = tokens::of_request(text, cursor, prior);
    let Some(found) = context::find(text, &tokens, cursor) else {
        return Needs {
            base: false,
            relations: false,
        };
    };
    let answered = request
        .trigger
        .is_none_or(|trigger| found.context.takes_trigger(trigger))
        && collector(&found.context).is_some();
    // A window after an include needs the expanded text to say whether the
    // reference ends a statement, whatever the context.
    let base = answered
        && (found.after_include
            || match found.context {
                Context::Qualified { after_record, .. } => !after_record,
                Context::IncludeFiles => is_include(request.path),
                // The types come from the text and the class listing.
                Context::Types(_) => false,
                _ => true,
            });
    Needs {
        base,
        relations: base && found.reads_relations(),
    }
}

/// One request's state, shared by the collectors.
struct Engine<'e, 'b, 's, 'a> {
    request: &'e CompletionRequest<'e>,
    base: Option<&'e CompletionBase<'b, 's, 'a>>,
    mapped: Option<&'e Mapped>,
    tokens: &'e tokens::TokenStream<'e>,
    found: &'e Found,
    case: Case,
    /// Made once, as it replays the bindings to the cursor.
    speller: OnceCell<databases::Speller>,
    /// The choice of tables that the snippets share.
    table_choice: OnceCell<Option<String>>,
}

impl Engine<'_, '_, '_, '_> {
    /// The candidates of the context, and whether the list is incomplete.
    /// `None` when the context has no answer.
    fn collect(&self) -> Option<(Vec<Candidate>, bool)> {
        if (self.found.reaches_start || self.found.after_include) && !self.window_may_start_here() {
            return None;
        }
        collector(&self.found.context)?(self, &self.found.context)
    }

    /// Whether a window that reaches the start of the document starts a
    /// statement there. In a file that is its own root it does. In an include,
    /// the statement can have begun in the includer: in a selected root, the
    /// window starts here only when the expanded text before the include ends
    /// a statement; an include analysed alone cannot tell.
    ///
    /// A window that starts after an include reference needs the same
    /// evidence at that reference: the reference is a boundary only when its
    /// expanded text ends a statement.
    fn window_may_start_here(&self) -> bool {
        if self.found.after_include {
            return self.include_ends_statement();
        }
        let Some((base, mapped)) = self.based() else {
            return !is_include(self.request.path);
        };
        let navigation = base.navigation;
        let own_root = navigation.root_path().as_deref()
            == Some(oxabl_index::search::normalize_lexically(self.request.path).as_path());
        if own_root {
            return !base.fragment;
        }
        let text = navigation.expanded.text.as_bytes();
        mapped
            .ids
            .iter()
            .flat_map(|id| navigation.expanded.expanded_offsets(*id, 0))
            .all(|start| {
                let before = &text[..(start as usize).min(text.len())];
                let end = before
                    .iter()
                    .rposition(|b| !b.is_ascii_whitespace())
                    .map(|at| before[at]);
                matches!(end, None | Some(b'.' | b':'))
            })
    }

    /// Whether the include reference before the window ended a statement in
    /// the expanded text. The last code byte before the window is a `.` or a
    /// `:`, or the window starts the expansion. Comments and whitespace are
    /// skipped, and a string is one code token, so a period or colon inside
    /// one is not read as a statement end. Without a base the expansion is
    /// not known.
    fn include_ends_statement(&self) -> bool {
        let Some((base, mapped)) = self.based() else {
            return false;
        };
        if mapped.window_places.is_empty() {
            return false;
        }
        let text = base.navigation.expanded.text.as_bytes();
        mapped.window_places.iter().all(|start| {
            matches!(
                last_code_byte(text, *start as usize),
                None | Some(b'.' | b':')
            )
        })
    }

    /// The base and the cursor in it: both are needed by every collector
    /// that reads names or scopes.
    fn based(&self) -> Option<(&CompletionBase<'_, '_, '_>, &Mapped)> {
        Some((self.base?, self.mapped?))
    }

    /// Whether the list misses items whatever the collector: a stale base, an
    /// include analysed alone, or a parse error before the window.
    fn base_incomplete(&self) -> bool {
        let Some((base, mapped)) = self.based() else {
            return true;
        };
        mapped.stale
            || base.stale
            || base.fragment
            || base.navigation.model.recovered.is_some_and(|recovered| {
                mapped
                    .window_places
                    .first()
                    .is_none_or(|window| recovered.start < *window)
            })
    }

    /// The statement start: the statement keywords of the place, and the
    /// snippets.
    fn statement_start(&self) -> Option<(Vec<Candidate>, bool)> {
        let place = self.place()?;
        let (names, incomplete) = self.names(Wanted::StatementStart)?;
        let mut items: Vec<Candidate> = keywords::statement_keywords(place)
            .iter()
            .map(|keyword| Candidate::keyword(keyword, self.case))
            .collect();
        // A word that is both a statement and a name in scope (`THIS-OBJECT`)
        // is one item.
        let words: std::collections::HashSet<String> = items
            .iter()
            .map(|item| item.label.to_ascii_lowercase())
            .collect();
        items.extend(names.into_iter().filter(|item| {
            item.kind != ItemKind::Keyword || !words.contains(&item.label.to_ascii_lowercase())
        }));
        if self.request.snippets {
            items.extend(
                snippets::SNIPPETS
                    .iter()
                    .filter(|snippet| snippet.place.allows(place))
                    .map(|snippet| Candidate {
                        label: snippet.prefix.to_string(),
                        kind: ItemKind::Snippet,
                        detail: Some(snippet.description.to_string()),
                        insert: self.table_choice(snippet, self.case.render_snippet(snippet.body)),
                        snippet: true,
                        data: ItemData::None,
                        fit: fit::OTHER,
                        nearness: nearness::KEYWORD,
                    }),
            );
        }
        Some((items, incomplete))
    }

    /// The words after `DEFINE` and `modifiers`.
    fn define_keywords(&self, modifiers: &[Kind]) -> Option<(Vec<Candidate>, bool)> {
        let place = self.place()?;
        let items = keywords::define_keywords(place, modifiers)?
            .iter()
            .map(|keyword| Candidate::keyword(keyword, self.case))
            .collect();
        Some((items, self.base_incomplete()))
    }

    /// The scope at the cursor in the base.
    fn scope(&self) -> Option<ScopeId> {
        let (base, mapped) = self.based()?;
        Some(base::scope_at(base, *mapped.places.first()?))
    }

    /// Where the statement at the cursor starts, from the scope that holds
    /// it. `None` after the type of a class file, at its file scope.
    fn place(&self) -> Option<Place> {
        let place = self.scope_place()?;
        // The branch of `IF ... THEN` or `CASE ... WHEN ... THEN` is not a
        // statement of the file scope.
        Some(
            if self.found.after_branch && place == Place::ProcedureFile {
                Place::Routine
            } else {
                place
            },
        )
    }

    fn scope_place(&self) -> Option<Place> {
        let (base, _) = self.based()?;
        let tree = &base.navigation.model.semantic.scope_tree;
        let scope = self.scope()?;
        let kind = tree.get(scope).kind();
        // A block is a statement of the routine that holds it.
        let routine = tree
            .ancestors(scope)
            .map(|id| tree.get(id).kind())
            .find(|kind| !kind.is_var_transparent() && *kind != ScopeKind::Trigger);
        Some(match kind {
            ScopeKind::File => {
                if !is_class_file(self.request.path) {
                    Place::ProcedureFile
                } else {
                    match self.class_header_kind() {
                        None => Place::ClassHeader,
                        Some(Kind::KwEnum) => Place::EnumBody,
                        Some(_) => return None,
                    }
                }
            }
            ScopeKind::Class => Place::ClassBody,
            ScopeKind::Interface => Place::InterfaceBody,
            _ => match routine {
                Some(ScopeKind::Function) => Place::Function,
                Some(
                    ScopeKind::Method
                    | ScopeKind::Constructor
                    | ScopeKind::Destructor
                    | ScopeKind::PropertyGet
                    | ScopeKind::PropertySet
                    | ScopeKind::Class,
                ) => Place::Member,
                _ => Place::Routine,
            },
        })
    }

    /// The keyword of the `CLASS`, `INTERFACE` or `ENUM` statement before the
    /// window, in the current text.
    fn class_header_kind(&self) -> Option<Kind> {
        let mut previous = None;
        for token in self.tokens.iter_to(self.found.before) {
            if token.kind == Kind::Comment {
                continue;
            }
            if matches!(token.kind, Kind::Class | Kind::Interface | Kind::KwEnum)
                && previous.is_none_or(|kind| kind == Kind::Period)
            {
                return Some(token.kind);
            }
            previous = Some(token.kind);
        }
        None
    }

    /// The items that match the word, ranked and cut at [`LIMIT`].
    fn finish(
        &self,
        candidates: Vec<Candidate>,
        incomplete: bool,
        word: &str,
        cursor: u32,
    ) -> CompletionList {
        let mut ranked: Vec<(String, Candidate)> = candidates
            .into_iter()
            .filter_map(|candidate| {
                let quality = match candidate.kind {
                    // A path matches on its last part.
                    ItemKind::File | ItemKind::Folder => {
                        let typed = word.rfind(['/', '\\']).map_or(word, |at| &word[at + 1..]);
                        rank::quality(typed, last_part(&candidate.label))?
                    }
                    // A field that a statement qualifies ranks by its own name,
                    // not by the name of its record.
                    ItemKind::Field => candidate
                        .label
                        .rsplit_once('.')
                        .and_then(|(_, field)| rank::quality(word, field))
                        .or_else(|| rank::quality(word, &candidate.label))?,
                    // Every member of a receiver comes: the client filters them,
                    // and those that match the word come first.
                    _ if self.found.context == Context::Members => {
                        rank::quality(word, &candidate.label).unwrap_or(Quality::Unmatched)
                    }
                    _ => rank::quality(word, &candidate.label)?,
                };
                let quality = if word.is_empty() {
                    Quality::Other
                } else {
                    quality
                };
                let sort =
                    rank::sort_text(candidate.fit, quality, candidate.nearness, &candidate.label);
                Some((sort, candidate))
            })
            .collect();
        ranked.sort_by(|a, b| a.0.cmp(&b.0).then_with(|| a.1.label.cmp(&b.1.label)));
        let cut = ranked.len() > LIMIT;
        ranked.truncate(LIMIT);
        CompletionList {
            incomplete: incomplete || cut,
            // The fill reads one declaration for each item, so it runs on the
            // items that the cut keeps.
            items: ranked
                .into_iter()
                .map(|(sort_text, candidate)| {
                    let class = class_data(candidate.kind, candidate.detail.as_deref());
                    let (data, insert, additional_edits) = match candidate.data {
                        ItemData::Using(edit) => (class, candidate.insert, vec![*edit]),
                        ItemData::None => (class, candidate.insert, Vec::new()),
                        ItemData::Spelled { table, symbol } => {
                            let id = oxabl_schema::TableId::new(table);
                            let insert = self.speller().write(self.schema(), id).to_string();
                            let data = symbol.map_or(ItemData::Table(table), ItemData::Symbol);
                            (data, insert, Vec::new())
                        }
                        data => (data, candidate.insert, Vec::new()),
                    };
                    let mut item = CompletionItem {
                        label: candidate.label,
                        kind: candidate.kind,
                        detail: candidate.detail,
                        sort_text,
                        insert,
                        snippet: candidate.snippet,
                        data,
                        action: ItemAction::None,
                        additional_edits,
                    };
                    self.fill(&mut item);
                    item
                })
                .collect(),
            word_start: self.found.word_start,
            word_end: self.found.word_end,
            cursor,
        }
    }
}

/// The data of an item of a class, whose detail is the full name of it.
fn class_data(kind: ItemKind, detail: Option<&str>) -> ItemData {
    let named = matches!(kind, ItemKind::Class | ItemKind::Interface | ItemKind::Enum);
    match detail.filter(|name| named && !name.contains(' ')) {
        Some(name) => ItemData::Class(name.into()),
        None => ItemData::None,
    }
}

/// The last code byte before `end`: whitespace and comments are skipped. A
/// string is one code token, so a `.` or `:` inside it is not read as a
/// statement end.
fn last_code_byte(bytes: &[u8], end: usize) -> Option<u8> {
    let end = end.min(bytes.len());
    let mut last = None;
    let mut i = 0;
    while i < end {
        match bytes[i] {
            b'/' if bytes.get(i + 1) == Some(&b'*') => {
                i = skip_block_comment(bytes, i, end);
            }
            b'/' if bytes.get(i + 1) == Some(&b'/') => {
                i += 2;
                while i < end && bytes[i] != b'\n' {
                    i += 1;
                }
            }
            b'"' | b'\'' => {
                i = skip_string(bytes, i, end);
                last = Some(b'"');
            }
            b'~' => i += 1,
            byte if byte.is_ascii_whitespace() => i += 1,
            byte => {
                last = Some(byte);
                i += 1;
            }
        }
    }
    last
}

/// The end of the block comment that starts at `start`, nested comments
/// included. An unclosed comment ends at `end`.
fn skip_block_comment(bytes: &[u8], start: usize, end: usize) -> usize {
    let mut depth = 1usize;
    let mut i = start + 2;
    while i < end {
        if bytes[i] == b'/' && bytes.get(i + 1) == Some(&b'*') {
            depth += 1;
            i += 2;
        } else if bytes[i] == b'*' && bytes.get(i + 1) == Some(&b'/') {
            depth -= 1;
            i += 2;
            if depth == 0 {
                break;
            }
        } else {
            i += 1;
        }
    }
    i
}

/// The end of the string that starts at `start`, with its translation or
/// width suffix. The escape rules are the lexer's: `~` escapes the next
/// character, a doubled quote is one quote, and a backslash escapes a quote
/// in the legacy cases the lexer accepts.
fn skip_string(bytes: &[u8], start: usize, end: usize) -> usize {
    let quote = bytes[start];
    let mut i = start + 1;
    let mut prev_was_backslash = false;
    while i < end {
        match bytes[i] {
            b'~' => {
                i = (i + 2).min(end);
                prev_was_backslash = false;
            }
            b'\\' => {
                let next = bytes.get(i + 1).copied();
                let is_quote = matches!(next, Some(b'"' | b'\''));
                if !prev_was_backslash && is_quote && quote_is_escape_lookalike(bytes, i + 1) {
                    i += 2;
                    prev_was_backslash = false;
                } else {
                    prev_was_backslash = true;
                    i += 1;
                }
            }
            byte if byte == quote => {
                if bytes.get(i + 1) == Some(&quote) {
                    i += 2;
                    prev_was_backslash = false;
                    continue;
                }
                if bytes.get(i + 1) == Some(&b'~') && bytes.get(i + 2) == Some(&quote) {
                    i += 3;
                    prev_was_backslash = false;
                    continue;
                }
                i += 1;
                if bytes.get(i) == Some(&b':') {
                    match bytes.get(i + 1).copied() {
                        Some(b) if b.is_ascii_alphabetic() || b.is_ascii_digit() => {
                            i += 2;
                            while bytes.get(i).is_some_and(u8::is_ascii_digit) {
                                i += 1;
                            }
                        }
                        _ => {}
                    }
                }
                return i;
            }
            _ => {
                prev_was_backslash = false;
                i += 1;
            }
        }
    }
    i
}

/// Whether the quote at `at` is a legacy backslash-escaped quote and not the
/// end of the string: the lexer treats it as escaped unless a terminator
/// follows it.
fn quote_is_escape_lookalike(bytes: &[u8], at: usize) -> bool {
    !matches!(
        bytes.get(at + 1),
        None | Some(b')' | b',' | b'.' | b'+' | b';' | b':' | b'=' | b' ' | b'\t' | b'\r' | b'\n')
    )
}

/// The last part of a path: after its last `/` or `\`, without a `/` at its
/// end.
fn last_part(path: &str) -> &str {
    let path = path.strip_suffix(['/', '\\']).unwrap_or(path);
    path.rfind(['/', '\\']).map_or(path, |at| &path[at + 1..])
}

fn is_include(path: &Path) -> bool {
    oxabl_workspace::is_include_fragment(path)
}

fn is_class_file(path: &Path) -> bool {
    path.extension()
        .is_some_and(|ext| ext.eq_ignore_ascii_case("cls"))
}

#[cfg(test)]
mod tests {
    use super::last_code_byte;
    use oxabl_lexer::Kind;

    /// Whether the lexer sees the text before the end as a statement end:
    /// the last token that is not a comment is a `.` or `:`, or there is none.
    fn lexes_to_boundary(text: &str) -> bool {
        let bytes = text.as_bytes();
        let mut last = None;
        for token in oxabl_lexer::Lexer::new(text) {
            match token.kind {
                Kind::Eof | Kind::Comment => {}
                Kind::StringLiteral => last = Some(b'"'),
                Kind::Invalid => {
                    let raw = &bytes[token.start as usize..token.end as usize];
                    if !raw.starts_with(b"/*") {
                        last = Some(b'"');
                    }
                }
                _ => last = Some(bytes[token.end as usize - 1]),
            }
        }
        matches!(last, None | Some(b'.' | b':'))
    }

    #[test]
    fn the_last_code_byte_agrees_with_the_lexer() {
        let alphabet = b"a .:/-*\"'\n";
        let mut text = Vec::new();
        for len in 0..=4usize {
            let count = alphabet.len().pow(len as u32);
            for mut n in 0..count {
                text.clear();
                for _ in 0..len {
                    text.push(alphabet[n % alphabet.len()]);
                    n /= alphabet.len();
                }
                let text = std::str::from_utf8(&text).expect("ASCII");
                let scanned = matches!(
                    last_code_byte(text.as_bytes(), text.len()),
                    None | Some(b'.' | b':')
                );
                assert_eq!(scanned, lexes_to_boundary(text), "{text:?}");
            }
        }
    }

    #[test]
    fn the_last_code_byte_skips_whitespace_comments_and_strings() {
        let cases: &[(&str, Option<u8>)] = &[
            ("", None),
            (" \n\t", None),
            (".", Some(b'.')),
            ("~", None),
            ("~.", Some(b'.')),
            ("~/*", None),
            ("/* comment */ .", Some(b'.')),
            ("// comment\n:", Some(b':')),
            ("/* outer /* inner */ still outer */ .", Some(b'.')),
            ("/* unclosed .", None),
            ("\"a.b\" .", Some(b'.')),
            ("\"a.b\"", Some(b'"')),
            ("\"a.b.", Some(b'"')),
            ("\"a\":U", Some(b'"')),
            ("\"a\":10 .", Some(b'.')),
            ("'a''b'.", Some(b'.')),
            ("x = \"a~\"b\".", Some(b'.')),
            ("x = \"a~\"b.\"", Some(b'"')),
        ];
        for (text, want) in cases {
            assert_eq!(
                last_code_byte(text.as_bytes(), text.len()),
                *want,
                "{text:?}"
            );
        }
    }
}
