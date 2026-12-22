//! `.df` documents: the text of a schema file open in the editor. See
//! `docs/design/df-documents.md`.
//!
//! A `.df` document is **not** an open buffer, as a read-only document is not
//! (`read_only.rs`): it has no salsa input, no overlay entry and no workspace
//! pass, so the analysis of ABL code keeps reading the schema from disk until
//! the file is saved. The text lives here. Its diagnostics are the findings of
//! `oxabl_pipeline::schema_lint::lint_df_text_cached` over that text, computed on a
//! worker thread after the same debounce as a buffer. Its outline, folds,
//! hover, completions, semantic tokens and references come from
//! `oxabl_pipeline::schema_document`; its references and its reference lenses
//! are in `df_references.rs` and `df_lens.rs`. Every other `textDocument/*`
//! request about it gets `null`, so a `.df` is never read as ABL.
//!
//! Nothing here runs a parse or a lint on the main loop. The lint and the parse of
//! a document are jobs on worker threads (`df_jobs.rs`: one job of a kind for each
//! document, two of a kind at once, the newest first). A request that needs the
//! parse answers from the last parsed version of the document, or waits for a
//! parse when the document has no model (the first parse, or one that the bound of
//! kept models dropped).
//!
//! A document is a `.df` document when the path of its URI ends in `.df` in any
//! case, or when its `didOpen` says the language is `df`.

use std::collections::{HashMap, HashSet, VecDeque};
use std::ops::Deref;
use std::path::PathBuf;
use std::sync::Arc;

use crossbeam_channel::{Receiver, Sender};
use lsp_server::{Request, RequestId, Response};
use lsp_types::notification::Notification;
use lsp_types::{PositionEncodingKind, Uri};
use oxabl_analyze::{CollectedDiagnostic, CollectedDiagnostics, DiagnosticSource};
use oxabl_pipeline::PipelineConfig;
use oxabl_pipeline::schema_document::{
    DfCompletionKind, DfFormat, DfSymbol, DfSymbolKind, DfTree, SchemaObject,
    add_document_usage_lines, completion, folding, format_df, hover, object_at, outline, parse,
    tokens,
};
use oxabl_pipeline::schema_lint::{DfLint, FoldCache, LintAids, SchemaUses, lint_df_text_with};
use oxabl_pipeline::usage::UsageUses;
use oxabl_workspace::FileSystem;
use ropey::Rope;
use serde_json::{Value, json};

use crate::debounce::Debouncer;
use crate::df_jobs::Jobs;
use crate::diagnostics::to_lsp_diagnostics;
use crate::document::{Document, DocumentStore};
use crate::position::{byte_to_position, position_to_byte};
use crate::{Server, uri_to_path};

/// The most `.df` documents one client has open at once. The one opened or
/// edited the longest time ago stops being served.
pub(crate) const MAX_DOCUMENTS: usize = 256;

/// The most lints that run at the same time, for all documents.
const MAX_LINTS: usize = 2;

/// The most parses that run at the same time, for all documents.
const MAX_PARSES: usize = 2;

/// The most requests that wait for the first parse of a document. A request over
/// the bound gets `null`.
const MAX_PARKED: usize = 256;

/// The site of the test markers of a lint worker: `OXABL-TEST-HOLD:lsp.df-lint@<ms>`
/// holds it, `OXABL-TEST-PANIC:lsp.df-lint` makes it panic, and
/// `OXABL-TEST-COUNT:lsp.df-lint` makes a test build log
/// `oxabl-test: df lint started <uri> version <n>` when it starts and
/// `oxabl-test: df lint done <uri> version <n> folded <k> files` when it ends. The
/// marker is in the text of the document.
const LINT_SITE: &str = "lsp.df-lint";

/// The site of the test markers of a parse worker: `OXABL-TEST-HOLD:lsp.df-parse@<ms>`
/// holds it, `OXABL-TEST-PANIC:lsp.df-parse` makes it panic, and
/// `OXABL-TEST-COUNT:lsp.df-parse` makes a test build log
/// `oxabl-test: df parse held <uri>` when the hold begins,
/// `oxabl-test: df parse made <uri> version <n>` when the tree is read and
/// `oxabl-test: df outline built on thread <name>`, `df folds built on thread <name>`
/// and `df tokens built on thread <name>` when each of these is made, and `df answer
/// built on thread <name>` when a request about a model is answered.
const PARSE_SITE: &str = "lsp.df-parse";

/// The site of the test marker `OXABL-TEST-PANIC:lsp.df-worker`: it makes a lint
/// or a parse worker panic where `catch_panic` does not reach, at its start. The
/// markers `OXABL-TEST-PANIC:lsp.df-lint` and `OXABL-TEST-PANIC:lsp.df-parse` panic
/// inside it.
const WORKER_SITE: &str = "lsp.df-worker";

/// The most documents that keep their parse model. A model holds the tree, the
/// tokens and the text of a document, about 30 times its size. A request for a
/// document with no model waits for a new parse.
const MAX_MODELS: usize = 8;

/// The most documents that keep their last analysis. An analysis holds the
/// schema that the files before the document fold into, which can be large.
const MAX_ANALYSES: usize = 8;

/// The `experimental` server capability: `base` (the read-only document
/// capability, which can be `null`), `dfDocuments` and `schemaUsage`. A client sends a `.df`
/// document only to a server that says it takes it: an older server would take
/// the text for ABL.
pub(crate) fn capability(base: Value) -> Value {
    let mut experimental = match base {
        Value::Object(map) => map,
        _ => serde_json::Map::new(),
    };
    experimental.insert("dfDocuments".to_string(), Value::Bool(true));
    // The usage requests (`oxabl/tableUsage`, `oxabl/fieldUsage`,
    // `oxabl/indexUsage`) of this server.
    experimental.insert("schemaUsage".to_string(), Value::Bool(true));
    Value::Object(experimental)
}

/// Whether the path of `uri`, without its query and fragment, ends in `.df`, in
/// any case.
pub(crate) fn is_df_uri(uri: &Uri) -> bool {
    let text = uri.as_str();
    let path = text.split(['?', '#']).next().unwrap_or(text);
    path.len() >= 3
        && path
            .get(path.len() - 3..)
            .is_some_and(|tail| tail.eq_ignore_ascii_case(".df"))
}

/// What one parse of a document made: the tree, and the answers that need only
/// the tree, in the form and the position encoding of the session. The outline and
/// the folds are the answers themselves, and the bound of the outline and the
/// limit of the client keep them small. The tokens of a full request are encoded
/// too, so a request renders nothing for them but the `data`. A `range` request is
/// small, so it filters `tokens` and encodes the few that are left with `rope`,
/// the text that was parsed.
pub(crate) struct DfModel {
    version: i32,
    rope: Rope,
    tree: DfTree,
    /// The `documentSymbol` result.
    symbols: Arc<Value>,
    /// The `foldingRange` result, cut at the limit of the client.
    folds: Arc<Value>,
    tokens: Vec<oxabl_pipeline::SemanticToken>,
    /// The encoded `data` of the full tokens.
    token_data: Vec<lsp_types::SemanticToken>,
}

/// The tree of a document at its current version: its own parse, or the tree of
/// an analysis of the same version.
pub(crate) enum CurrentTree {
    Model(Arc<DfModel>),
    Lint(Arc<DfLint>),
}

impl Deref for CurrentTree {
    type Target = DfTree;

    fn deref(&self) -> &DfTree {
        match self {
            CurrentTree::Model(model) => &model.tree,
            CurrentTree::Lint(lint) => &lint.tree,
        }
    }
}

/// What a worker found for one version of a document. `lint` is `None` when
/// the lint panicked.
pub(crate) struct DfResult {
    uri: Uri,
    version: i32,
    generation: u64,
    lint: Option<Arc<DfLint>>,
}

/// What a parse worker made for one version of a document. `model` is `None`
/// when the parse panicked.
pub(crate) struct DfParsed {
    uri: Uri,
    generation: u64,
    model: Option<Arc<DfModel>>,
}

/// Sends what a worker made when it drops, also when the worker panics where
/// `catch_panic` does not reach: a result that never arrives would keep the place
/// of the job in its table for good, and after two such workers no job of that
/// kind would run again. It holds the result of a worker that failed until the
/// worker gives the real one.
struct Delivery {
    tx: Sender<DfEvent>,
    event: Option<DfEvent>,
}

impl Delivery {
    fn new(tx: Sender<DfEvent>, failed: DfEvent) -> Self {
        Delivery {
            tx,
            event: Some(failed),
        }
    }

    /// Replace the result of a failed worker with the real one. It is sent when
    /// the guard drops.
    fn set(&mut self, event: DfEvent) {
        self.event = Some(event);
    }
}

impl Drop for Delivery {
    fn drop(&mut self) {
        if let Some(event) = self.event.take() {
            // A send to a server that has gone fails, and nothing is left to do.
            self.tx.send(event).ok();
        }
    }
}

/// What a worker sends back to the main loop.
pub(crate) enum DfEvent {
    Lint(DfResult),
    Parsed(DfParsed),
    /// The index of a newer workspace pass is built: the lenses of the `.df`
    /// documents are asked again.
    RefreshLenses,
}

/// The `.df` documents of one client.
pub(crate) struct DfDocuments {
    /// When each document is linted again: after the debounce window of an edit.
    pub(crate) debouncer: Debouncer,
    texts: DocumentStore,
    /// The documents whose URI does not end in `.df` and that were opened with
    /// the language `df`.
    by_language: HashSet<Uri>,
    /// The open documents, the one opened or edited the longest time ago first.
    order: VecDeque<Uri>,
    /// The number of the last `didOpen` of each document. A result of a worker
    /// that read an earlier open of the same URI is dropped.
    generations: HashMap<Uri, u64>,
    opens: u64,
    /// The last parse of a document, for the version it read. At most
    /// [`MAX_MODELS`].
    models: HashMap<Uri, Arc<DfModel>>,
    /// The documents that have a model, the one that a request or a parse used
    /// the longest time ago first.
    model_use: VecDeque<Uri>,
    /// The last analysis of a document, for its version, newest last.
    analyses: VecDeque<(Uri, i32, Arc<DfLint>)>,
    lints: Jobs,
    parses: Jobs,
    /// The folds of the configured files before a document, which a lint reuses.
    folds: Arc<FoldCache>,
    /// The requests that wait for the first parse of their document.
    parked: Vec<(Uri, Request)>,
    /// The documents that were given the tokens of an older parse.
    stale_tokens: HashSet<Uri>,
    /// The queue of the thread that makes the answers from a model, started
    /// with the first request that needs it.
    answers: Option<Sender<AnswerJob>>,
    events_tx: Sender<DfEvent>,
    events_rx: Receiver<DfEvent>,
    /// The thread that gives the lenses of these documents their titles.
    pub(crate) lens: crate::df_lens::Lens,
}

impl DfDocuments {
    pub(crate) fn new(debounce_window: std::time::Duration) -> Self {
        let (events_tx, events_rx) = crossbeam_channel::unbounded();
        DfDocuments {
            debouncer: Debouncer::new(debounce_window),
            texts: DocumentStore::default(),
            by_language: HashSet::new(),
            order: VecDeque::new(),
            generations: HashMap::new(),
            opens: 0,
            models: HashMap::new(),
            model_use: VecDeque::new(),
            analyses: VecDeque::new(),
            lints: Jobs::new(MAX_LINTS),
            parses: Jobs::new(MAX_PARSES),
            folds: Arc::new(FoldCache::new()),
            parked: Vec::new(),
            stale_tokens: HashSet::new(),
            answers: None,
            events_tx,
            events_rx,
            lens: crate::df_lens::Lens::default(),
        }
    }

    /// Where the workers send their results: the queue of [`DfDocuments::events`].
    pub(crate) fn events_sender(&self) -> Sender<DfEvent> {
        self.events_tx.clone()
    }

    /// Where the workers' results arrive.
    pub(crate) fn events(&self) -> Receiver<DfEvent> {
        self.events_rx.clone()
    }

    /// Whether `uri` is a `.df` document, open or not.
    pub(crate) fn knows(&self, uri: &Uri) -> bool {
        is_df_uri(uri) || self.by_language.contains(uri)
    }

    /// Keep the text of a document. Gives the documents that stopped being
    /// served for the bound.
    pub(crate) fn open(
        &mut self,
        uri: Uri,
        version: i32,
        text: &str,
        language_id: &str,
    ) -> Vec<Uri> {
        if language_id == "df" && !is_df_uri(&uri) {
            self.by_language.insert(uri.clone());
        }
        self.forget_derived(&uri);
        self.opens += 1;
        self.generations.insert(uri.clone(), self.opens);
        self.order.retain(|open| *open != uri);
        self.order.push_back(uri.clone());
        self.texts.open(uri, version, text);
        let mut dropped = Vec::new();
        while self.order.len() > MAX_DOCUMENTS {
            let Some(oldest) = self.order.pop_front() else {
                break;
            };
            self.forget_document(&oldest);
            dropped.push(oldest);
        }
        assert!(self.texts.len() <= MAX_DOCUMENTS);
        dropped
    }

    /// Apply a `didChange`. `false` when the document is not open.
    pub(crate) fn change(
        &mut self,
        uri: &Uri,
        version: i32,
        changes: &[lsp_types::TextDocumentContentChangeEvent],
        encoding: &PositionEncodingKind,
    ) -> bool {
        if !self.texts.change(uri, version, changes, encoding) {
            return false;
        }
        self.order.retain(|open| open != uri);
        self.order.push_back(uri.clone());
        true
    }

    pub(crate) fn close(&mut self, uri: &Uri) {
        self.order.retain(|open| open != uri);
        self.forget_document(uri);
    }

    /// Drop everything that the server keeps for `uri`, and what waits for it.
    fn forget_document(&mut self, uri: &Uri) {
        self.texts.close(uri);
        self.by_language.remove(uri);
        self.generations.remove(uri);
        self.forget_derived(uri);
        self.lints.forget(uri);
        self.parses.forget(uri);
        self.debouncer.cancel(uri);
    }

    pub(crate) fn document(&self, uri: &Uri) -> Option<&Document> {
        self.texts.get(uri)
    }

    /// The open documents.
    pub(crate) fn open_uris(&self) -> Vec<Uri> {
        self.order.iter().cloned().collect()
    }

    fn forget_derived(&mut self, uri: &Uri) {
        self.models.remove(uri);
        self.model_use.retain(|used| used != uri);
        self.stale_tokens.remove(uri);
        self.analyses.retain(|(kept, _, _)| kept != uri);
    }

    /// Whether a result of `generation` reads the document as it was last
    /// opened.
    fn is_open_as(&self, uri: &Uri, generation: u64) -> bool {
        self.generations.get(uri) == Some(&generation) && self.texts.get(uri).is_some()
    }

    /// The last parse of the document, of any version.
    pub(crate) fn model(&self, uri: &Uri) -> Option<Arc<DfModel>> {
        self.models.get(uri).map(Arc::clone)
    }

    /// The tree of the document at its current version, if a parse or an
    /// analysis of that version is done.
    pub(crate) fn current_tree(&self, uri: &Uri) -> Option<CurrentTree> {
        let version = self.texts.get(uri)?.version;
        if let Some(model) = self.models.get(uri)
            && model.version == version
        {
            return Some(CurrentTree::Model(Arc::clone(model)));
        }
        self.analysis(uri).map(CurrentTree::Lint)
    }

    /// Keep a parse. `false` when the document was opened again or is closed:
    /// nothing is kept. The model that was used the longest time ago goes when
    /// there are more than [`MAX_MODELS`].
    fn store_model(&mut self, uri: &Uri, generation: u64, model: Arc<DfModel>) -> bool {
        if !self.is_open_as(uri, generation) {
            return false;
        }
        self.models.insert(uri.clone(), model);
        self.touch_model(uri);
        while self.model_use.len() > MAX_MODELS {
            let Some(oldest) = self.model_use.pop_front() else {
                break;
            };
            // The mark of `stale_tokens` stays: the client may hold tokens of an
            // older text, and the parse that is on its way refreshes them.
            self.models.remove(&oldest);
        }
        assert!(self.models.len() <= MAX_MODELS);
        assert_eq!(self.models.len(), self.model_use.len());
        true
    }

    /// Mark the model of `uri`, if it has one, as the one used last.
    fn touch_model(&mut self, uri: &Uri) {
        if self.models.contains_key(uri) {
            self.model_use.retain(|used| used != uri);
            self.model_use.push_back(uri.clone());
        }
    }

    /// The analysis of the document at its current version, if the worker has
    /// finished it.
    pub(crate) fn analysis(&self, uri: &Uri) -> Option<Arc<DfLint>> {
        let version = self.texts.get(uri)?.version;
        self.analyses
            .iter()
            .find(|(kept, at, _)| kept == uri && *at == version)
            .map(|(_, _, lint)| Arc::clone(lint))
    }

    /// Keep the analysis of `version`. `false` when the document has another
    /// version now, was opened again, or is closed: nothing is kept.
    fn store_analysis(
        &mut self,
        uri: &Uri,
        version: i32,
        generation: u64,
        lint: Arc<DfLint>,
    ) -> bool {
        if !self.is_open_as(uri, generation)
            || self.texts.get(uri).map(|doc| doc.version) != Some(version)
        {
            return false;
        }
        self.analyses.retain(|(kept, _, _)| kept != uri);
        self.analyses.push_back((uri.clone(), version, lint));
        while self.analyses.len() > MAX_ANALYSES {
            self.analyses.pop_front();
        }
        true
    }
}

/// What the lint of a document reads.
struct LintInputs {
    /// The session that the uses of the workspace are read from.
    usage: oxabl_daemon::relations::UsageSource,
    pipeline: Arc<PipelineConfig>,
    fs: Arc<dyn FileSystem>,
    path: PathBuf,
    rope: Rope,
    folds: Arc<FoldCache>,
}

/// An answer from a model that the answer thread makes: it copies a large
/// value or encodes the tokens, which the loop that serves every request of the
/// session must not do.
pub(crate) enum Work {
    /// The `documentSymbol` result.
    Symbols(Arc<Value>),
    /// The `foldingRange` result.
    Folds(Arc<Value>),
    /// The `formatting` result: one edit of the whole text, none when the text
    /// stays as it is.
    Format {
        rope: Rope,
        encoding: PositionEncodingKind,
    },
    /// The `semanticTokens` result: the encoded full `data`, or the tokens of
    /// `range`.
    Tokens {
        model: Arc<DfModel>,
        enabled: bool,
        range: Option<(u32, u32)>,
        encoding: PositionEncodingKind,
    },
}

impl Work {
    fn value(self) -> Value {
        match self {
            Work::Symbols(value) | Work::Folds(value) => value.as_ref().clone(),
            Work::Format { rope, encoding } => format_value(&rope, &encoding),
            Work::Tokens {
                model,
                enabled,
                range,
                encoding,
            } => tokens_value(&model, enabled, range, &encoding),
        }
    }
}

/// One request for the answer thread.
struct AnswerJob {
    id: RequestId,
    work: Work,
    /// A test build logs the thread that makes the answer.
    counted: bool,
}

impl AnswerJob {
    /// The response, made on the thread that calls this.
    fn response(self) -> Response {
        let AnswerJob { id, work, counted } = self;
        match oxabl_common::catch_panic(|| work.value()) {
            Ok(value) => {
                note_built(counted, "answer");
                ok_response(id, value)
            }
            Err(_) => Response::new_err(
                id,
                lsp_server::ErrorCode::InternalError as i32,
                "oxabl-lsp: the answer about a .df document failed".to_string(),
            ),
        }
    }
}

/// What the loop got for a request: the answer, or the work that makes it.
pub(crate) enum DfAnswer {
    Value(Value),
    /// The work, and whether a test build logs the thread that does it.
    Work(Work, bool),
    /// A worker thread answers the request.
    Deferred,
}

/// What the server does with a request.
pub(crate) enum DfReply {
    /// The request is not about a `.df` document.
    Other,
    Answer(Response),
    /// The answer thread makes the answer and sends it.
    Deferred,
    /// The document has no parse yet. The request is answered when the parse
    /// arrives.
    Parked,
}

impl Server<'_> {
    /// The answer for a request about a `.df` document, or [`DfReply::Other`]
    /// when the request is about anything else. A request that a `.df` document
    /// does not serve gets `null`, as does one about a document that is not open.
    pub(crate) fn df_document_request(&mut self, req: &Request) -> DfReply {
        if !req.method.starts_with("textDocument/") {
            return DfReply::Other;
        }
        let Some(uri) = uri_of(&req.params) else {
            return DfReply::Other;
        };
        if !self.df.knows(&uri) || self.read_only.contains(&uri) {
            return DfReply::Other;
        }
        let answer = match req.method.as_str() {
            "textDocument/references" => self.df_references(req, &uri),
            "textDocument/codeLens" => self.df_code_lens(req, &uri),
            "textDocument/prepareRename" => self.df_prepare_rename(req, &uri),
            "textDocument/rename" => self.df_rename(req, &uri),
            _ => self.df_value(req, &uri),
        };
        match answer {
            Some(DfAnswer::Value(value)) => DfReply::Answer(ok_response(req.id.clone(), value)),
            Some(DfAnswer::Work(work, counted)) => self.defer(req.id.clone(), work, counted),
            Some(DfAnswer::Deferred) => DfReply::Deferred,
            None if self.df.parked.len() < MAX_PARKED => {
                self.df.parked.push((uri, req.clone()));
                DfReply::Parked
            }
            None => DfReply::Answer(ok_response(req.id.clone(), Value::Null)),
        }
    }

    /// Hand `work` to the answer thread. When the thread cannot start or has
    /// stopped, the loop makes the answer itself: a slow answer is better than none.
    fn defer(&mut self, id: RequestId, work: Work, counted: bool) -> DfReply {
        let job = AnswerJob { id, work, counted };
        let queue = match self.df.answers.take() {
            Some(queue) => Some(queue),
            None => spawn_answers(self.connection.sender.clone()),
        };
        let Some(queue) = queue else {
            return DfReply::Answer(job.response());
        };
        match queue.send(job) {
            Ok(()) => {
                self.df.answers = Some(queue);
                DfReply::Deferred
            }
            Err(failed) => DfReply::Answer(failed.into_inner().response()),
        }
    }

    /// The result of `req` about `uri`, or `None` when it must wait for the first
    /// parse of the document.
    fn df_value(&mut self, req: &Request, uri: &Uri) -> Option<DfAnswer> {
        let served = matches!(
            req.method.as_str(),
            "textDocument/documentSymbol"
                | "textDocument/foldingRange"
                | "textDocument/hover"
                | "textDocument/completion"
                | "textDocument/formatting"
                | "textDocument/semanticTokens/full"
                | "textDocument/semanticTokens/full/delta"
                | "textDocument/semanticTokens/range"
        );
        let Some(document) = self.df.document(uri) else {
            return Some(DfAnswer::Value(Value::Null));
        };
        if !served {
            return Some(DfAnswer::Value(Value::Null));
        }
        let (rope, version) = (document.rope.clone(), document.version);
        self.df.touch_model(uri);
        match req.method.as_str() {
            "textDocument/hover" => Some(DfAnswer::Value(self.df_hover(uri, &rope, &req.params))),
            "textDocument/completion" => match self.df.current_tree(uri) {
                Some(tree) => Some(DfAnswer::Value(self.df_completion(
                    &tree,
                    &rope,
                    &req.params,
                ))),
                None => self.null_or_wait(uri),
            },
            // The text that is formatted is the text of the version the editor
            // holds, so a parse of an older version is no ground for an edit.
            "textDocument/formatting" => match self.tree_for_request(uri) {
                Ok(_) => Some(DfAnswer::Work(
                    Work::Format {
                        rope,
                        encoding: self.encoding.clone(),
                    },
                    false,
                )),
                Err(reply) => reply,
            },
            _ => {
                // The answers read the last parse, also when the text has moved on
                // since: the parse of the new text is on its way.
                let Some(model) = self.df.model(uri) else {
                    return self.null_or_wait(uri);
                };
                if model.version != version && req.method.contains("semanticTokens") {
                    self.df.stale_tokens.insert(uri.clone());
                }
                let counted = oxabl_common::count_requested(PARSE_SITE, model.tree.text());
                Some(DfAnswer::Work(self.df_model_work(req, model), counted))
            }
        }
    }

    /// The tree of the document at its current version, or the reply that stands
    /// in for it: `None` to wait for the parse that is on its way (the request is
    /// answered again when it arrives), `null` when none can come.
    pub(crate) fn tree_for_request(&mut self, uri: &Uri) -> Result<CurrentTree, Option<DfAnswer>> {
        if let Some(tree) = self.df.current_tree(uri) {
            return Ok(tree);
        }
        if self.df.parses.pending(uri) {
            return Err(None);
        }
        Err(self.null_or_wait(uri))
    }

    /// `None` to wait for a parse of a document that has no model: the first
    /// one, or one for a model that the bound dropped (this asks for it when none
    /// is on its way). `null` when the document has a model, or no parse can run.
    fn null_or_wait(&mut self, uri: &Uri) -> Option<DfAnswer> {
        if self.df.model(uri).is_some() {
            return Some(DfAnswer::Value(Value::Null));
        }
        if !self.df.parses.pending(uri) {
            self.request_parse(uri.clone());
        }
        if self.df.parses.pending(uri) {
            None
        } else {
            Some(DfAnswer::Value(Value::Null))
        }
    }

    fn df_model_work(&self, req: &Request, model: Arc<DfModel>) -> Work {
        let tokens = |range| Work::Tokens {
            enabled: self.semantic.enabled(),
            encoding: self.encoding.clone(),
            model: Arc::clone(&model),
            range,
        };
        match req.method.as_str() {
            "textDocument/documentSymbol" => Work::Symbols(Arc::clone(&model.symbols)),
            "textDocument/foldingRange" => Work::Folds(Arc::clone(&model.folds)),
            "textDocument/semanticTokens/range" => {
                tokens(byte_range(&req.params, &model.rope, &self.encoding))
            }
            _ => tokens(None),
        }
    }

    fn df_hover(&self, uri: &Uri, rope: &Rope, params: &Value) -> Value {
        // The schema is the fold that the worker made for this version. Until it
        // is done there is nothing to say, and the client asks again.
        let Some(lint) = self.df.analysis(uri) else {
            return Value::Null;
        };
        let Some(offset) = offset_of(params, rope, &self.encoding) else {
            return Value::Null;
        };
        match hover(&lint.tree, &lint.file.folded, offset) {
            Some(found) => json!({
                "contents": {
                    "kind": "markdown",
                    "value": self.with_usage(found.markdown, uri, object_at(&lint.tree, offset)),
                },
                "range": range_of(rope, found.span.start, found.span.end, &self.encoding),
            }),
            None => Value::Null,
        }
    }

    /// `markdown`, the hover of a table or a field, with how the last workspace
    /// pass uses it. The loop never builds the index of a pass, so a pass whose
    /// index no request built gives no line.
    fn with_usage(&self, mut markdown: String, uri: &Uri, object: Option<SchemaObject>) -> String {
        let Some(latest) = oxabl_daemon::usage::latest_built(&self.host, &self.session_root) else {
            return markdown;
        };
        if !latest.schema().is_multi() {
            oxabl_pipeline::usage::add_usage_line(&mut markdown, latest.index(), latest.schema());
            return markdown;
        }
        // The title of a hover names no database: the document says which.
        let pipeline = self.host.with(|sessions| {
            let config = sessions.get(&self.session_root)?.database().config();
            Some(Arc::clone(&config.pipeline))
        });
        let path = uri_to_path(uri).map(|path| oxabl_daemon::canonical_path(&path));
        if let (Some(pipeline), Some(path), Some(object)) = (pipeline, path, object) {
            add_document_usage_lines(
                &mut markdown,
                (&pipeline, &path, &object),
                latest.index(),
                latest.schema(),
            );
        }
        markdown
    }

    fn df_completion(&self, tree: &DfTree, rope: &Rope, params: &Value) -> Value {
        let Some(offset) = offset_of(params, rope, &self.encoding) else {
            return Value::Null;
        };
        let answer = completion(tree, offset);
        let replace = range_of(
            rope,
            answer.replace.start,
            answer.replace.end,
            &self.encoding,
        );
        let items: Vec<Value> = answer
            .items
            .iter()
            .map(|item| {
                json!({
                    "label": item.label,
                    "kind": completion_kind(item.kind),
                    "textEdit": { "range": replace, "newText": item.label },
                })
            })
            .collect();
        json!({ "isIncomplete": false, "items": items })
    }

    /// Whether `not` is the `didOpen`, `didChange`, `didSave` or `didClose` of a
    /// `.df` document.
    pub(crate) fn is_df_notification(&self, not: &lsp_server::Notification) -> bool {
        use lsp_types::notification::{
            DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, DidSaveTextDocument,
        };
        let Some(uri) = uri_of(&not.params) else {
            return false;
        };
        if self.read_only.contains(&uri) {
            return false;
        }
        match not.method.as_str() {
            DidOpenTextDocument::METHOD => {
                let language = not.params.pointer("/textDocument/languageId");
                is_df_uri(&uri) || language.and_then(Value::as_str) == Some("df")
            }
            DidChangeTextDocument::METHOD
            | DidSaveTextDocument::METHOD
            | DidCloseTextDocument::METHOD => self.df.knows(&uri),
            _ => false,
        }
    }

    /// Apply a `didOpen`, `didChange`, `didSave` or `didClose` of a `.df`
    /// document.
    pub(crate) fn handle_df_notification(&mut self, not: lsp_server::Notification) {
        use lsp_types::notification::{
            DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, DidSaveTextDocument,
        };
        let now = std::time::Instant::now();
        match not.method.as_str() {
            DidOpenTextDocument::METHOD => {
                if let Ok(params) = serde_json::from_value(not.params) {
                    self.df_opened(params, now);
                }
            }
            DidChangeTextDocument::METHOD => {
                if let Ok(params) = serde_json::from_value(not.params) {
                    self.df_changed(params, now);
                }
            }
            DidSaveTextDocument::METHOD => {
                if let Ok(params) =
                    serde_json::from_value::<lsp_types::DidSaveTextDocumentParams>(not.params)
                {
                    self.df_saved(&params.text_document.uri, now);
                }
            }
            DidCloseTextDocument::METHOD => {
                if let Ok(params) =
                    serde_json::from_value::<lsp_types::DidCloseTextDocumentParams>(not.params)
                {
                    let uri = params.text_document.uri;
                    self.df.close(&uri);
                    self.answer_parked_null(&uri);
                    self.publish(uri, Vec::new(), None);
                    self.update_lens_registration();
                }
            }
            _ => {}
        }
    }

    /// A save changes no text, so the lint of the last edit is still the right
    /// one. A client that watches the files tells the server about the file
    /// itself, and that event lints every open document again. Only a client with
    /// no watch gets a lint here.
    fn df_saved(&mut self, uri: &Uri, now: std::time::Instant) {
        if !self.file_watch_counted && self.df.document(uri).is_some() {
            self.df.debouncer.schedule_now(uri.clone(), now);
        }
    }

    fn df_opened(&mut self, params: lsp_types::DidOpenTextDocumentParams, now: std::time::Instant) {
        let doc = params.text_document;
        self.ensure_config(&doc.uri);
        let dropped = self
            .df
            .open(doc.uri.clone(), doc.version, &doc.text, &doc.language_id);
        for uri in dropped {
            self.answer_parked_null(&uri);
            self.publish(uri, Vec::new(), None);
        }
        self.df.debouncer.schedule_now(doc.uri.clone(), now);
        self.request_parse(doc.uri);
        self.update_lens_registration();
    }

    fn df_changed(
        &mut self,
        params: lsp_types::DidChangeTextDocumentParams,
        now: std::time::Instant,
    ) {
        let uri = params.text_document.uri;
        let encoding = self.encoding.clone();
        let applied = self.df.change(
            &uri,
            params.text_document.version,
            &params.content_changes,
            &encoding,
        );
        if applied {
            self.df.debouncer.schedule(uri.clone(), now);
            self.request_parse(uri);
        }
    }

    /// Lint again every open `.df` document: the files before it, or the
    /// configuration, changed.
    pub(crate) fn schedule_df_documents(&mut self, now: std::time::Instant) {
        for uri in self.df.open_uris() {
            self.df.debouncer.schedule(uri, now);
        }
    }

    /// The files of a `.df` event changed on disk: a fold that was made from one
    /// of them is no use any more.
    pub(crate) fn forget_df_folds(&self, changed: &[PathBuf]) {
        self.df.folds.forget(changed);
    }

    /// Ask for a lint of each document whose debounce has run out.
    pub(crate) fn fire_due_df(&mut self) {
        for uri in self.df.debouncer.take_due(std::time::Instant::now()) {
            if self.df.document(&uri).is_none() {
                continue;
            }
            let starts = self.df.lints.request(uri);
            self.run_lints(starts);
        }
    }

    /// Start the lints that the job table named. A lint that cannot start frees
    /// its place at once.
    fn run_lints(&mut self, mut starts: Vec<Uri>) {
        while let Some(uri) = starts.pop() {
            if !self.start_lint(&uri) {
                starts.extend(self.df.lints.finished(&uri));
            }
        }
    }

    /// Start a worker that lints the text that the document holds now.
    fn start_lint(&self, uri: &Uri) -> bool {
        let Some(document) = self.df.document(uri) else {
            return false;
        };
        let (version, rope) = (document.version, document.rope.clone());
        let Some(generation) = self.df.generations.get(uri).copied() else {
            return false;
        };
        let Some((pipeline, fs)) = self.host.with(|sessions| {
            let config = sessions.get(&self.session_root)?.database().config();
            Some((Arc::clone(&config.pipeline), Arc::clone(&config.fs)))
        }) else {
            return false;
        };
        // A document with no file has no place among the configured files.
        let path = uri_to_path(uri)
            .map(|path| oxabl_daemon::canonical_path(&path))
            .unwrap_or_else(|| PathBuf::from("untitled.df"));
        let inputs = LintInputs {
            usage: oxabl_daemon::relations::UsageSource {
                host: self.host.clone(),
                root: self.session_root.clone(),
            },
            pipeline,
            fs,
            path,
            rope,
            folds: Arc::clone(&self.df.folds),
        };
        spawn_lint(
            self.df.events_tx.clone(),
            (uri.clone(), version, generation),
            inputs,
        )
    }

    /// Publish the findings of a finished lint, and keep its analysis for the
    /// requests that read the schema. A result for a version that the document
    /// has left is dropped. The place of the lint is free, and the document is
    /// linted again when it asked while the lint ran.
    pub(crate) fn handle_df_result(&mut self, result: DfResult) {
        let starts = self.df.lints.finished(&result.uri);
        self.publish_lint(result);
        self.run_lints(starts);
    }

    fn publish_lint(&mut self, result: DfResult) {
        let DfResult {
            uri,
            version,
            generation,
            lint,
        } = result;
        let Some(lint) = lint else {
            // The editor must not keep the findings of an older version as if they
            // were these: an empty list says that there is nothing to show.
            oxabl_daemon::stderr::log(&format!(
                "oxabl lsp: the .df lint of {} panicked; its findings are empty",
                uri.as_str()
            ));
            if self.df.is_open_as(&uri, generation)
                && self.df.document(&uri).map(|doc| doc.version) == Some(version)
            {
                self.publish(uri, Vec::new(), Some(version));
            }
            return;
        };
        if !self
            .df
            .store_analysis(&uri, version, generation, Arc::clone(&lint))
        {
            return;
        }
        let Some(document) = self.df.document(&uri) else {
            return;
        };
        let diagnostics = if self.features.diagnostics {
            let collected = lint
                .loader
                .iter()
                .map(|d| (d, DiagnosticSource::Parse))
                .chain(lint.findings.iter().map(|d| (d, DiagnosticSource::Lint)))
                .map(|(diagnostic, source)| CollectedDiagnostic {
                    diagnostic: diagnostic.clone(),
                    source,
                })
                .collect();
            to_lsp_diagnostics(
                &CollectedDiagnostics::new(collected),
                &document.rope,
                &self.encoding,
                None,
            )
        } else {
            Vec::new()
        };
        self.publish(uri, diagnostics, Some(version));
    }

    /// Ask for a parse of the text of `uri`.
    fn request_parse(&mut self, uri: Uri) {
        let starts = self.df.parses.request(uri);
        self.run_parses(starts);
    }

    /// Start the parses that the job table named. A parse that cannot start frees
    /// its place at once, and the requests that wait for it get `null`.
    fn run_parses(&mut self, mut starts: Vec<Uri>) {
        while let Some(uri) = starts.pop() {
            if !self.start_parse(&uri) {
                self.answer_parked_null(&uri);
                starts.extend(self.df.parses.finished(&uri));
            }
        }
    }

    fn start_parse(&self, uri: &Uri) -> bool {
        let Some(document) = self.df.document(uri) else {
            return false;
        };
        let Some(generation) = self.df.generations.get(uri).copied() else {
            return false;
        };
        spawn_parse(
            self.df.events_tx.clone(),
            ParseJob {
                uri: uri.clone(),
                generation,
                version: document.version,
                rope: document.rope.clone(),
                style: ModelStyle {
                    hierarchical: self.hierarchical_symbols,
                    encoding: self.encoding.clone(),
                    folding_limit: self.folding_range_limit,
                },
            },
        )
    }

    /// Keep a parse, answer the requests that waited for it, and refresh the
    /// tokens that a client was given from an older parse.
    pub(crate) fn handle_df_parsed(&mut self, parsed: DfParsed) {
        let DfParsed {
            uri,
            generation,
            model,
        } = parsed;
        let starts = self.df.parses.finished(&uri);
        match model {
            Some(model) => {
                if self.df.store_model(&uri, generation, model) && self.df.stale_tokens.remove(&uri)
                {
                    self.refresh_semantic_tokens();
                }
                self.answer_parked(&uri);
            }
            None => {
                oxabl_daemon::stderr::log(&format!(
                    "oxabl lsp: the parse of the .df document {} panicked",
                    uri.as_str()
                ));
                // When the document changed while this parse ran, the parse of the
                // newer text is on its way and answers the requests that wait.
                // Otherwise asking again would parse the same text again.
                if self.df.parses.pending(&uri) {
                    self.answer_parked(&uri);
                } else {
                    self.answer_parked_null(&uri);
                }
            }
        }
        self.run_parses(starts);
    }

    /// Answer `null` to the requests that wait for the parse of `uri`: it is
    /// closed, dropped for the bound, or no parse of it can be made.
    fn answer_parked_null(&mut self, uri: &Uri) {
        let (mine, rest): (Vec<_>, Vec<_>) = std::mem::take(&mut self.df.parked)
            .into_iter()
            .partition(|(parked, _)| parked == uri);
        self.df.parked = rest;
        for (_, request) in mine {
            // A client that has gone has no use for the answer.
            self.respond(Response::new_ok(request.id, Value::Null)).ok();
        }
    }

    /// Answer again the requests that wait for the parse of `uri`: they get an
    /// answer, or wait on when the model is gone again and another parse is coming.
    fn answer_parked(&mut self, uri: &Uri) {
        let (mine, rest): (Vec<_>, Vec<_>) = std::mem::take(&mut self.df.parked)
            .into_iter()
            .partition(|(parked, _)| parked == uri);
        self.df.parked = rest;
        for (_, request) in mine {
            if let DfReply::Answer(response) = self.df_document_request(&request) {
                // A client that has gone has no use for the answer.
                self.respond(response).ok();
            }
        }
    }

    /// Route what a worker sent.
    pub(crate) fn handle_df_event(&mut self, event: DfEvent) {
        match event {
            DfEvent::Lint(result) => self.handle_df_result(result),
            DfEvent::Parsed(parsed) => self.handle_df_parsed(parsed),
            DfEvent::RefreshLenses => self.refresh_df_lenses(),
        }
    }
}

/// Lint on a thread of its own: the files before the document are read and
/// folded, which takes seconds for a large schema. `false` when no thread
/// started.
fn spawn_lint(
    tx: Sender<DfEvent>,
    (uri, version, generation): (Uri, i32, u64),
    inputs: LintInputs,
) -> bool {
    let started = oxabl_common::stack::builder()
        .name("oxabl-df-lint".to_string())
        .spawn(move || {
            let mut delivery = Delivery::new(
                tx,
                DfEvent::Lint(DfResult {
                    uri: uri.clone(),
                    version,
                    generation,
                    lint: None,
                }),
            );
            let text = inputs.rope.to_string();
            oxabl_common::panic_if_injected(WORKER_SITE, &text);
            let name = uri.as_str();
            if oxabl_common::count_requested(LINT_SITE, &text) {
                oxabl_daemon::stderr::log(&format!(
                    "oxabl-test: df lint started {name} version {version}"
                ));
            }
            oxabl_common::hold_if_injected(LINT_SITE, &text);
            let lint = oxabl_common::catch_panic(|| {
                oxabl_common::panic_if_injected(LINT_SITE, &text);
                // The uses of the last workspace pass, when it kept some; this
                // thread never waits for a pass.
                let latest = oxabl_daemon::usage::latest(&inputs.usage.host, &inputs.usage.root);
                let read = |path: &std::path::Path| inputs.fs.read(path).ok();
                let uses = latest.as_ref().map(|latest| {
                    UsageUses::new(latest.index(), latest.schema(), &inputs.usage.root, &read)
                        .with_graph(latest.graph())
                });
                lint_df_text_with(
                    &inputs.pipeline,
                    inputs.fs.as_ref(),
                    &inputs.path,
                    &text,
                    &LintAids {
                        cache: Some(&inputs.folds),
                        uses: uses.as_ref().map(|uses| uses as &dyn SchemaUses),
                    },
                )
            })
            .ok()
            .map(Arc::new);
            if let Some(lint) = &lint
                && oxabl_common::count_requested(LINT_SITE, &text)
            {
                oxabl_daemon::stderr::log(&format!(
                    "oxabl-test: df lint done {name} version {version} folded {} files",
                    lint.folded_files
                ));
            }
            delivery.set(DfEvent::Lint(DfResult {
                uri,
                version,
                generation,
                lint,
            }));
        });
    if let Err(error) = &started {
        oxabl_daemon::stderr::log(&format!("oxabl lsp: cannot start a .df lint: {error}"));
    }
    started.is_ok()
}

/// How the client takes the answers that a parse builds. All three are fixed for a
/// session.
#[derive(Clone)]
struct ModelStyle {
    hierarchical: bool,
    encoding: PositionEncodingKind,
    /// The `rangeLimit` of the client for the folds.
    folding_limit: Option<usize>,
}

/// What a parse worker reads.
struct ParseJob {
    uri: Uri,
    generation: u64,
    version: i32,
    rope: Rope,
    style: ModelStyle,
}

/// Parse on a thread of its own, and build what each request reads from the
/// tree. `false` when no thread started.
fn spawn_parse(tx: Sender<DfEvent>, job: ParseJob) -> bool {
    let started = oxabl_common::stack::builder()
        .name("oxabl-df-parse".to_string())
        .spawn(move || {
            let ParseJob {
                uri,
                generation,
                version,
                rope,
                style,
            } = job;
            let mut delivery = Delivery::new(
                tx,
                DfEvent::Parsed(DfParsed {
                    uri: uri.clone(),
                    generation,
                    model: None,
                }),
            );
            let text = rope.to_string();
            oxabl_common::panic_if_injected(WORKER_SITE, &text);
            let model =
                oxabl_common::catch_panic(|| build_model(&uri, version, rope, &text, &style)).ok();
            delivery.set(DfEvent::Parsed(DfParsed {
                uri,
                generation,
                model: model.map(Arc::new),
            }));
        });
    if let Err(error) = &started {
        oxabl_daemon::stderr::log(&format!("oxabl lsp: cannot start a .df parse: {error}"));
    }
    started.is_ok()
}

/// A response with `value` as its result. `Response::new_ok` would copy a large
/// value once more to build it.
fn ok_response(id: RequestId, value: Value) -> Response {
    Response {
        id,
        result: Some(value),
        error: None,
    }
}

/// The `semanticTokens` result of `model`, for the whole text or for the tokens that touch
/// `range`.
fn tokens_value(
    model: &DfModel,
    enabled: bool,
    range: Option<(u32, u32)>,
    encoding: &PositionEncodingKind,
) -> Value {
    let data = match (enabled, range) {
        (false, _) => Vec::new(),
        (true, None) => model.token_data.clone(),
        (true, Some((start, end))) => {
            let found: Vec<oxabl_pipeline::SemanticToken> = model
                .tokens
                .iter()
                .filter(|token| token.span.end > start && token.span.start < end)
                .copied()
                .collect();
            crate::semantic_tokens::encode(&found, &model.rope, model.tree.text(), encoding)
        }
    };
    let tokens = lsp_types::SemanticTokens {
        result_id: None,
        data,
    };
    serde_json::to_value(tokens).unwrap_or(Value::Null)
}

/// Start the answer thread. It makes each answer that its queue holds and sends it, so
/// the loop that serves the requests of the session never copies a large value. `None`
/// when the thread cannot start.
fn spawn_answers(sender: Sender<lsp_server::Message>) -> Option<Sender<AnswerJob>> {
    let (queue, jobs) = crossbeam_channel::unbounded::<AnswerJob>();
    let started = oxabl_common::stack::builder()
        .name("oxabl-df-answer".to_string())
        .spawn(move || {
            for job in jobs {
                // A client that has gone has no use for the answer.
                if sender
                    .send(lsp_server::Message::Response(job.response()))
                    .is_err()
                {
                    return;
                }
            }
        });
    match started {
        Ok(_) => Some(queue),
        Err(error) => {
            oxabl_daemon::stderr::log(&format!(
                "oxabl lsp: cannot start the .df answer thread: {error}"
            ));
            None
        }
    }
}

fn build_model(uri: &Uri, version: i32, rope: Rope, text: &str, style: &ModelStyle) -> DfModel {
    oxabl_common::hold_if_injected_with(PARSE_SITE, text, || {
        if oxabl_common::count_requested(PARSE_SITE, text) {
            oxabl_daemon::stderr::log(&format!("oxabl-test: df parse held {}", uri.as_str()));
        }
    });
    oxabl_common::panic_if_injected(PARSE_SITE, text);
    let tree = parse(text);
    if oxabl_common::count_requested(PARSE_SITE, text) {
        oxabl_daemon::stderr::log(&format!(
            "oxabl-test: df parse made {} version {version}",
            uri.as_str()
        ));
    }
    let counted = oxabl_common::count_requested(PARSE_SITE, text);
    let symbols = Arc::new(symbols_value(&outline(&tree), uri, &rope, style, counted));
    let folds = Arc::new(folds_value(&tree, &rope, style, counted));
    let tokens = tokens(&tree);
    let token_data = crate::semantic_tokens::encode(&tokens, &rope, tree.text(), &style.encoding);
    note_built(counted, "tokens");
    DfModel {
        version,
        rope,
        tree,
        symbols,
        folds,
        tokens,
        token_data,
    }
}

/// A test build logs the thread that made `part` of a model, when the document
/// asks for it. Each builder calls it, so a test sees a part that is built
/// anywhere but on the parse worker.
fn note_built(counted: bool, part: &str) {
    if counted {
        oxabl_daemon::stderr::log(&format!(
            "oxabl-test: df {part} built on thread {}",
            std::thread::current().name().unwrap_or("unnamed")
        ));
    }
}

fn uri_of(params: &Value) -> Option<Uri> {
    params.pointer("/textDocument/uri")?.as_str()?.parse().ok()
}

/// The `formatting` result of the text in `rope`: one edit that replaces the
/// whole text, or no edit when `format_df` leaves the text as it is, refuses, or
/// the text has a parse error.
fn format_value(rope: &Rope, encoding: &PositionEncodingKind) -> Value {
    let text = rope.to_string();
    let DfFormat::Formatted(formatted) = format_df(&text) else {
        return Value::Array(Vec::new());
    };
    let Ok(end) = u32::try_from(text.len()) else {
        return Value::Array(Vec::new());
    };
    let edit = lsp_types::TextEdit {
        range: range_of(rope, 0, end, encoding),
        new_text: formatted,
    };
    serde_json::to_value(vec![edit]).unwrap_or(Value::Null)
}

/// The byte range of the `range` of the params of a request.
fn byte_range(params: &Value, rope: &Rope, encoding: &PositionEncodingKind) -> Option<(u32, u32)> {
    let range: lsp_types::Range = serde_json::from_value(params.get("range")?.clone()).ok()?;
    let start = u32::try_from(position_to_byte(rope, range.start, encoding)).ok()?;
    let end = u32::try_from(position_to_byte(rope, range.end, encoding)).ok()?;
    Some((start, end))
}

/// The byte offset of the `position` of the params of a request.
pub(crate) fn offset_of(
    params: &Value,
    rope: &Rope,
    encoding: &PositionEncodingKind,
) -> Option<u32> {
    let position: lsp_types::Position =
        serde_json::from_value(params.get("position")?.clone()).ok()?;
    u32::try_from(position_to_byte(rope, position, encoding)).ok()
}

pub(crate) fn range_of(
    rope: &Rope,
    start: u32,
    end: u32,
    encoding: &PositionEncodingKind,
) -> lsp_types::Range {
    lsp_types::Range {
        start: byte_to_position(rope, start as usize, encoding),
        end: byte_to_position(rope, end as usize, encoding),
    }
}

/// The `foldingRange` result: the first folds in source order, at most the limit
/// of the client. The folds of a `.df` are the directives, which do not nest, so
/// no fold is more outer than another.
fn folds_value(tree: &DfTree, rope: &Rope, style: &ModelStyle, counted: bool) -> Value {
    let limit = style.folding_limit.unwrap_or(usize::MAX);
    let ranges: Vec<Value> = folding(tree)
        .iter()
        .map(|span| range_of(rope, span.start, span.end, &style.encoding))
        .filter(|range| range.start.line < range.end.line)
        .take(limit)
        .map(|range| {
            json!({
                "startLine": range.start.line,
                "endLine": range.end.line,
                "kind": "region",
            })
        })
        .collect();
    note_built(counted, "folds");
    Value::Array(ranges)
}

fn symbol_kind(kind: DfSymbolKind) -> lsp_types::SymbolKind {
    match kind {
        DfSymbolKind::Table => lsp_types::SymbolKind::STRUCT,
        DfSymbolKind::Field => lsp_types::SymbolKind::FIELD,
        DfSymbolKind::Index => lsp_types::SymbolKind::KEY,
        DfSymbolKind::Sequence => lsp_types::SymbolKind::NUMBER,
        DfSymbolKind::Directive => lsp_types::SymbolKind::EVENT,
        DfSymbolKind::Container => lsp_types::SymbolKind::NAMESPACE,
    }
}

fn completion_kind(kind: DfCompletionKind) -> lsp_types::CompletionItemKind {
    match kind {
        DfCompletionKind::Keyword => lsp_types::CompletionItemKind::KEYWORD,
        DfCompletionKind::Attribute => lsp_types::CompletionItemKind::PROPERTY,
        DfCompletionKind::Type => lsp_types::CompletionItemKind::TYPE_PARAMETER,
        DfCompletionKind::Area => lsp_types::CompletionItemKind::VALUE,
        DfCompletionKind::Value => lsp_types::CompletionItemKind::ENUM_MEMBER,
    }
}

/// The `documentSymbol` result for `symbols`: a tree, or a flat list with
/// container names for a client that takes no tree.
fn symbols_value(
    symbols: &[DfSymbol],
    uri: &Uri,
    rope: &Rope,
    style: &ModelStyle,
    counted: bool,
) -> Value {
    let encoding = &style.encoding;
    let mut out = Vec::new();
    if style.hierarchical {
        out.extend(symbols.iter().map(|symbol| nested(symbol, rope, encoding)));
    } else {
        for symbol in symbols {
            flatten(symbol, None, (uri, rope, encoding), &mut out);
        }
    }
    note_built(counted, "outline");
    Value::Array(out)
}

/// A symbol with its children, as a `DocumentSymbol`. Built as JSON because the
/// type has a deprecated field that every literal must set.
fn nested(symbol: &DfSymbol, rope: &Rope, encoding: &PositionEncodingKind) -> Value {
    let mut out = json!({
        "name": symbol.name,
        "kind": symbol_kind(symbol.kind),
        "range": range_of(rope, symbol.range.start, symbol.range.end, encoding),
        "selectionRange":
            range_of(rope, symbol.selection.start, symbol.selection.end, encoding),
    });
    if let Some(detail) = &symbol.detail {
        out["detail"] = json!(detail);
    }
    if !symbol.children.is_empty() {
        out["children"] = Value::Array(
            symbol
                .children
                .iter()
                .map(|child| nested(child, rope, encoding))
                .collect(),
        );
    }
    out
}

/// A symbol and its children as `SymbolInformation`, for a client that takes no
/// tree.
fn flatten(
    symbol: &DfSymbol,
    container: Option<&str>,
    (uri, rope, encoding): (&Uri, &Rope, &PositionEncodingKind),
    out: &mut Vec<Value>,
) {
    let mut entry = json!({
        "name": symbol.name,
        "kind": symbol_kind(symbol.kind),
        "location": {
            "uri": uri.as_str(),
            "range": range_of(rope, symbol.range.start, symbol.range.end, encoding),
        },
    });
    if let Some(container) = container {
        entry["containerName"] = json!(container);
    }
    out.push(entry);
    for child in &symbol.children {
        flatten(child, Some(&symbol.name), (uri, rope, encoding), out);
    }
}
