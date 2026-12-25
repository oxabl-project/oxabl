//! `textDocument/codeAction`: one handler, and a list of providers that each
//! answer for the kinds they own. See `docs/design/code-actions.md`.
//!
//! The handler reads the request once, makes an [`ActionContext`] and asks each
//! provider whose kinds the client wants. A provider only turns the edits of
//! [`oxabl_pipeline`] into [`CodeAction`]s. It decides nothing about the text.
//!
//! The providers are the source actions of [`SourceProvider`] and the quick
//! fixes of [`QuickFixProvider`](crate::quick_fix::QuickFixProvider).
//!
//! # When the handler computes
//!
//! A client asks for code actions whenever the cursor moves, to show a light
//! bulb. A source action rewrites a whole file, so the server computes it only
//! when the client names its kind (`context.only`, which a save action and the
//! source action menu of VS Code set) or when a person asked for the list
//! (`triggerKind` is `Invoked`, or absent). A quick fix is the diagnostics that
//! the server already published, so it answers every request.

use std::collections::HashMap;
use std::ops::Range;

use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{
    CodeAction, CodeActionContext, CodeActionKind, CodeActionOptions, CodeActionOrCommand,
    CodeActionParams, CodeActionProviderCapability, CodeActionTriggerKind, PositionEncodingKind,
    TextEdit, Uri, WorkspaceEdit,
};
use oxabl_pipeline::{
    FormatPipeline, KeywordFixFailure, RawUnit, SourceAction, appbuilder, usings,
};
use oxabl_workspace::FeaturesConfig;

use crate::Server;
use crate::document::Document;
use crate::position::{byte_to_position, position_to_byte};
use crate::quick_fix::{self, KeptFixes};

/// Everything a provider may read of one request.
pub(crate) struct ActionContext<'a> {
    pub uri: &'a Uri,
    pub doc: &'a Document,
    /// The raw unit of the buffer: its text, tokens and tree. Made only when a
    /// provider that [`needs_unit`](ActionProvider::needs_unit) will run.
    pub unit: Option<&'a RawUnit>,
    /// Whether the request asks for the actions that cost a whole-file
    /// analysis: the client named a kind, or a person invoked the list.
    pub explicit: bool,
    pub features: FeaturesConfig,
    /// The fixes of the findings that the server published for the current
    /// text of the buffer, when it did.
    pub kept: Option<&'a KeptFixes>,
    /// The client takes `documentChanges` in a workspace edit.
    pub document_changes: bool,
    /// Makes the edits of a fix that waits for the class listing: the placed
    /// fix, or `None` when the listing cannot tell which class is meant.
    /// Present only when a fix in the request range waits.
    pub fill: Option<&'a FillFix<'a>>,
    /// The session's class listing inputs, made when a provider that lists
    /// classes will run.
    pub using: Option<&'a UsingInputs>,
    /// The requested range as bytes of the buffer.
    pub range: Range<usize>,
    /// The kinds the client wants, or `None` for any kind.
    pub only: Option<&'a [CodeActionKind]>,
    pub formatter: &'a FormatPipeline,
    pub encoding: &'a PositionEncodingKind,
}

impl ActionContext<'_> {
    /// Whether the request is for the whole file: an empty range, which is a
    /// cursor, or a range from the first byte to the last.
    pub fn whole_file(&self) -> bool {
        self.range.is_empty()
            || (self.range.start == 0 && self.range.end >= self.doc.rope.len_bytes())
    }

    /// Whether the client wants `kind`. A requested kind matches itself and its
    /// children, as the protocol says: `source` matches `source.fixAll.oxabl`.
    pub fn wants(&self, kind: &str) -> bool {
        self.only
            .is_none_or(|only| only.iter().any(|want| kind_matches(kind, want.as_str())))
    }

    /// `edits` of this buffer as one workspace edit.
    pub fn workspace_edit(&self, edits: Vec<TextEdit>) -> WorkspaceEdit {
        WorkspaceEdit {
            changes: Some(HashMap::from([(self.uri.clone(), edits)])),
            ..WorkspaceEdit::default()
        }
    }
}

/// Whether a requested kind `want` matches `kind`: itself, and its children, as
/// the protocol says. `source` matches `source.fixAll.oxabl`; `source.fix` does
/// not.
pub(crate) fn kind_matches(kind: &str, want: &str) -> bool {
    kind == want
        || kind
            .strip_prefix(want)
            .is_some_and(|rest| rest.starts_with('.'))
}

/// What the providers gave back for one request.
#[derive(Default)]
pub(crate) struct Offered {
    pub actions: Vec<CodeAction>,
    /// The refusals, for the log: the action was left out and this is why.
    pub refusals: Vec<Refusal>,
}

pub(crate) struct Refusal {
    pub message: String,
    /// Whether the refusal is a defect in oxabl, which is also shown to the
    /// person, and not the state of the buffer.
    pub defect: bool,
}

/// A source of code actions for the kinds it owns.
pub(crate) trait ActionProvider: Sync {
    /// The kinds this provider can return. The server lists them in its
    /// capability, and skips the provider when the client wants none of them.
    fn kinds(&self) -> Vec<CodeActionKind>;

    /// Whether the provider reads the raw unit of the buffer.
    fn needs_unit(&self) -> bool {
        false
    }

    /// Add the actions for the request to `out`.
    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered);
}

/// The providers, in the order their actions are listed.
pub(crate) const PROVIDERS: [&dyn ActionProvider; 5] = [
    &quick_fix::QuickFixProvider,
    &SourceProvider,
    &OrganizeProvider,
    &StripProvider,
    &crate::refactor::RefactorProvider,
];

/// The `codeActionProvider` value: every kind of every provider.
pub fn capability() -> CodeActionProviderCapability {
    CodeActionProviderCapability::Options(CodeActionOptions {
        code_action_kinds: Some(PROVIDERS.iter().flat_map(|p| p.kinds()).collect()),
        resolve_provider: Some(false),
        work_done_progress_options: Default::default(),
    })
}

/// The source actions of [`SourceAction`]: they rewrite the whole file, or the
/// selection, to the style of the project.
struct SourceProvider;

impl ActionProvider for SourceProvider {
    fn kinds(&self) -> Vec<CodeActionKind> {
        SourceAction::ALL
            .iter()
            .map(|action| CodeActionKind::new(action.kind()))
            .collect()
    }

    fn needs_unit(&self) -> bool {
        true
    }

    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered) {
        // With `format` off, or for an automatic request, the answer holds none.
        let Some(unit) = ctx.unit.filter(|_| ctx.features.format && ctx.explicit) else {
            return;
        };
        let selection = std::slice::from_ref(&ctx.range);
        for action in SourceAction::ALL {
            if !ctx.wants(action.kind()) || !ctx.formatter.source_action_configured(action) {
                continue;
            }
            let selected = (!ctx.whole_file()).then_some(selection);
            match ctx.formatter.source_action_edits(action, unit, selected) {
                Ok(edits) if edits.is_empty() => {}
                Ok(edits) => out.actions.push(CodeAction {
                    title: action.title(selected.is_some()).to_string(),
                    kind: Some(CodeActionKind::new(action.kind())),
                    edit: Some(ctx.workspace_edit(text_edits(ctx, edits))),
                    ..CodeAction::default()
                }),
                Err(failure) => out.refusals.push(refusal(action, &failure)),
            }
        }
    }
}

/// Organize USINGs: sort them, remove those that nothing uses and add those that
/// one class resolves (`oxabl_pipeline::usings`). It rewrites the whole file's
/// `USING` block, so it ignores a selection.
struct OrganizeProvider;

impl ActionProvider for OrganizeProvider {
    fn kinds(&self) -> Vec<CodeActionKind> {
        vec![
            CodeActionKind::new(usings::PARENT_KIND),
            CodeActionKind::new(usings::KIND),
        ]
    }

    fn needs_unit(&self) -> bool {
        true
    }

    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered) {
        let (Some(unit), Some((bases, config, watched, path, overlay, deadline))) = (
            ctx.unit.filter(|_| ctx.features.format && ctx.explicit),
            ctx.using,
        ) else {
            return;
        };
        if !ctx.wants(usings::KIND) {
            return;
        }
        let catalog = oxabl_daemon::completion::WaitingCatalog {
            bases,
            fs: &config.fs,
            watched: watched.as_deref(),
            deadline: *deadline,
            wait_for_stale: false,
        };
        // An include that is open in an editor is read as the editor has it.
        let fs = oxabl_daemon::db::OverlayFs {
            overlay: overlay.clone(),
            inner: std::sync::Arc::clone(&config.fs),
        };
        let request = usings::OrganizeRequest {
            unit,
            path: Some(path),
            config: &config.pipeline,
            fs: &fs,
            preprocess: config.preprocess,
            catalog: Some(&catalog),
        };
        match usings::organize_usings(&request) {
            Ok(organized) => {
                for note in organized.messages() {
                    out.refusals.push(Refusal {
                        message: format!("oxabl: {note}"),
                        defect: false,
                    });
                }
                if !organized.edits.is_empty() {
                    out.actions.push(CodeAction {
                        title: organized.title(),
                        kind: Some(CodeActionKind::new(usings::KIND)),
                        edit: Some(ctx.workspace_edit(text_edits(ctx, organized.edits))),
                        ..CodeAction::default()
                    });
                }
            }
            Err(refused) => out.refusals.push(Refusal {
                message: format!("oxabl: {TITLE_ORGANIZE} was not offered: {refused}"),
                defect: refused.defect,
            }),
        }
    }
}

const TITLE_ORGANIZE: &str = "Organize USINGs";

/// Strip AppBuilder markup: remove the lines that the AppBuilder reads, keep all
/// code (`oxabl_pipeline::appbuilder`). Offered only for a file that has them.
struct StripProvider;

impl ActionProvider for StripProvider {
    fn kinds(&self) -> Vec<CodeActionKind> {
        vec![CodeActionKind::new(appbuilder::KIND)]
    }

    fn needs_unit(&self) -> bool {
        true
    }

    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered) {
        let Some(unit) = ctx.unit.filter(|_| ctx.features.format && ctx.explicit) else {
            return;
        };
        if !ctx.wants(appbuilder::KIND) {
            return;
        }
        let selection = std::slice::from_ref(&ctx.range);
        let selected = (!ctx.whole_file()).then_some(selection);
        match appbuilder::strip_edits(unit, selected) {
            Ok(edits) if edits.is_empty() => {}
            Ok(edits) => out.actions.push(CodeAction {
                title: appbuilder::title(selected.is_some()).to_string(),
                kind: Some(CodeActionKind::new(appbuilder::KIND)),
                edit: Some(ctx.workspace_edit(text_edits(ctx, edits))),
                ..CodeAction::default()
            }),
            Err(refused) => out.refusals.push(Refusal {
                message: format!("oxabl: Strip AppBuilder markup was not offered: {refused}"),
                defect: refused.defect,
            }),
        }
    }
}

fn refusal(action: SourceAction, failure: &KeywordFixFailure) -> Refusal {
    Refusal {
        message: format!("oxabl: {} was not offered: {failure}", action.title(false)),
        defect: failure.is_defect(),
    }
}

/// `edits`, byte ranges of the buffer, as LSP edits in the negotiated encoding.
pub(crate) fn text_edits(
    ctx: &ActionContext<'_>,
    edits: Vec<oxabl_pipeline::RangeEdit>,
) -> Vec<TextEdit> {
    edits
        .into_iter()
        .map(|edit| TextEdit {
            range: lsp_types::Range {
                start: byte_to_position(&ctx.doc.rope, edit.start, ctx.encoding),
                end: byte_to_position(&ctx.doc.rope, edit.end, ctx.encoding),
            },
            new_text: edit.new_text,
        })
        .collect()
}

/// Fills a fix that waits for the class listing.
pub(crate) type FillFix<'a> = dyn Fn(&oxabl_common::Fix) -> Option<oxabl_common::Fix> + 'a;

/// How long a request waits for a class listing of a session that is not made
/// yet. A request never waits for a listing that is stale.
pub(crate) const USING_WAIT: std::time::Duration = std::time::Duration::from_millis(1500);

/// [`USING_WAIT`], or the one that a test build reads from a path below the
/// root (`OXABL-TEST-LIMIT:lsp.using-wait@<ms>`).
pub(crate) fn using_wait(path: &std::path::Path) -> std::time::Duration {
    oxabl_common::injected_limit_at("lsp.using-wait", &path.to_string_lossy()).unwrap_or(USING_WAIT)
}

/// The session's bases and configuration, the watched folder, the path of the
/// document, the text of the open buffers, and the time at which the request
/// stops waiting: one for the whole request.
pub(crate) type UsingInputs = (
    std::sync::Arc<oxabl_daemon::completion::Bases>,
    oxabl_daemon::db::AnalysisConfig,
    Option<std::path::PathBuf>,
    std::path::PathBuf,
    HashMap<std::path::PathBuf, std::sync::Arc<str>>,
    std::time::Instant,
);

/// Whether the client asked in a way that makes the server compute: it named a
/// kind, or a person invoked the list. An automatic request with no kind, which
/// a light bulb sends at each cursor move, does not.
fn worth_computing(context: &CodeActionContext) -> bool {
    context.only.is_some() || context.trigger_kind != Some(CodeActionTriggerKind::AUTOMATIC)
}

/// `fix`, a deferred `USING` fix, placed with the classes that the session
/// lists, or `None` when they cannot tell which class is meant.
fn fill_using(
    inputs: &UsingInputs,
    text: &str,
    fix: &oxabl_common::Fix,
) -> Option<oxabl_common::Fix> {
    let (bases, config, watched, path, _, deadline) = inputs;
    let catalog = oxabl_daemon::completion::WaitingCatalog {
        bases,
        fs: &config.fs,
        watched: watched.as_deref(),
        deadline: *deadline,
        wait_for_stale: false,
    };
    let entries = config.pipeline.class_listing_paths_for(Some(path), text);
    let lookup = oxabl_pipeline::fix::UsingLookup {
        catalog: &catalog,
        entries: &entries,
    };
    let mut placer =
        oxabl_pipeline::fix::Placer::new(text, config.pipeline.style.keyword_case, Some(lookup));
    placer.place(oxabl_pipeline::ROOT_FILE_ID, fix.clone())
}

impl Server<'_> {
    /// `textDocument/codeAction`. For a buffer that is not open the answer is
    /// `[]`. It is also `[]` for a client with no `codeActionLiteralSupport`: the
    /// protocol asks for a `Command` then, and the server has none to give. The
    /// source actions follow `format` in `[workspace.features]` as formatting
    /// does, and the quick fixes follow `diagnostics`.
    pub(crate) fn handle_code_action(&self, req: Request) -> anyhow::Result<()> {
        let params = match serde_json::from_value::<CodeActionParams>(req.params) {
            Ok(params) => params,
            Err(error) => {
                return self.respond(Response::new_err(
                    req.id,
                    ErrorCode::InvalidParams as i32,
                    format!("oxabl-lsp: invalid codeAction params: {error}"),
                ));
            }
        };
        let offered = self.code_actions(&params);
        for refusal in &offered.refusals {
            if refusal.defect {
                self.show_warning(&refusal.message);
            }
            self.log_warning(&refusal.message);
        }
        let actions: Vec<CodeActionOrCommand> = offered
            .actions
            .into_iter()
            .map(CodeActionOrCommand::CodeAction)
            .collect();
        self.respond(Response::new_ok(req.id, actions))
    }

    fn code_actions(&self, params: &CodeActionParams) -> Offered {
        let uri = &params.text_document.uri;
        let Some(doc) = self
            .documents
            .get(uri)
            .filter(|_| self.code_action_literals)
        else {
            return Offered::default();
        };
        let only = params.context.only.as_deref();
        let wants = |provider: &&dyn ActionProvider| {
            provider.kinds().iter().any(|kind| {
                only.is_none_or(|only| {
                    only.iter()
                        .any(|want| kind_matches(kind.as_str(), want.as_str()))
                })
            })
        };
        let wanted: Vec<&dyn ActionProvider> = PROVIDERS.into_iter().filter(wants).collect();
        let explicit = worth_computing(&params.context);
        let unit = (self.features.format
            && explicit
            && wanted.iter().any(|provider| provider.needs_unit()))
        .then(|| self.raw_unit_of(uri, doc))
        .flatten();
        let to_byte = |position| position_to_byte(&doc.rope, position, &self.encoding);
        let (start, end) = (to_byte(params.range.start), to_byte(params.range.end));
        let kept = self.kept_fixes(uri, doc.version);
        // A fix that waits for the class listing needs it now: the listing of
        // the session, which a request waits for a short time if it is made.
        let organizes = explicit
            && self.features.format
            && wanted
                .iter()
                .any(|p| p.kinds().iter().any(|k| k.as_str() == usings::KIND));
        let waits = kept.is_some_and(|kept| kept.waits_in(&params.range));
        let refactors = explicit
            && wanted
                .iter()
                .any(|p| p.kinds().iter().any(|k| k.as_str().starts_with("refactor")));
        let inputs = (waits || organizes || refactors)
            .then(|| self.using_inputs(uri))
            .flatten();
        let text = doc.rope.to_string();
        let fill = |fix: &oxabl_common::Fix| fill_using(inputs.as_ref()?, &text, fix);
        let ctx = ActionContext {
            uri,
            doc,
            unit: unit.as_deref(),
            explicit,
            features: self.features,
            kept,
            document_changes: self.edit_support.document_changes,
            fill: (waits && inputs.is_some()).then_some(&fill),
            using: inputs.as_ref(),
            range: start.min(end)..start.max(end),
            only,
            formatter: &self.formatter,
            encoding: &self.encoding,
        };
        let mut offered = Offered::default();
        for provider in wanted {
            provider.provide(&ctx, &mut offered);
        }
        offered
    }

    /// What the class listing needs: the session's bases and configuration,
    /// the folder whose file events the client reports, and the file's path.
    fn using_inputs(&self, uri: &Uri) -> Option<UsingInputs> {
        let path = oxabl_daemon::canonical_path(&crate::uri_to_path(uri)?);
        self.host.with(|sessions| {
            let session = sessions.get(&self.session_root)?;
            Some((
                session.completion_bases(),
                session.database().config().clone(),
                session
                    .files_watched()
                    .then(|| session.root().to_path_buf()),
                path,
                session.buffer_overlay(),
                std::time::Instant::now() + using_wait(session.root()),
            ))
        })
    }

    /// The raw unit of an open buffer: the daemon's, or one parsed here.
    fn raw_unit_of(&self, uri: &Uri, doc: &Document) -> Option<std::sync::Arc<RawUnit>> {
        let text = doc.rope.to_string();
        match self.raw_units().of(uri, &text) {
            Some(unit) => Some(unit),
            None => RawUnit::try_parse(text.as_str())
                .ok()
                .map(std::sync::Arc::new),
        }
    }
}
