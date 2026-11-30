//! `textDocument/codeAction`: one handler, and a list of providers that each
//! answer for the kinds they own. See `docs/design/code-actions.md`.
//!
//! The handler reads the request once, makes an [`ActionContext`] and asks each
//! provider whose kinds the client wants. A provider only turns the edits of
//! [`oxabl_pipeline`] into [`CodeAction`]s. It decides nothing about the text.
//!
//! The providers today are the source actions of [`SourceProvider`]. A provider
//! of quick fixes joins the list [`PROVIDERS`] and its kinds join the server
//! capability; the handler does not change.
//!
//! # When the handler computes
//!
//! A client asks for code actions whenever the cursor moves, to show a light
//! bulb. A source action rewrites a whole file, so the server computes it only
//! when the client names its kind (`context.only`, which a save action and the
//! source action menu of VS Code set) or when a person asked for the list
//! (`triggerKind` is `Invoked`, or absent). The answer to an automatic request
//! with no `only` holds none.

use std::collections::HashMap;
use std::ops::Range;

use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{
    CodeAction, CodeActionContext, CodeActionKind, CodeActionOptions, CodeActionOrCommand,
    CodeActionParams, CodeActionProviderCapability, CodeActionTriggerKind, PositionEncodingKind,
    TextEdit, Uri, WorkspaceEdit,
};
use oxabl_pipeline::{FormatPipeline, KeywordFixFailure, RawUnit, SourceAction};

use crate::Server;
use crate::document::Document;
use crate::position::{byte_to_position, position_to_byte};

/// Everything a provider may read of one request.
pub(crate) struct ActionContext<'a> {
    pub uri: &'a Uri,
    pub doc: &'a Document,
    /// The raw unit of the buffer: its text, tokens and tree.
    pub unit: &'a RawUnit,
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
        self.range.is_empty() || (self.range.start == 0 && self.range.end >= self.unit.text().len())
    }

    /// Whether the client wants `kind`. A requested kind matches itself and its
    /// children, as the protocol says: `source` matches `source.fixAll.oxabl`.
    pub fn wants(&self, kind: &str) -> bool {
        self.only.is_none_or(|only| {
            only.iter().any(|want| {
                let want = want.as_str();
                kind == want
                    || kind
                        .strip_prefix(want)
                        .is_some_and(|rest| rest.starts_with('.'))
            })
        })
    }

    /// `edits` of this buffer as one workspace edit.
    fn workspace_edit(&self, edits: Vec<TextEdit>) -> WorkspaceEdit {
        WorkspaceEdit {
            changes: Some(HashMap::from([(self.uri.clone(), edits)])),
            ..WorkspaceEdit::default()
        }
    }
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

    /// Add the actions for the request to `out`.
    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered);
}

/// The providers, in the order their actions are listed.
pub(crate) const PROVIDERS: [&dyn ActionProvider; 1] = [&SourceProvider];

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

    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered) {
        let selection = std::slice::from_ref(&ctx.range);
        for action in SourceAction::ALL {
            if !ctx.wants(action.kind()) || !ctx.formatter.source_action_configured(action) {
                continue;
            }
            let selected = (!ctx.whole_file()).then_some(selection);
            match ctx
                .formatter
                .source_action_edits(action, ctx.unit, selected)
            {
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

fn refusal(action: SourceAction, failure: &KeywordFixFailure) -> Refusal {
    Refusal {
        message: format!("oxabl: {} was not offered: {failure}", action.title(false)),
        defect: failure.is_defect(),
    }
}

/// `edits`, byte ranges of the buffer, as LSP edits in the negotiated encoding.
fn text_edits(ctx: &ActionContext<'_>, edits: Vec<oxabl_pipeline::RangeEdit>) -> Vec<TextEdit> {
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

/// Whether the client asked in a way that makes the server compute: it named a
/// kind, or a person invoked the list. An automatic request with no kind, which
/// a light bulb sends at each cursor move, does not.
fn worth_computing(context: &CodeActionContext) -> bool {
    context.only.is_some() || context.trigger_kind != Some(CodeActionTriggerKind::AUTOMATIC)
}

impl Server<'_> {
    /// `textDocument/codeAction`. With `format` off in `[workspace.features]`, or
    /// for a buffer that is not open, the answer is `[]`, as for formatting. It is
    /// also `[]` for a client with no `codeActionLiteralSupport`: the protocol
    /// asks for a `Command` then, and the server has none to give.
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
        let Some(doc) = self.documents.get(uri).filter(|_| {
            self.features.format && self.code_action_literals && worth_computing(&params.context)
        }) else {
            return Offered::default();
        };
        let text = doc.rope.to_string();
        let unit = match self.raw_units().of(uri, &text) {
            Some(unit) => unit,
            None => match RawUnit::try_parse(text.as_str()) {
                Ok(unit) => std::sync::Arc::new(unit),
                Err(_) => return Offered::default(),
            },
        };
        let to_byte = |position| position_to_byte(&doc.rope, position, &self.encoding);
        let (start, end) = (to_byte(params.range.start), to_byte(params.range.end));
        let ctx = ActionContext {
            uri,
            doc,
            unit: &unit,
            range: start.min(end)..start.max(end),
            only: params.context.only.as_deref(),
            formatter: &self.formatter,
            encoding: &self.encoding,
        };
        let mut offered = Offered::default();
        for provider in PROVIDERS {
            let wanted = provider.kinds().iter().any(|kind| ctx.wants(kind.as_str()));
            if wanted {
                provider.provide(&ctx, &mut offered);
            }
        }
        offered
    }
}
