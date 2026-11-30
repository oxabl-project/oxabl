//! Quick fixes: the `quickfix` code actions of the findings that the server
//! published (`docs/design/quick-fixes.md`, "The code action request").
//!
//! The collector maps each fix to the own bytes of the file and writes the
//! keywords in the project's case, so a fix here is only turned into LSP
//! edits. The server keeps the fixes of each document with the version of the
//! text that its findings came from. A request answers from them when that
//! version is the document's current one, so a request never waits for an
//! analysis and never offers an edit for text that has changed.

use std::collections::HashMap;

use lsp_types::{
    CodeAction, CodeActionKind, Diagnostic as LspDiagnostic, DocumentChanges, OneOf,
    OptionalVersionedTextDocumentIdentifier, TextDocumentEdit, TextEdit, Uri, WorkspaceEdit,
};
use oxabl_analyze::CollectedDiagnostics;
use ropey::Rope;

use crate::Server;
use crate::code_action::{ActionContext, ActionProvider, Offered};
use crate::position::byte_to_position;

/// The root file of an analysis has this id; a fix edits no other file.
const ROOT: oxabl_common::FileId = oxabl_pipeline::ROOT_FILE_ID;

/// One fix of a finding, as the LSP edits that make it.
pub(crate) struct KeptFix {
    title: String,
    preferred: bool,
    edits: Vec<TextEdit>,
}

/// A finding that has fixes: its range and its diagnostic as the server
/// published it.
pub(crate) struct KeptFinding {
    range: lsp_types::Range,
    diagnostic: LspDiagnostic,
    fixes: Vec<KeptFix>,
}

/// The fixes of one document, from the findings of one version of its text.
pub(crate) struct KeptFixes {
    version: i32,
    findings: Vec<KeptFinding>,
}

/// The fixes that `collected` carries, in the encoding of the client. `lsp` is
/// the published diagnostics of `collected`, in the same order.
pub(crate) fn keep(
    collected: &CollectedDiagnostics,
    lsp: &[LspDiagnostic],
    rope: &Rope,
    encoding: &lsp_types::PositionEncodingKind,
    version: i32,
) -> KeptFixes {
    let position = |at: u32| byte_to_position(rope, at as usize, encoding);
    let findings = collected
        .all()
        .zip(lsp)
        .filter(|(found, _)| found.diagnostic.span.file == ROOT)
        .filter_map(|(found, published)| {
            let fixes: Vec<KeptFix> = found
                .diagnostic
                .fixes
                .iter()
                .filter(|fix| {
                    !fix.edits.is_empty() && fix.edits.iter().all(|edit| edit.span.file == ROOT)
                })
                .map(|fix| KeptFix {
                    title: fix.title.clone(),
                    preferred: fix.preferred,
                    edits: fix
                        .edits
                        .iter()
                        .map(|edit| TextEdit {
                            range: lsp_types::Range {
                                start: position(edit.span.span.start),
                                end: position(edit.span.span.end),
                            },
                            new_text: edit.new_text.clone(),
                        })
                        .collect(),
                })
                .collect();
            (!fixes.is_empty()).then(|| KeptFinding {
                range: published.range,
                diagnostic: published.clone(),
                fixes,
            })
        })
        .collect();
    KeptFixes { version, findings }
}

/// The kept fixes of the open documents.
#[derive(Default)]
pub(crate) struct Store {
    by_document: HashMap<Uri, KeptFixes>,
}

impl Store {
    pub(crate) fn set(&mut self, uri: &Uri, kept: KeptFixes) {
        if kept.findings.is_empty() {
            self.by_document.remove(uri);
        } else {
            self.by_document.insert(uri.clone(), kept);
        }
    }

    pub(crate) fn forget(&mut self, uri: &Uri) {
        self.by_document.remove(uri);
    }
}

/// Whether a finding's range touches the request range: they share a position,
/// or an empty one lies at an end of the other.
fn touches(finding: &lsp_types::Range, request: &lsp_types::Range) -> bool {
    finding.start <= request.end && request.start <= finding.end
}

/// The `quickfix` actions of the findings in the request range.
pub(crate) struct QuickFixProvider;

impl ActionProvider for QuickFixProvider {
    fn kinds(&self) -> Vec<CodeActionKind> {
        vec![CodeActionKind::QUICKFIX]
    }

    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered) {
        let Some(kept) = ctx.kept.filter(|_| ctx.features.diagnostics) else {
            return;
        };
        let request = lsp_types::Range {
            start: byte_to_position(&ctx.doc.rope, ctx.range.start, ctx.encoding),
            end: byte_to_position(&ctx.doc.rope, ctx.range.end, ctx.encoding),
        };
        for finding in &kept.findings {
            if !touches(&finding.range, &request) {
                continue;
            }
            for fix in &finding.fixes {
                out.actions.push(CodeAction {
                    title: fix.title.clone(),
                    kind: Some(CodeActionKind::QUICKFIX),
                    diagnostics: Some(vec![finding.diagnostic.clone()]),
                    is_preferred: fix.preferred.then_some(true),
                    edit: Some(workspace_edit(ctx, kept.version, fix)),
                    ..CodeAction::default()
                });
            }
        }
    }
}

/// The fix as a workspace edit: `documentChanges` with the version of the
/// analysed text when the client takes it, else `changes`.
fn workspace_edit(ctx: &ActionContext<'_>, version: i32, fix: &KeptFix) -> WorkspaceEdit {
    if ctx.document_changes {
        WorkspaceEdit {
            document_changes: Some(DocumentChanges::Edits(vec![TextDocumentEdit {
                text_document: OptionalVersionedTextDocumentIdentifier {
                    uri: ctx.uri.clone(),
                    version: Some(version),
                },
                edits: fix.edits.iter().cloned().map(OneOf::Left).collect(),
            }])),
            ..WorkspaceEdit::default()
        }
    } else {
        WorkspaceEdit {
            changes: Some(HashMap::from([(ctx.uri.clone(), fix.edits.clone())])),
            ..WorkspaceEdit::default()
        }
    }
}

impl Server<'_> {
    /// The fixes to offer for the current text of `uri`, when the server has
    /// the findings of that text. None when the version differs, when the
    /// document reads in the context of a root (an include file), or when the
    /// newest workspace pass shows that another unit includes the file. The
    /// pass is not waited for.
    pub(crate) fn kept_fixes(&self, uri: &Uri, version: i32) -> Option<&KeptFixes> {
        let kept = self.quick_fixes.by_document.get(uri)?;
        if kept.version != version || self.contexts.has_selection(uri) {
            return None;
        }
        let path = crate::uri_to_path(uri)?;
        let included =
            oxabl_daemon::methods::included_by_another_unit(&self.host, &self.session_root, &path);
        (included != Some(true)).then_some(kept)
    }
}
