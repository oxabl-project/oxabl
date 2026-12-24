//! The `refactor.*` code actions. See `docs/design/refactorings.md`.

use std::sync::Arc;

use lsp_types::{CodeAction, CodeActionKind};
use oxabl_daemon::db::OverlayFs;
use oxabl_pipeline::LintPipeline;
use oxabl_pipeline::refactor::{Outcome, Refactoring, refactor};

use crate::code_action::{ActionContext, ActionProvider, Offered, Refusal, text_edits};

pub(crate) struct RefactorProvider;

impl ActionProvider for RefactorProvider {
    fn kinds(&self) -> Vec<CodeActionKind> {
        Refactoring::ALL
            .iter()
            .map(|r| CodeActionKind::new(r.kind()))
            .collect()
    }

    fn provide(&self, ctx: &ActionContext<'_>, out: &mut Offered) {
        // A light bulb request comes at each cursor move: no analysis for it.
        let Some((_, config, _, path, overlay, _)) = ctx.using.filter(|_| ctx.explicit) else {
            return;
        };
        let wanted: Vec<Refactoring> = Refactoring::ALL
            .into_iter()
            .filter(|r| ctx.wants(r.kind()))
            // Only a selection can be an expression.
            .filter(|&r| r != Refactoring::ExtractVariable || !ctx.range.is_empty())
            .collect();
        if wanted.is_empty() {
            return;
        }
        let fs = OverlayFs {
            overlay: overlay.clone(),
            inner: Arc::clone(&config.fs),
        };
        let run = LintPipeline::new(&config.pipeline, &fs).with_preprocess(config.preprocess);
        let text = ctx.doc.rope.to_string();
        let outcomes = match refactor(&run.with_file(path), &text, ctx.range.clone(), &wanted) {
            Ok(outcomes) => outcomes,
            Err(panic) => {
                out.refusals.push(Refusal {
                    message: format!("oxabl: a refactoring failed: {panic:?}"),
                    defect: true,
                });
                return;
            }
        };
        for (refactoring, outcome) in outcomes {
            match outcome {
                Outcome::NotHere => {}
                Outcome::Refused(reason) => out.refusals.push(Refusal {
                    message: format!("oxabl: {} was not offered: {reason}", refactoring.title()),
                    defect: false,
                }),
                Outcome::Edits(edits) => out.actions.push(CodeAction {
                    title: refactoring.title().to_string(),
                    kind: Some(CodeActionKind::new(refactoring.kind())),
                    edit: Some(ctx.workspace_edit(text_edits(ctx, edits))),
                    ..CodeAction::default()
                }),
            }
        }
    }
}
