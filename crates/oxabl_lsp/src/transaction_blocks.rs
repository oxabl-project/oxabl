//! `oxabl/transactionBlocks`: the transaction blocks and buffer scopes of an
//! open file (`docs/design/transaction-view.md`). The answer is the daemon's,
//! with each byte span as a range. The inlay hint worker computes it
//! (`crate::inlay_hint`).

use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{PositionEncodingKind, Range, TextDocumentIdentifier};
use oxabl_daemon_protocol::{ByteSpan, method};
use oxabl_pipeline::TransactionView;
use serde_json::{Value, json};

use crate::Server;
use crate::position::byte_to_position;

pub(crate) const METHOD: &str = method::TRANSACTION_BLOCKS;

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct Params {
    text_document: TextDocumentIdentifier,
}

impl Server<'_> {
    pub(crate) fn handle_transaction_blocks(&mut self, req: Request) -> anyhow::Result<()> {
        let refuse = |code: ErrorCode, why: &str| {
            Response::new_err(req.id.clone(), code as i32, format!("oxabl-lsp: {why}"))
        };
        let uri = match serde_json::from_value::<Params>(req.params) {
            Ok(params) => params.text_document.uri,
            Err(error) => {
                let response = refuse(ErrorCode::InvalidParams, &error.to_string());
                return self.respond(response);
            }
        };
        let path = crate::uri_to_path(&uri).filter(|path| {
            oxabl_workspace::is_root_file(path) || oxabl_workspace::is_include_fragment(path)
        });
        let Some(path) = path else {
            let response = refuse(ErrorCode::RequestFailed, "the file is not ABL source");
            return self.respond(response);
        };
        let Some(job) = self.database_job(req.id.clone(), &uri, path) else {
            let response = refuse(ErrorCode::RequestFailed, "the file is not open");
            return self.respond(response);
        };
        self.queue(job)
    }
}

/// `view` as the daemon answers it, with `range`, `headRange`,
/// `excludedRanges`, `causeRange` and the `uri` and `range` of `causeFile` in
/// place of the byte spans and the path.
pub(crate) fn render(
    view: &TransactionView,
    rope: &ropey::Rope,
    encoding: &PositionEncodingKind,
) -> Value {
    let wire = oxabl_daemon::transaction_blocks::response(view);
    let range = |span: ByteSpan| {
        json!(Range {
            start: byte_to_position(rope, span.start as usize, encoding),
            end: byte_to_position(rope, span.end as usize, encoding),
        })
    };
    let blocks: Vec<Value> = wire
        .blocks
        .iter()
        .zip(&view.blocks)
        .map(|(block, seen)| {
            let mut value = json!(block);
            if let Some(fields) = value.as_object_mut() {
                for span in ["span", "headSpan", "excludedSpans", "causeSpan"] {
                    fields.remove(span);
                }
                fields.insert("range".to_string(), range(block.span));
                fields.insert("headRange".to_string(), range(block.head_span));
                let excluded = block.excluded_spans.iter().copied().map(range);
                fields.insert("excludedRanges".to_string(), excluded.collect());
                fields.insert("causeRange".to_string(), json!(block.cause_span.map(range)));
                let elsewhere = seen.cause_file.as_ref().and_then(|place| {
                    let rope = ropey::Rope::from_str(&place.text);
                    let at = |byte: u32| byte_to_position(&rope, byte as usize, encoding);
                    Some(json!({
                        "uri": crate::path_to_uri(&place.path)?,
                        "range": Range { start: at(place.span.start), end: at(place.span.end) },
                    }))
                });
                fields.insert("causeFile".to_string(), json!(elsewhere));
            }
            value
        })
        .collect();
    json!({
        "blocks": blocks,
        "unknownScopes": wire.unknown_scopes,
        "incomplete": wire.incomplete,
    })
}
