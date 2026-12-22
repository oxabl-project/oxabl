//! `oxabl/transactionBlocks`: the transaction blocks and buffer scopes of an
//! open file (`docs/design/transaction-view.md`). The answer is the daemon's,
//! with each byte span as a range. The inlay hint worker computes it
//! (`crate::inlay_hint`).

use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{PositionEncodingKind, Range, TextDocumentIdentifier};
use oxabl_daemon::canonical_path;
use oxabl_daemon_protocol::{ByteSpan, method};
use oxabl_pipeline::TransactionView;
use serde_json::{Value, json};

use crate::Server;
use crate::position::byte_to_position;
use crate::uri::ClientUriMap;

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
    (encoding, uris): (&PositionEncodingKind, &ClientUriMap),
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
                        "uri": uris.uri_for_path(&canonical_path(&place.path))?,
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

#[cfg(test)]
mod tests {
    use std::path::{Path, PathBuf};
    use std::str::FromStr;

    use oxabl_ast::Span;
    use oxabl_pipeline::{ViewBlock, ViewKind, ViewPlace};

    use super::*;

    /// The Windows rules of the map, which run on every system.
    #[test]
    fn a_cause_file_goes_back_under_the_drive_that_the_client_uses() {
        let uris = ClientUriMap::with_windows_rules(true);
        let root = lsp_types::Uri::from_str("file:///z%3A").unwrap();
        uris.set_root(Path::new(r"\\fileserver\erp"), &root);
        let at = Span { start: 0, end: 1 };
        let cause_file = ViewPlace {
            path: PathBuf::from(r"\\fileserver\erp\upd.i"),
            span: at,
            text: "x".into(),
        };
        let block = ViewBlock {
            kind: ViewKind::Implicit,
            span: at,
            head: at,
            label: String::new(),
            reason: String::new(),
            in_transaction: true,
            cause: None,
            cause_file: Some(cause_file),
            parent: None,
            locks: Vec::new(),
            excluded: Vec::new(),
            buffer: None,
            table: None,
        };
        let view = TransactionView {
            blocks: vec![block],
            ..TransactionView::default()
        };
        let encoding = PositionEncodingKind::UTF16;
        let answer = render(&view, &ropey::Rope::new(), (&encoding, &uris));
        assert_eq!(
            answer["blocks"][0]["causeFile"]["uri"],
            json!("file:///z%3A/upd.i")
        );
    }
}
