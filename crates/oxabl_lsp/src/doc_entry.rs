//! `oxabl/docEntry`: the page of the Progress documentation that explains the
//! name at the cursor. The client opens its documentation view on the answer.
//! The answer names a page and holds no text of it. See
//! `docs/design/documentation-view.md`.

use lsp_server::{Request, RequestId, Response};
use lsp_types::TextDocumentPositionParams;
use oxabl_daemon::canonical_path;
use oxabl_daemon::db::NavigationQuery;
use oxabl_pipeline::{DocBundle, DocEntry, DocEntryKind, DocMemberKind};
use serde_json::{Value, json};

use crate::position::position_to_byte;
use crate::{Server, uri_to_path};

pub(crate) const METHOD: &str = "oxabl/docEntry";

impl Server<'_> {
    pub(crate) fn handle_doc_entry(&mut self, req: Request) -> anyhow::Result<()> {
        let params: TextDocumentPositionParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let uri = params.text_document.uri;
        let Some(path) = uri_to_path(&uri) else {
            return self.respond(invalid(req.id, &format!("{} is not a file", uri.as_str())));
        };
        let Some(document) = self.documents.get(&uri) else {
            return self.respond(invalid(req.id, &format!("{} is not open", uri.as_str())));
        };
        let Ok(offset) = u32::try_from(position_to_byte(
            &document.rope,
            params.position,
            &self.encoding,
        )) else {
            return self.respond(Response::new_ok(req.id, Value::Null));
        };
        let path = canonical_path(&path);
        let root = self
            .contexts
            .selected(&uri)
            .cloned()
            .unwrap_or_else(|| path.clone());
        let query = NavigationQuery::DocEntry { file: path, offset };
        self.spawn_navigation(req.id, root, None, None, query, |answer, _, _| {
            Ok(answer.doc_entry.as_ref().map_or(Value::Null, entry_json))
        })
    }
}

pub(crate) fn entry_json(entry: &DocEntry) -> Value {
    json!({
        "kind": match entry.kind {
            DocEntryKind::Statement => "statement",
            DocEntryKind::Function => "function",
            DocEntryKind::SystemHandle => "system-handle",
            DocEntryKind::Attribute => "attribute",
            DocEntryKind::Method => "method",
            DocEntryKind::Class => "class",
            DocEntryKind::Member => "member",
        },
        "title": entry.title,
        "bundle": match entry.bundle {
            DocBundle::Reference => "reference",
            DocBundle::ApiReference => "api-reference",
        },
        "page": entry.page,
        "member": entry.member.as_ref().map(|member| json!({
            "name": member.name,
            "kind": match member.kind {
                DocMemberKind::Method => "method",
                DocMemberKind::Property => "property",
                DocMemberKind::Event => "event",
            },
        })),
    })
}

fn invalid(id: RequestId, message: &str) -> Response {
    Response::new_err(
        id,
        lsp_server::ErrorCode::InvalidParams as i32,
        format!("oxabl-lsp: {message}"),
    )
}
