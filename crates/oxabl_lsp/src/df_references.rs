//! `textDocument/references` of a `.df` document: the uses in code of the table,
//! field or index whose name is at the cursor, and the names of the configured
//! `.df` files that name it (`docs/design/references.md`, "From a `.df`
//! document").
//!
//! The name at the cursor is `oxabl_pipeline::schema_document::object_at` over
//! the tree of the document. The search is `ReferenceQuery::Schema`, on a worker
//! thread as every references search. A sequence has no search yet and gets
//! `null`.

use std::sync::Arc;

use lsp_types::{ReferenceParams, Uri};
use oxabl_daemon::canonical_path;
use oxabl_daemon::references::{ReferenceQuery, answer_references};
use oxabl_pipeline::schema_document::{SchemaObject, object_at};
use serde_json::Value;

use crate::df_document::{DfAnswer, offset_of};
use crate::references::locations;
use crate::{Server, uri_to_path};

impl Server<'_> {
    /// The answer to a `textDocument/references` request about `uri`, a `.df`
    /// document. `None` waits for the parse of the document.
    pub(crate) fn df_references(
        &mut self,
        req: &lsp_server::Request,
        uri: &Uri,
    ) -> Option<DfAnswer> {
        let null = || Some(DfAnswer::Value(Value::Null));
        let Ok(params) = serde_json::from_value::<ReferenceParams>(req.params.clone()) else {
            return null();
        };
        let Some(document) = self.df.document(uri) else {
            return null();
        };
        let rope = document.rope.clone();
        let tree = match self.tree_for_request(uri) {
            Ok(tree) => tree,
            Err(reply) => return reply,
        };
        let Some(offset) = offset_of(&req.params, &rope, &self.encoding) else {
            return null();
        };
        let Some(object) = object_at(&tree, offset) else {
            return null();
        };
        let Some(path) = uri_to_path(uri).map(|path| canonical_path(&path)) else {
            return null();
        };
        if matches!(object, SchemaObject::Sequence { .. }) {
            return null();
        }
        let include_declaration = params.context.include_declaration;
        let spawned = self.spawn_answer(
            req.id.clone(),
            path,
            ("references", "references and calls"),
            move |host, session_root, root, cancel| {
                // The text of the document is what the editor holds, which the
                // disk may not.
                let text: Arc<str> = Arc::from(rope.to_string());
                let query = ReferenceQuery::Schema {
                    object,
                    include_declaration,
                    document: Some((root.to_path_buf(), text)),
                };
                answer_references(host, session_root, root, &query, cancel)
            },
            |answer| answer.gaps.clone(),
            |answer, encoding, uris| {
                if !answer.resolved {
                    return Ok((Value::Null, 0));
                }
                let wanted = answer.locations.len();
                let found = locations(answer, encoding, uris);
                let dropped = wanted - found.len();
                Ok((serde_json::to_value(found)?, dropped))
            },
        );
        // The worker answers; a connection that has gone has no use for more.
        spawned.ok().map(|()| DfAnswer::Deferred)
    }
}
