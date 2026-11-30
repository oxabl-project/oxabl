//! `oxabl/tools` and `oxabl/tool`: the questions of a coding agent, for an editor's
//! language model tools.
//!
//! The editor's language client sends the same two requests that `oxabl mcp` sends
//! to the daemon, and the answers come from the same code (`oxabl_daemon::tools`),
//! so an agent that asks through the editor and one that asks through MCP get one
//! answer for one question. A call runs on a thread of its own, since a check of
//! the workspace takes seconds, and a failure or a panic is an error response.

use std::path::PathBuf;

use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use oxabl_daemon::SessionHost;

pub(crate) const LIST_METHOD: &str = "oxabl/tools";
pub(crate) const CALL_METHOD: &str = "oxabl/tool";

/// The tools and their schemas, in the shape of the Model Context Protocol.
pub(crate) fn list(id: RequestId) -> Response {
    Response::new_ok(id, oxabl_daemon::tools::descriptors())
}

/// Answer an `oxabl/tool` request on a worker thread. The response goes straight
/// to the client.
pub(crate) fn spawn(
    req: Request,
    host: SessionHost,
    root: PathBuf,
    sender: crossbeam_channel::Sender<Message>,
) {
    let id = req.id.clone();
    let params = req.params;
    let spawned = oxabl_common::stack::builder()
        .name("oxabl-tool".to_string())
        .spawn({
            let sender = sender.clone();
            let id = id.clone();
            move || {
                let response = answer(id, &host, &root, params);
                reply(&sender, response);
            }
        });
    if let Err(error) = spawned {
        reply(
            &sender,
            Response::new_err(
                id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: cannot start the tool call: {error}"),
            ),
        );
    }
}

/// Send `response`. A client that has gone away has nobody to answer, and its
/// connection ends the session on its own.
fn reply(sender: &crossbeam_channel::Sender<Message>, response: Response) {
    if sender.send(Message::Response(response)).is_err() {
        // The connection is closed: nothing to do.
    }
}

fn answer(
    id: RequestId,
    host: &SessionHost,
    root: &std::path::Path,
    params: serde_json::Value,
) -> Response {
    match oxabl_common::catch_panic(|| oxabl_daemon::tools::answer(host, root, params)) {
        Ok(Ok(result)) => Response::new_ok(id, result),
        Ok(Err(error)) => Response::new_err(id, error.code, error.message),
        Err(panic) => Response::new_err(
            id,
            ErrorCode::InternalError as i32,
            format!("oxabl-lsp: the tool call failed: {panic}"),
        ),
    }
}
