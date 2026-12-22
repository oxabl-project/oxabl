//! `oxabl/tools` and `oxabl/tool`: the questions of a coding agent, for an editor's
//! language model tools.
//!
//! The editor's language client sends the same two requests that `oxabl mcp` sends
//! to the daemon, and the answers come from the same code (`oxabl_daemon::tools`),
//! so an agent that asks through the editor and one that asks through MCP get one
//! answer for one question. A call runs on a thread of its own, since a check of
//! the workspace takes seconds, and a failure or a panic is an error response.
//!
//! An agent can run several calls at once and cancel one, so each call has a cancel
//! flag that `$/cancelRequest` and the end of the client set, and a workspace runs
//! at most [`MAX_RUNNING`] calls at a time: a call over the limit is refused, as a
//! compile view is. A call that walks the workspace reads its flag before each file.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, LazyLock, Mutex, PoisonError};

use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use oxabl_daemon::SessionHost;

pub(crate) const LIST_METHOD: &str = "oxabl/tools";
pub(crate) const CALL_METHOD: &str = "oxabl/tool";

/// How many calls of one workspace run at the same time. Each one can read every
/// file of the workspace.
pub(crate) const MAX_RUNNING: usize = 4;

/// The calls of one kind that run for each workspace root, in this process: the
/// clients of one daemon share them.
pub(crate) type Pool = LazyLock<Mutex<HashMap<PathBuf, usize>>>;

/// A pool with no call in it.
pub(crate) const fn pool() -> Pool {
    LazyLock::new(|| Mutex::new(HashMap::new()))
}

/// The tool calls.
static RUNNING: Pool = pool();

/// The calls of one client that have not answered yet, by request id, with the
/// flag that stops each.
#[derive(Clone, Default)]
pub(crate) struct Calls(Arc<Mutex<HashMap<RequestId, Arc<AtomicBool>>>>);

impl Calls {
    pub(crate) fn new() -> Calls {
        Calls::default()
    }

    /// Stops the call of request `id`, if it runs.
    pub(crate) fn cancel(&self, id: &RequestId) {
        if let Some(flag) = self.lock().get(id) {
            flag.store(true, Ordering::Relaxed);
        }
    }

    /// Stops every call of the client.
    pub(crate) fn cancel_all(&self) {
        for flag in self.lock().values() {
            flag.store(true, Ordering::Relaxed);
        }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, HashMap<RequestId, Arc<AtomicBool>>> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

/// One running call: a place of its workspace and an entry of its client. It
/// frees both when it is dropped, also when the call thread panics.
pub(crate) struct Running {
    pool: &'static Pool,
    root: PathBuf,
    id: RequestId,
    calls: Calls,
    pub(crate) cancel: Arc<AtomicBool>,
}

impl Running {
    /// Takes a place in `pool`, or `None` when the workspace runs the most it
    /// may. `site` names the bound that a test build's root path can lower.
    pub(crate) fn start(
        (pool, site): (&'static Pool, &str),
        root: &Path,
        id: &RequestId,
        calls: &Calls,
    ) -> Option<Running> {
        Self::start_most((pool, site, MAX_RUNNING), root, id, calls)
    }

    /// [`start`](Self::start) for a pool whose bound is `default` and not
    /// [`MAX_RUNNING`].
    pub(crate) fn start_most(
        (pool, site, default): (&'static Pool, &str, usize),
        root: &Path,
        id: &RequestId,
        calls: &Calls,
    ) -> Option<Running> {
        let most = oxabl_common::injected_bound(site, &root.to_string_lossy()).unwrap_or(default);
        let mut running = pool.lock().unwrap_or_else(PoisonError::into_inner);
        let count = running.entry(root.to_path_buf()).or_insert(0);
        if *count >= most {
            return None;
        }
        *count += 1;
        let cancel = Arc::new(AtomicBool::new(false));
        calls.lock().insert(id.clone(), Arc::clone(&cancel));
        Some(Running {
            pool,
            root: root.to_path_buf(),
            id: id.clone(),
            calls: calls.clone(),
            cancel,
        })
    }
}

impl Drop for Running {
    fn drop(&mut self) {
        self.calls.lock().remove(&self.id);
        let mut running = self.pool.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(count) = running.get_mut(&self.root) {
            *count = count.saturating_sub(1);
            if *count == 0 {
                running.remove(&self.root);
            }
        }
    }
}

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
    (calls, sender): (&Calls, crossbeam_channel::Sender<Message>),
) {
    let id = req.id.clone();
    let params = req.params;
    let Some(running) = Running::start((&RUNNING, "lsp.tool-calls"), &root, &id, calls) else {
        reply(
            &sender,
            Response::new_err(
                id,
                ErrorCode::RequestFailed as i32,
                "oxabl-lsp: this workspace runs the most tool calls it may at the same time; \
                 wait for one to end"
                    .to_string(),
            ),
        );
        return;
    };
    let spawned = oxabl_common::stack::builder()
        .name("oxabl-tool".to_string())
        .spawn({
            let sender = sender.clone();
            let id = id.clone();
            move || {
                let response = answer(id, &host, &root, params, &running.cancel);
                // Free the place before the answer, so a client that sends the
                // next call on the answer is not refused.
                drop(running);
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
        oxabl_daemon::stderr::log("oxabl-lsp: the client left before the tool call ended");
    }
}

fn answer(
    id: RequestId,
    host: &SessionHost,
    root: &Path,
    params: serde_json::Value,
    cancel: &AtomicBool,
) -> Response {
    let answered =
        oxabl_common::catch_panic(|| oxabl_daemon::tools::answer(host, root, params, cancel));
    // A call that ended because the client cancelled it has no answer to give,
    // whatever text the tool stopped with.
    if cancel.load(Ordering::Relaxed) {
        return Response::new_err(
            id,
            ErrorCode::RequestCanceled as i32,
            "oxabl-lsp: the tool call was cancelled".to_string(),
        );
    }
    match answered {
        Ok(Ok(result)) => Response::new_ok(id, result),
        Ok(Err(error)) => Response::new_err(id, error.code, error.message),
        Err(panic) => Response::new_err(
            id,
            ErrorCode::InternalError as i32,
            format!("oxabl-lsp: the tool call failed: {panic}"),
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn flag(running: &Running) -> bool {
        running.cancel.load(Ordering::Relaxed)
    }

    #[test]
    fn a_cancel_reaches_its_call_and_the_end_of_the_client_reaches_all() {
        let calls = Calls::new();
        let root = Path::new("/unit-test-root-for-cancels");
        let one = Running::start(
            (&RUNNING, "lsp.tool-calls"),
            root,
            &RequestId::from(1),
            &calls,
        )
        .unwrap();
        let two = Running::start(
            (&RUNNING, "lsp.tool-calls"),
            root,
            &RequestId::from(2),
            &calls,
        )
        .unwrap();
        calls.cancel(&RequestId::from(2));
        assert!(!flag(&one), "another call is not cancelled");
        assert!(flag(&two), "the call that was named is");
        calls.cancel_all();
        assert!(flag(&one));
        drop(two);
        // A call that ended is forgotten: a late cancel finds nobody.
        calls.cancel(&RequestId::from(2));
        assert_eq!(calls.lock().len(), 1);
        drop(one);
        assert!(calls.lock().is_empty());
    }

    #[test]
    fn a_workspace_runs_at_most_the_limit_and_a_dropped_call_frees_its_place() {
        let calls = Calls::new();
        let root = Path::new("/unit-test-root-for-limits");
        let running: Vec<Running> = (0..MAX_RUNNING)
            .map(|n| {
                Running::start(
                    (&RUNNING, "lsp.tool-calls"),
                    root,
                    &RequestId::from(n as i32),
                    &calls,
                )
                .unwrap()
            })
            .collect();
        assert!(
            Running::start(
                (&RUNNING, "lsp.tool-calls"),
                root,
                &RequestId::from(99),
                &calls
            )
            .is_none()
        );
        let other = Path::new("/unit-test-another-root");
        assert!(
            Running::start(
                (&RUNNING, "lsp.tool-calls"),
                other,
                &RequestId::from(100),
                &calls
            )
            .is_some()
        );
        drop(running);
        assert!(
            Running::start(
                (&RUNNING, "lsp.tool-calls"),
                root,
                &RequestId::from(101),
                &calls
            )
            .is_some()
        );
    }
}
