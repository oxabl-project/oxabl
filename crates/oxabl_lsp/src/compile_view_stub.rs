//! `oxabl/compileView` and `oxabl/checkSyntax` where `oxabl build` does not
//! run: a request is an error that says why, and never an empty answer.

use anyhow::Result;
use lsp_server::{ErrorCode, Request, RequestId, Response};

use crate::Server;

pub(crate) const VIEW_METHOD: &str = "oxabl/compileView";
pub(crate) const SYNTAX_METHOD: &str = "oxabl/checkSyntax";
pub(crate) const COMMAND_METHOD: &str = "oxabl/compileCommand";

/// No compile runs here, so there is nothing to cancel.
#[derive(Clone)]
pub(crate) struct Views;

impl Views {
    pub(crate) fn new() -> Views {
        Views
    }

    pub(crate) fn cancel(&self, _id: &RequestId) {}

    pub(crate) fn cancel_all(&self) {}
}

impl Server<'_> {
    pub(crate) fn handle_compile_command(&mut self, req: Request) -> Result<()> {
        self.handle_compile_view(req)
    }

    pub(crate) fn handle_compile_view(&mut self, req: Request) -> Result<()> {
        self.respond(Response::new_err(
            req.id,
            ErrorCode::RequestFailed as i32,
            "oxabl-lsp: compile views need a Unix system; run oxabl in WSL".to_string(),
        ))
    }
}
