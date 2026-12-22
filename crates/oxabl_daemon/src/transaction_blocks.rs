//! `oxabl/transactionBlocks` (contract 12; `causeFile` is 13): the transaction blocks and buffer
//! scopes of one file (`docs/design/transaction-view.md`).

use std::path::Path;
use std::sync::atomic::AtomicBool;

use oxabl_daemon_protocol::{
    ByteSpan, FilePlace, Sourced, TableLock, TransactionBlock, TransactionBlockKind,
    TransactionBlocksRequest, TransactionBlocksResponse, UnknownScope, method,
};
use oxabl_pipeline::{HintKinds, TransactionView, ViewKind};

use crate::db::HintSource;
use crate::tools::unit::Unit;
use crate::{Dispatch, MethodError, SessionHost};

/// The view reads no hint.
pub const NO_HINTS: HintKinds = HintKinds {
    locks: false,
    index: false,
    scope: false,
    transactions: false,
};

/// Why a file has no view when its configuration turns diagnostics off.
pub const DIAGNOSTICS_OFF: &str = "`diagnostics` is off in `[workspace.features]`";

/// Register `oxabl/transactionBlocks` on `dispatch`.
pub fn register_transaction_blocks(dispatch: &mut Dispatch) {
    dispatch.register(method::TRANSACTION_BLOCKS, |host, context, params| {
        let request: TransactionBlocksRequest =
            serde_json::from_value(params).map_err(MethodError::invalid_params)?;
        let root = context.workspace_root()?.to_path_buf();
        let answer = answer(host, &root, &request)?;
        serde_json::to_value(answer).map_err(MethodError::internal)
    });
}

/// The answer for a file of the workspace, as an open buffer or the disk has
/// it. An include file is read alone.
fn answer(
    host: &SessionHost,
    root: &Path,
    request: &TransactionBlocksRequest,
) -> Result<Sourced<TransactionBlocksResponse>, MethodError> {
    let cancel = AtomicBool::new(false);
    let unit = Unit::open(host, root, &cancel).map_err(MethodError::invalid_request)?;
    let file = unit
        .file(&request.path.to_string_lossy())
        .map_err(MethodError::invalid_params)?;
    if !oxabl_workspace::is_root_file(&file) && !oxabl_workspace::is_include_fragment(&file) {
        return Ok(Sourced::unavailable("the file is not ABL source"));
    }
    let text = unit.read(&file).map_err(MethodError::invalid_params)?;
    let source = HintSource {
        config: unit.config.clone(),
        file,
        text,
        context: None,
    };
    if !source.enabled() {
        return Ok(Sourced::unavailable(DIAGNOSTICS_OFF));
    }
    let (_, view, _) = source.facts(NO_HINTS, None, true);
    Ok(Sourced::Available {
        value: response(&view),
    })
}

/// `view` in the types of the wire.
pub fn response(view: &TransactionView) -> TransactionBlocksResponse {
    let span = |s: oxabl_ast::Span| ByteSpan {
        start: s.start,
        end: s.end,
    };
    TransactionBlocksResponse {
        blocks: view
            .blocks
            .iter()
            .map(|b| TransactionBlock {
                kind: match b.kind {
                    ViewKind::Explicit => TransactionBlockKind::Explicit,
                    ViewKind::Implicit => TransactionBlockKind::Implicit,
                    ViewKind::ProcedureWide => TransactionBlockKind::ProcedureWide,
                    ViewKind::Subtransaction => TransactionBlockKind::Subtransaction,
                    ViewKind::Unknown => TransactionBlockKind::Unknown,
                    ViewKind::BufferScope => TransactionBlockKind::BufferScope,
                    ViewKind::TempTableBufferScope => TransactionBlockKind::TempTableBufferScope,
                },
                span: span(b.span),
                head_span: span(b.head),
                excluded_spans: b.excluded.iter().copied().map(span).collect(),
                label: b.label.clone(),
                reason: b.reason.clone(),
                in_transaction: b.in_transaction,
                cause_span: b.cause.map(span),
                cause_file: b.cause_file.as_ref().map(|place| FilePlace {
                    path: place.path.clone(),
                    span: span(place.span),
                }),
                parent: b.parent,
                locks: b
                    .locks
                    .iter()
                    .map(|(table, lock)| TableLock {
                        table: table.clone(),
                        lock: (*lock).to_string(),
                    })
                    .collect(),
                buffer: b.buffer.clone(),
                table: b.table.clone(),
            })
            .collect(),
        unknown_scopes: view
            .unknown_scopes
            .iter()
            .map(|s| UnknownScope {
                buffer: s.buffer.clone(),
                table: s.table.clone(),
                temp_table: s.temp_table,
                reason: s.reason.clone(),
            })
            .collect(),
        incomplete: view.incomplete.clone(),
    }
}
