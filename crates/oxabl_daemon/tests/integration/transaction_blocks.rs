//! `oxabl/transactionBlocks`, asked of the daemon in the process after the
//! handshake: a file named by its path, byte spans in the answer.
//!
//! All fixtures are synthetic.

use std::fs;
use std::path::Path;

use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{
    ClientKind, HandshakeRequest, Sourced, TransactionBlockKind, TransactionBlocksRequest,
    TransactionBlocksResponse, method,
};

const SCHEMA: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 10\n\n";

const TOML: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n";

const PROGRAM: &str = "DO TRANSACTION:\n    CREATE customer.\nEND.\n";

struct Daemon {
    dispatch: Dispatch,
    host: SessionHost,
    client: ClientContext,
}

impl Daemon {
    fn start(root: &Path) -> Daemon {
        let mut daemon = Daemon {
            dispatch: default_dispatch(),
            host: SessionHost::new(),
            client: ClientContext::default(),
        };
        let request = HandshakeRequest::new(ClientKind::Editor, root.to_string_lossy());
        daemon
            .dispatch
            .call(
                &daemon.host,
                &mut daemon.client,
                method::HANDSHAKE,
                serde_json::to_value(request).unwrap(),
            )
            .expect("the handshake");
        daemon
    }

    fn ask(&mut self, path: &str) -> Sourced<TransactionBlocksResponse> {
        let request = TransactionBlocksRequest { path: path.into() };
        let answer = self
            .dispatch
            .call(
                &self.host,
                &mut self.client,
                method::TRANSACTION_BLOCKS,
                serde_json::to_value(request).unwrap(),
            )
            .expect("the request is served");
        serde_json::from_value(answer).unwrap()
    }
}

fn workspace(config: &str) -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix("tx-").tempdir().unwrap();
    for (name, text) in [
        ("oxabl.toml", config),
        ("schema.df", SCHEMA),
        ("one.p", PROGRAM),
        ("notes.txt", "not a program\n"),
    ] {
        fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

#[test]
fn a_file_named_by_its_path_answers_with_byte_spans() {
    let dir = workspace(TOML);
    let mut daemon = Daemon::start(dir.path());
    let Sourced::Available { value } = daemon.ask("one.p") else {
        panic!("the view is available");
    };
    let block = value
        .blocks
        .iter()
        .find(|b| b.kind == TransactionBlockKind::Explicit)
        .expect("the explicit block");
    let text = |start: u32, end: u32| &PROGRAM[start as usize..end as usize];
    assert_eq!(text(block.span.start, block.span.end), PROGRAM.trim_end());
    assert_eq!(
        text(block.head_span.start, block.head_span.end),
        "DO TRANSACTION"
    );
    assert_eq!(block.locks.len(), 1, "{:?}", block.locks);
    assert_eq!(block.locks[0].lock, "exclusive-lock");
}

#[test]
fn a_file_that_is_not_abl_source_has_no_view() {
    let dir = workspace(TOML);
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.ask("notes.txt");
    assert!(
        matches!(&answer, Sourced::Unavailable { reason } if reason.contains("not ABL source")),
        "{answer:?}"
    );
}

#[test]
fn diagnostics_off_gives_no_view_and_says_why() {
    let dir = workspace(&format!(
        "{TOML}[workspace.features]\ndiagnostics = false\n"
    ));
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.ask("one.p");
    assert!(
        matches!(&answer, Sourced::Unavailable { reason } if reason.contains("diagnostics")),
        "{answer:?}"
    );
}

#[test]
fn a_cause_that_an_include_writes_has_a_byte_span_of_the_include() {
    let dir = workspace(TOML);
    let include = "/* writes */\nCREATE customer.\n";
    fs::write(dir.path().join("add.i"), include).unwrap();
    fs::write(
        dir.path().join("two.p"),
        "REPEAT:\n    {add.i}\n    LEAVE.\nEND.\n",
    )
    .unwrap();
    let mut daemon = Daemon::start(dir.path());
    let Sourced::Available { value } = daemon.ask("two.p") else {
        panic!("the view is available");
    };
    let block = value
        .blocks
        .iter()
        .find(|b| b.kind == TransactionBlockKind::Implicit)
        .unwrap_or_else(|| panic!("{value:?}"));
    assert_eq!(block.cause_span, None);
    let place = block.cause_file.as_ref().expect("the cause is in add.i");
    assert!(place.path.ends_with("add.i"), "{place:?}");
    let written = &include[place.span.start as usize..place.span.end as usize];
    assert_eq!(written, "customer");
}
