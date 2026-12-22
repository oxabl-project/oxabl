//! `oxabl/whatIf`, asked of the daemon in the process after the handshake.
//!
//! All fixtures are synthetic.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_daemon::what_if::answer_what_if;
use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{
    CONTRACT_VERSION, ClientKind, HandshakeRequest, ProposedFile, Sourced, WhatIfRequest,
    WhatIfResponse, method,
};
use serde_json::{Value, json};

const CUSTOMER: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n";

const ORDHEAD: &str = "ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n";

const SEQUENCES: &str = "ADD SEQUENCE \"Cust-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n\
    ADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n";

const TOML: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n";

/// The programs: each reads one thing that a case below changes.
const PROGRAMS: [(&str, &str); 8] = [
    // An index that a case drops.
    (
        "src/indexed.p",
        "FIND FIRST customer USE-INDEX CustNum NO-LOCK.\nMESSAGE customer.CustNum.\n",
    ),
    // The name of a field that a case drops.
    (
        "src/name.p",
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n",
    ),
    // An abbreviation that a new field makes ambiguous.
    (
        "src/short.p",
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNam.\n",
    ),
    // The type of a field that a case changes.
    (
        "src/number.p",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nFIND FIRST customer NO-LOCK.\ni = customer.CustNum.\nMESSAGE i.\n",
    ),
    // A table that a case renames.
    (
        "src/order.p",
        "FIND FIRST ordhead NO-LOCK.\nDISPLAY ordhead.OrdNum.\n",
    ),
    // A sequence that a case drops.
    (
        "src/seq.p",
        "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = NEXT-VALUE(Cust-Seq).\nMESSAGE i.\n",
    ),
    // A sequence that no case drops.
    (
        "src/other.p",
        "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = NEXT-VALUE(Order-Seq).\nMESSAGE i.\n",
    ),
    ("src/none.p", "MESSAGE \"nothing\".\n"),
];

struct Daemon {
    dispatch: Dispatch,
    host: SessionHost,
    client: ClientContext,
    root: PathBuf,
}

impl Daemon {
    fn start(root: &Path) -> Daemon {
        let dispatch = default_dispatch();
        let host = SessionHost::new();
        let mut client = ClientContext::default();
        let answer = dispatch
            .call(
                &host,
                &mut client,
                method::HANDSHAKE,
                serde_json::to_value(HandshakeRequest::new(
                    ClientKind::Editor,
                    root.to_string_lossy(),
                ))
                .unwrap(),
            )
            .expect("the handshake");
        assert_eq!(answer["contract_version"], json!(CONTRACT_VERSION));
        Daemon {
            dispatch,
            host,
            client,
            root: oxabl_common::canonical_path(root).unwrap(),
        }
    }

    fn ask(&mut self, request: &WhatIfRequest) -> Result<Sourced<WhatIfResponse>, String> {
        let answer = self.dispatch.call(
            &self.host,
            &mut self.client,
            method::WHAT_IF,
            serde_json::to_value(request).unwrap(),
        );
        match answer {
            Ok(value) => Ok(serde_json::from_value(value).unwrap()),
            Err(error) => Err(format!("{}: {}", error.code, error.message)),
        }
    }

    fn answer(&mut self, request: &WhatIfRequest) -> WhatIfResponse {
        match self.ask(request).expect("the request is served") {
            Sourced::Available { value } => value,
            Sourced::Unavailable { reason } => panic!("unavailable: {reason}"),
        }
    }

    fn schema_file(&self) -> PathBuf {
        self.root.join("schema.df")
    }

    /// A request that replaces `schema.df` with `text`.
    fn replacing(&self, text: &str) -> WhatIfRequest {
        WhatIfRequest {
            files: vec![ProposedFile {
                path: self.schema_file(),
                text: text.to_string(),
            }],
            ..WhatIfRequest::default()
        }
    }
}

fn df(parts: &[&str]) -> String {
    format!("{}.\n", parts.concat())
}

fn workspace() -> tempfile::TempDir {
    workspace_with(&[])
}

/// The workspace of the cases, with `extra` programs written too.
fn workspace_with(extra: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix("wi-").tempdir().unwrap();
    let write = |name: &str, text: &str| {
        let path = dir.path().join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    };
    write("oxabl.toml", TOML);
    write("schema.df", &df(&[CUSTOMER, ORDHEAD, SEQUENCES]));
    for (name, text) in PROGRAMS.iter().chain(extra) {
        write(name, text);
    }
    dir
}

fn file_name(path: &Path) -> String {
    path.file_name().unwrap().to_string_lossy().into_owned()
}

/// The names of the roots that were analysed, in order.
fn analysed(answer: &WhatIfResponse) -> Vec<String> {
    answer.files.iter().map(|f| file_name(&f.path)).collect()
}

/// The roots that got a finding, with the findings' messages.
fn added(answer: &WhatIfResponse) -> Vec<(String, Vec<String>)> {
    answer
        .files
        .iter()
        .filter(|file| !file.added.is_empty())
        .map(|file| {
            (
                file_name(&file.path),
                file.added.iter().map(|row| row.message.clone()).collect(),
            )
        })
        .collect()
}

#[test]
fn a_dropped_field_adds_a_finding_to_the_file_that_reads_it_only() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let without = CUSTOMER.replace(
        "ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n",
        "",
    );
    let request = daemon.replacing(&df(&[&without, ORDHEAD, SEQUENCES]));
    let answer = daemon.answer(&request);

    // The answer names the current schema, not the proposed one.
    assert!(answer.schema.loaded);
    assert_eq!(answer.schema.table_count, 2);
    assert_ne!(answer.schema.revision, 0);
    assert_eq!(answer.proposed.tables, 2);
    assert_eq!(answer.proposed.sequences, 2);
    assert!(
        answer.changes.iter().any(|row| row.object == "field"
            && row.name == "customer.CustName"
            && row.change == "removed"),
        "{:?}",
        answer.changes
    );
    let found = added(&answer);
    assert!(
        found
            .iter()
            .any(|(file, messages)| file == "name.p"
                && messages.iter().any(|m| m.contains("CustName"))),
        "{found:?}"
    );
    // `short.p` reads `CustNam`, an abbreviation of the dropped field.
    assert!(found.iter().any(|(file, _)| file == "short.p"), "{found:?}");
    // The files of the other table are not even analysed.
    assert!(
        !analysed(&answer).contains(&"order.p".to_string()),
        "{:?}",
        analysed(&answer)
    );
    assert_eq!(answer.affected as usize, answer.files.len());
    assert!(answer.not_analysed.is_empty());
}

#[test]
fn a_renamed_table_adds_a_finding_to_its_readers() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let renamed = ORDHEAD.replace("ordhead", "orderhead");
    let request = daemon.replacing(&df(&[CUSTOMER, &renamed, SEQUENCES]));
    let answer = daemon.answer(&request);
    let found = added(&answer);
    assert!(
        found.iter().any(|(file, _)| file == "order.p"),
        "a use of the old table name is a finding: {found:?}"
    );
    assert!(found.iter().all(|(file, _)| file == "order.p"), "{found:?}");
}

#[test]
fn a_changed_data_type_adds_a_finding_where_the_field_is_assigned() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let changed = CUSTOMER.replace(
        "\"CustNum\" OF \"customer\" AS integer",
        "\"CustNum\" OF \"customer\" AS character",
    );
    let request = daemon.replacing(&df(&[&changed, ORDHEAD, SEQUENCES]));
    let answer = daemon.answer(&request);
    assert!(
        answer.changes.iter().any(|row| row.object == "field"
            && row.change == "changed"
            && row
                .attributes
                .iter()
                .any(|a| a.contains("integer") || a.contains("character"))),
        "{:?}",
        answer.changes
    );
    let found = added(&answer);
    assert!(
        found.iter().any(|(file, _)| file == "number.p"),
        "{found:?}"
    );
}

#[test]
fn a_changed_data_type_lists_every_reader_of_the_field_as_not_known() {
    // The compiler refuses `customer.CustNum + "x"` after the change (step WI03),
    // and the type check does not see every expression: each program that reads
    // the field is not known to compile, whether or not a finding is new.
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let changed = CUSTOMER.replace(
        "\"CustNum\" OF \"customer\" AS integer",
        "\"CustNum\" OF \"customer\" AS character",
    );
    let request = daemon.replacing(&df(&[&changed, ORDHEAD, SEQUENCES]));
    let answer = daemon.answer(&request);
    let mut readers: Vec<String> = answer.dynamic.iter().map(|u| file_name(&u.root)).collect();
    readers.sort();
    // `indexed.p` and `number.p` read the field; `name.p` reads another field of
    // the table and `order.p` another table.
    assert_eq!(readers, ["indexed.p", "number.p"], "{:?}", answer.dynamic);
    for gap in &answer.dynamic {
        assert!(
            gap.reason.contains("customer.CustNum")
                && gap
                    .reason
                    .contains("the data type changes; oxabl does not type every expression"),
            "{}",
            gap.reason
        );
    }

    // Control: a change that keeps the data type lists no program.
    let relabelled = CUSTOMER.replace(
        "\"CustNum\" OF \"customer\" AS integer\n  ORDER 10",
        "\"CustNum\" OF \"customer\" AS integer\n  LABEL \"Number\"\n  ORDER 10",
    );
    let request = daemon.replacing(&df(&[&relabelled, ORDHEAD, SEQUENCES]));
    assert!(daemon.answer(&request).dynamic.is_empty());
}

#[test]
fn an_added_field_makes_an_abbreviated_use_ambiguous() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let with = CUSTOMER.replace(
        "ADD INDEX \"CustNum\"",
        "ADD FIELD \"CustNameAlt\" OF \"customer\" AS character\n  ORDER 30\n\n\
         ADD INDEX \"CustNum\"",
    );
    let request = daemon.replacing(&df(&[&with, ORDHEAD, SEQUENCES]));
    let answer = daemon.answer(&request);
    let found = added(&answer);
    assert!(
        found.iter().any(|(file, _)| file == "short.p"),
        "`customer.CustNam` is a prefix of two fields now: {found:?}"
    );
    // The full name is never ambiguous.
    assert!(!found.iter().any(|(file, _)| file == "name.p"), "{found:?}");
}

#[test]
fn a_dropped_sequence_adds_a_finding_to_its_readers_and_not_to_the_others() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let only_order = "ADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n";
    let request = daemon.replacing(&df(&[CUSTOMER, ORDHEAD, only_order]));
    let answer = daemon.answer(&request);
    let found = added(&answer);
    assert!(
        found.iter().any(|(file, _)| file == "seq.p"),
        "a read of a dropped sequence is a finding: {found:?}"
    );
    assert!(
        !analysed(&answer).contains(&"other.p".to_string()),
        "a plain read of another sequence is no dependent: {:?}",
        analysed(&answer)
    );
    assert!(answer.changes.iter().any(|row| row.object == "sequence"
        && row.name.eq_ignore_ascii_case("cust-seq")
        && row.change == "removed"));
}

#[test]
fn a_dynamic_sequence_call_is_a_gap_of_a_dropped_sequence_and_a_plain_one_is_not() {
    let only_order = "ADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n";
    // The sequence that a computed name reads is known only when the program runs.
    let dynamic = "DEFINE VARIABLE n AS CHARACTER NO-UNDO.\nDEFINE VARIABLE i AS INT64 NO-UNDO.\n\
        n = \"Cust-Seq\".\ni = DYNAMIC-NEXT-VALUE(n, \"db\").\nMESSAGE i.\n";
    let dir = workspace_with(&[("src/dynamic.p", dynamic)]);
    let mut daemon = Daemon::start(dir.path());
    let request = daemon.replacing(&df(&[CUSTOMER, ORDHEAD, only_order]));
    let answer = daemon.answer(&request);
    let gaps: Vec<String> = answer.dynamic.iter().map(|u| file_name(&u.root)).collect();
    assert_eq!(gaps, ["dynamic.p"], "{:?}", answer.dynamic);
    assert!(
        answer.dynamic[0].reason.contains("DYNAMIC"),
        "{:?}",
        answer.dynamic
    );

    // The control: the plain reads of the workspace make no gap.
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let request = daemon.replacing(&df(&[CUSTOMER, ORDHEAD, only_order]));
    let answer = daemon.answer(&request);
    assert!(answer.dynamic.is_empty(), "{:?}", answer.dynamic);
}

#[test]
fn a_change_that_breaks_nothing_adds_nothing() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let extra = "ADD TABLE \"zeta\"\n  AREA \"Data\"\n\n\
        ADD FIELD \"Zed\" OF \"zeta\" AS integer\n  ORDER 10\n\n";
    let request = daemon.replacing(&df(&[CUSTOMER, ORDHEAD, SEQUENCES, extra]));
    let answer = daemon.answer(&request);
    assert!(added(&answer).is_empty(), "{:?}", added(&answer));
    assert!(
        answer
            .files
            .iter()
            .all(|f| f.removed.is_empty() && f.failed.is_none()),
        "{:?}",
        answer.files
    );
    // The change itself is still listed.
    assert!(
        answer
            .changes
            .iter()
            .any(|row| row.object == "table" && row.name == "zeta" && row.change == "added")
    );
}

#[test]
fn a_delta_is_loaded_after_the_configured_files() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let request = WhatIfRequest {
        delta: Some("DROP FIELD \"CustName\" OF \"customer\"\n".to_string()),
        ..WhatIfRequest::default()
    };
    let answer = daemon.answer(&request);
    assert!(
        added(&answer).iter().any(|(file, _)| file == "name.p"),
        "{:?}",
        added(&answer)
    );
}

#[test]
fn a_proposal_that_does_not_load_is_unavailable() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    // A field of a table that no file declares.
    let request = WhatIfRequest {
        delta: Some("ADD FIELD \"X\" OF \"nosuchtable\" AS integer\n".to_string()),
        ..WhatIfRequest::default()
    };
    match daemon.ask(&request).expect("served") {
        Sourced::Unavailable { reason } => {
            assert!(reason.contains("does not load"), "{reason}")
        }
        Sourced::Available { value } => panic!("answered: {value:?}"),
    }
}

#[test]
fn a_directive_that_the_loader_does_not_apply_is_unavailable_and_not_no_change() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    // `CustNum` is in an index: the loader does not apply the drop (a warning),
    // so the proposed schema would be the current one and hide the change.
    let request = WhatIfRequest {
        delta: Some("DROP FIELD \"CustNum\" OF \"customer\"\n\n.\n".to_string()),
        ..WhatIfRequest::default()
    };
    match daemon.ask(&request).expect("served") {
        Sourced::Unavailable { reason } => {
            assert!(reason.contains("does not load"), "{reason}")
        }
        Sourced::Available { value } => panic!("answered: {value:?}"),
    }
    // Control: a drop that applies is answered.
    let request = WhatIfRequest {
        delta: Some("DROP FIELD \"CustName\" OF \"customer\"\n\n.\n".to_string()),
        ..WhatIfRequest::default()
    };
    assert!(!daemon.answer(&request).changes.is_empty());
}

#[test]
fn a_path_that_is_no_schema_file_is_invalid_params() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let request = WhatIfRequest {
        files: vec![ProposedFile {
            path: daemon.root.join("src/name.p"),
            text: String::new(),
        }],
        ..WhatIfRequest::default()
    };
    let error = daemon.ask(&request).expect_err("refused");
    assert!(error.starts_with("-32602"), "{error}");
    assert!(error.contains("not a configured schema file"), "{error}");
}

#[test]
fn the_limit_puts_the_other_roots_in_not_analysed() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let without = CUSTOMER.replace(
        "ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n",
        "",
    );
    let mut request = daemon.replacing(&df(&[&without, ORDHEAD, SEQUENCES]));
    let all = daemon.answer(&request);
    assert!(all.files.len() >= 3, "{:?}", analysed(&all));

    request.limit = Some(1);
    let answer = daemon.answer(&request);
    assert_eq!(answer.files.len(), 1);
    assert_eq!(answer.analysed, 1);
    assert_eq!(answer.affected as usize, all.files.len());
    assert_eq!(answer.not_analysed.len(), all.files.len() - 1);
    // A root over the limit is never also in `files`.
    for left in &answer.not_analysed {
        assert!(answer.files.iter().all(|f| &f.path != left));
    }
}

#[test]
fn a_cancelled_request_answers_nothing() {
    let dir = workspace();
    let daemon = Daemon::start(dir.path());
    let without = CUSTOMER.replace(
        "ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n",
        "",
    );
    let request = daemon.replacing(&df(&[&without, ORDHEAD, SEQUENCES]));
    let stop = AtomicBool::new(true);
    let answered = answer_what_if(&daemon.host, &daemon.root, &request, &stop).unwrap();
    assert!(answered.is_none());
    assert!(stop.load(Ordering::Relaxed));
}

#[test]
fn a_text_over_the_bound_is_invalid_params() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let request = WhatIfRequest {
        delta: Some("x".repeat(64 * 1024 * 1024 + 1)),
        ..WhatIfRequest::default()
    };
    let error = daemon.ask(&request).expect_err("refused");
    assert!(error.starts_with("-32602"), "{error}");
}

#[test]
fn a_workspace_with_no_schema_is_unavailable() {
    let dir = tempfile::Builder::new().prefix("wi-").tempdir().unwrap();
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    )
    .unwrap();
    fs::write(dir.path().join("a.p"), "MESSAGE \"x\".\n").unwrap();
    let mut daemon = Daemon::start(dir.path());
    match daemon.ask(&WhatIfRequest::default()).expect("served") {
        Sourced::Unavailable { reason } => assert!(reason.contains("no schema"), "{reason}"),
        Sourced::Available { .. } => panic!("answered"),
    }
}

#[test]
fn the_answer_serialises_with_camel_case_names() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.answer(&WhatIfRequest::default());
    let value: Value = serde_json::to_value(&answer).unwrap();
    for key in [
        "schema",
        "proposed",
        "freshness",
        "provenance",
        "changes",
        "changesTruncated",
        "files",
        "unanalysed",
        "dynamic",
        "notAnalysed",
        "affected",
        "analysed",
    ] {
        assert!(value.get(key).is_some(), "no `{key}` in {value}");
    }
    // A proposal that does not load is unavailable, so the answer has no list of
    // load problems that could never be filled.
    assert_eq!(value["proposed"], json!({"tables": 2, "sequences": 2}));
    // The schema is the current one: it is identified, and nothing changed.
    assert_eq!(value["schema"]["loaded"], json!(true));
    assert_eq!(value["changes"], json!([]));
    assert_eq!(value["files"], json!([]));
}

#[test]
fn a_dropped_index_is_listed_and_no_rule_reports_its_use_index() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let without = CUSTOMER.replace(
        "ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
         INDEX-FIELD \"CustNum\" ASCENDING\n\n",
        "",
    );
    let request = daemon.replacing(&df(&[&without, ORDHEAD, SEQUENCES]));
    let answer = daemon.answer(&request);
    assert!(
        answer
            .changes
            .iter()
            .any(|row| row.object == "index" && row.change == "removed"),
        "{:?}",
        answer.changes
    );
    // The reader of the index is analysed, because its table changed.
    assert!(analysed(&answer).contains(&"indexed.p".to_string()));
    // A known gap: the rules that run say nothing about a `USE-INDEX` of an
    // index that is gone, and the compiler refuses it (step WI06, error 229).
    assert!(added(&answer).is_empty(), "{:?}", added(&answer));
}

#[test]
fn a_changed_format_and_label_break_nothing() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let with = CUSTOMER.replace(
        "ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n",
        "ADD FIELD \"CustName\" OF \"customer\" AS character\n  FORMAT \"x(40)\"\n  \
         LABEL \"Name\"\n  ORDER 20\n",
    );
    let request = daemon.replacing(&df(&[&with, ORDHEAD, SEQUENCES]));
    let answer = daemon.answer(&request);
    assert!(
        answer
            .changes
            .iter()
            .any(|row| row.object == "field"
                && row.attributes.iter().any(|a| a.starts_with("LABEL"))),
        "{:?}",
        answer.changes
    );
    // The readers of the table are analysed, and no finding changes; the
    // compiler refuses none of them either (step WI07).
    assert!(analysed(&answer).contains(&"name.p".to_string()));
    assert!(
        answer
            .files
            .iter()
            .all(|f| f.added.is_empty() && f.removed.is_empty() && f.failed.is_none()),
        "{:?}",
        answer.files
    );
}

#[test]
fn a_new_table_reaches_a_name_with_no_statement_on_a_record() {
    let table = |name: &str| {
        format!(
            "ADD TABLE \"{name}\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"hk\" OF \"{name}\" AS character\n  ORDER 10\n\n"
        )
    };
    let dir = tempfile::Builder::new().prefix("wn-").tempdir().unwrap();
    let programs = [
        ("like.p", "DEFINE VARIABLE v LIKE acct.hk.\n"),
        (
            "param.p",
            "PROCEDURE p:\n  DEFINE PARAMETER BUFFER b FOR acct.\nEND PROCEDURE.\n",
        ),
        ("query.p", "DEFINE QUERY q FOR acct.\n"),
        ("source.p", "DEFINE DATA-SOURCE ds FOR acct.\n"),
        ("none.p", "MESSAGE \"nothing\".\n"),
    ];
    fs::write(dir.path().join("oxabl.toml"), TOML).unwrap();
    fs::write(dir.path().join("schema.df"), table("acct-hist")).unwrap();
    for (name, text) in programs {
        fs::write(dir.path().join(name), text).unwrap();
    }
    let mut daemon = Daemon::start(dir.path());
    let proposed = format!("{}{}", table("acct-hist"), table("acct-type"));
    let request = daemon.replacing(&proposed);
    let answer = daemon.answer(&request);
    let found: Vec<String> = answer
        .files
        .iter()
        .map(|file| {
            let path = file.path.strip_prefix(&daemon.root).unwrap_or(&file.path);
            path.to_string_lossy().replace('\\', "/")
        })
        .collect();
    assert_eq!(
        found,
        ["like.p", "param.p", "query.p", "source.p"],
        "{answer:?}"
    );
}

#[test]
fn a_dropped_table_reaches_a_name_with_no_statement_on_a_record() {
    let table = |name: &str| {
        format!(
            "ADD TABLE \"{name}\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"hk\" OF \"{name}\" AS character\n  ORDER 10\n\n"
        )
    };
    let dir = tempfile::Builder::new().prefix("wd-").tempdir().unwrap();
    let programs = [
        ("like.p", "DEFINE VARIABLE v LIKE acct.hk.\n"),
        ("on.p", "ON ASSIGN OF acct.hk DO:\n  MESSAGE 1.\nEND.\n"),
        (
            "param.p",
            "PROCEDURE p:\n  DEFINE PARAMETER BUFFER b FOR acct.\nEND PROCEDURE.\n",
        ),
        ("query.p", "DEFINE QUERY q FOR acct.\n"),
        ("source.p", "DEFINE DATA-SOURCE ds FOR acct.\n"),
        ("trigger.p", "TRIGGER PROCEDURE FOR WRITE OF acct.\n"),
        ("none.p", "MESSAGE \"nothing\".\n"),
    ];
    fs::write(dir.path().join("oxabl.toml"), TOML).unwrap();
    fs::write(dir.path().join("schema.df"), table("acct-hist")).unwrap();
    for (name, text) in programs {
        fs::write(dir.path().join(name), text).unwrap();
    }
    let mut daemon = Daemon::start(dir.path());
    let request = daemon.replacing(&table("keep"));
    let answer = daemon.answer(&request);
    let found: Vec<String> = answer
        .files
        .iter()
        .map(|file| {
            let path = file.path.strip_prefix(&daemon.root).unwrap_or(&file.path);
            path.to_string_lossy().replace('\\', "/")
        })
        .collect();
    assert_eq!(
        found,
        [
            "like.p",
            "on.p",
            "param.p",
            "query.p",
            "source.p",
            "trigger.p"
        ],
        "{answer:#?}"
    );
}
