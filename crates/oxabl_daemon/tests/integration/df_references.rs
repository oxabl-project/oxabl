//! The references of a table, a field and an index asked from a `.df` document
//! (`ReferenceQuery::Schema`), asked of the daemon in the process. The counts of
//! their lenses are in `df_lens_counts.rs`.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_daemon::references::{ReferenceAnswer, ReferenceQuery, answer_references};
use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{ClientKind, HandshakeRequest, method};
use oxabl_pipeline::schema_document::SchemaObject;
use serde_json::json;

const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 30\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n\
    ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n.\n";

const TOML: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n";

const A: &str = "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n\
    FOR EACH customer NO-LOCK USE-INDEX Region:\nEND.\n\
    FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustNa = \"x\".\n";
const B: &str = "{inc/rd.i}\n";
const RD: &str =
    "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Region.\nDISPLAY customer.CustNum.\n";
const D: &str = "FOR EACH ordhead NO-LOCK:\nEND.\n";
/// A field named at run time, and no other gap.
pub(super) const DYNAMIC_FIELD: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nFIND FIRST customer NO-LOCK.\n\
    h = BUFFER customer:HANDLE.\nDISPLAY h:BUFFER-FIELD(\"Region\"):BUFFER-VALUE.\n";
/// Names that cannot be a table of the schema: they make no gap.
pub(super) const NOT_A_TABLE: &str =
    "FIND FIRST widget NO-LOCK NO-ERROR.\nFIND FIRST otherdb.widget NO-LOCK NO-ERROR.\n";

pub(super) struct Daemon {
    pub(super) dispatch: Dispatch,
    pub(super) host: SessionHost,
    pub(super) client: ClientContext,
    pub(super) root: PathBuf,
}

impl Daemon {
    pub(super) fn start(root: &Path) -> Daemon {
        let dispatch = default_dispatch();
        let host = SessionHost::new();
        let mut client = ClientContext::default();
        dispatch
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
        let mut daemon = Daemon {
            dispatch,
            host,
            client,
            root: oxabl_common::canonical_path(root).unwrap(),
        };
        // A tool call installs the configuration that the search reads, as the
        // initialization of an editor does.
        daemon
            .dispatch
            .call(
                &daemon.host,
                &mut daemon.client,
                method::TOOL,
                json!({"tool": "check", "path": "src/a.p"}),
            )
            .unwrap();
        daemon
    }

    pub(super) fn query(&self, object: SchemaObject, include_declaration: bool) -> ReferenceAnswer {
        let query = ReferenceQuery::Schema {
            object,
            include_declaration,
            document: None::<(PathBuf, Arc<str>)>,
        };
        answer_references(
            &self.host,
            &self.root,
            &self.root.join("schema.df"),
            &query,
            &AtomicBool::new(false),
        )
        .expect("the search answers")
    }
}

pub(super) fn workspace(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix("dr-").tempdir().unwrap();
    let write = |name: &str, text: &str| {
        let path = dir.path().join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    };
    write("oxabl.toml", TOML);
    write("schema.df", DF);
    write("src/a.p", A);
    write("src/b.p", B);
    write("inc/rd.i", RD);
    write("src/d.p", D);
    for (name, text) in files {
        write(name, text);
    }
    dir
}

pub(super) fn field(name: &str) -> SchemaObject {
    SchemaObject::Field {
        table: "customer".into(),
        field: name.into(),
    }
}

pub(super) fn index(name: &str) -> SchemaObject {
    SchemaObject::Index {
        table: "customer".into(),
        index: name.into(),
    }
}

pub(super) fn table() -> SchemaObject {
    SchemaObject::Table {
        table: "customer".into(),
    }
}

/// The places of `answer` that are not in a `.df` file, as `(file, start, end)`.
pub(super) fn code_places(answer: &ReferenceAnswer) -> Vec<(PathBuf, u32, u32)> {
    let mut places: Vec<(PathBuf, u32, u32)> = answer
        .locations
        .iter()
        .filter(|target| target.path.extension().is_none_or(|ext| ext != "df"))
        .map(|target| {
            let span = target.span.expect("a use has a span");
            (target.path.clone(), span.start, span.end)
        })
        .collect();
    places.sort();
    places
}

#[test]
fn the_places_of_a_field_from_a_df_are_those_of_find_references_in_code() {
    let dir = workspace(&[]);
    let daemon = Daemon::start(dir.path());
    let answer = daemon.query(field("CustNum"), false);
    assert!(answer.resolved, "{answer:?}");
    assert!(answer.gaps.is_empty(), "{:?}", answer.gaps);
    let from_df = code_places(&answer);
    // `CustNum` is named in `a.p` and in the include `rd.i`.
    assert_eq!(from_df.len(), 2, "{from_df:?}");

    // The same places as find references gives from a use in code.
    let a = daemon.root.join("src/a.p");
    let at = u32::try_from(A.find("customer.CustNum").unwrap() + "customer.".len()).unwrap();
    let from_code = answer_references(
        &daemon.host,
        &daemon.root,
        &a,
        &ReferenceQuery::References {
            file: a.clone(),
            offset: at,
            include_declaration: false,
        },
        &AtomicBool::new(false),
    )
    .expect("the search answers");
    assert_eq!(code_places(&from_code), from_df);
}

#[test]
fn an_index_is_named_by_the_use_index_of_a_search() {
    let dir = workspace(&[]);
    let daemon = Daemon::start(dir.path());
    let answer = daemon.query(index("Region"), false);
    assert!(
        answer.resolved && answer.gaps.is_empty(),
        "{:?}",
        answer.gaps
    );
    let places = code_places(&answer);
    assert_eq!(places.len(), 1, "{places:?}");
    let text = answer.texts.get(&places[0].0).expect("the text of a.p");
    assert_eq!(&text[places[0].1 as usize..places[0].2 as usize], "Region");
    assert!(places[0].0.ends_with("src/a.p"));
    assert_eq!(
        places[0].1 as usize,
        A.find("USE-INDEX Region").unwrap() + "USE-INDEX ".len()
    );
}

#[test]
fn an_index_that_no_use_index_names_has_no_place_but_the_df() {
    let dir = workspace(&[]);
    let daemon = Daemon::start(dir.path());
    // `CustNum` is chosen by the equality of the first search, not named.
    let answer = daemon.query(index("CustNum"), false);
    assert!(answer.resolved);
    assert_eq!(code_places(&answer), []);
    // A search that chose it with no `USE-INDEX` is no name that is missing.
    assert!(answer.gaps.is_empty(), "{:?}", answer.gaps);
}

#[test]
fn the_df_files_place_the_declarations_and_the_other_names_of_an_object() {
    let dir = workspace(&[]);
    let daemon = Daemon::start(dir.path());
    let df = |answer: &ReferenceAnswer| -> Vec<u32> {
        let mut starts: Vec<u32> = answer
            .locations
            .iter()
            .filter(|target| target.path.ends_with("schema.df"))
            .map(|target| target.span.unwrap().start)
            .collect();
        starts.sort_unstable();
        starts
    };
    let at = |needle: &str, n: usize| {
        u32::try_from(DF.match_indices(needle).nth(n).unwrap().0).unwrap() + 1
    };
    // The field `CustNum` is declared once and named by the first `INDEX-FIELD`
    // of the index `CustNum` and by `CustNumRegion`... only the first here.
    let with = daemon.query(field("CustNum"), true);
    let without = daemon.query(field("CustNum"), false);
    assert_eq!(
        df(&with),
        [
            at("\"CustNum\" OF", 0),
            at("INDEX-FIELD \"CustNum\"", 0) + 12
        ]
    );
    assert_eq!(df(&without), [at("INDEX-FIELD \"CustNum\"", 0) + 12]);
    // A table is declared once and named by each `OF` and `ON`.
    let with = daemon.query(table(), true);
    let without = daemon.query(table(), false);
    assert_eq!(df(&with).len(), df(&without).len() + 1);
}

#[test]
fn a_name_the_schema_does_not_have_is_not_resolved() {
    let dir = workspace(&[]);
    let daemon = Daemon::start(dir.path());
    for object in [
        SchemaObject::Table {
            table: "nothing".into(),
        },
        field("Nothing"),
        index("Nothing"),
    ] {
        let answer = daemon.query(object.clone(), true);
        assert!(!answer.resolved, "{object:?}: {answer:?}");
        assert!(answer.locations.is_empty());
    }
}

#[test]
fn a_field_named_at_run_time_marks_the_references() {
    let dir = workspace(&[("src/dyn.p", DYNAMIC_FIELD)]);
    let daemon = Daemon::start(dir.path());
    for object in [table(), field("CustNum")] {
        let answer = daemon.query(object.clone(), false);
        let reasons: Vec<&str> = answer.gaps.iter().map(|gap| gap.reason.as_str()).collect();
        assert!(
            reasons.contains(&"a field is named at run time"),
            "{object:?}: {reasons:?}"
        );
        assert!(answer.gaps.iter().all(|gap| gap.standing));
    }
}

#[test]
fn a_name_that_cannot_be_a_table_makes_no_gap() {
    let dir = workspace(&[("src/widget.p", NOT_A_TABLE)]);
    let daemon = Daemon::start(dir.path());
    for object in [table(), field("CustNum")] {
        let answer = daemon.query(object.clone(), false);
        assert!(answer.gaps.is_empty(), "{object:?}: {:?}", answer.gaps);
    }
}

#[test]
fn an_abbreviated_use_is_one_place_in_the_references() {
    let reads = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\n";
    let dir = workspace(&[("src/short.p", reads)]);
    let daemon = Daemon::start(dir.path());
    let answer = daemon.query(field("CustName"), false);
    let places = code_places(&answer);
    let start = u32::try_from(reads.find("CustNa").unwrap()).unwrap();
    let mine: Vec<_> = places
        .iter()
        .filter(|(path, _, _)| path.ends_with("src/short.p"))
        .collect();
    // The name, and not also the whole `customer.CustNa`.
    assert_eq!(mine.len(), 1, "{places:?}");
    assert_eq!((mine[0].1, mine[0].2), (start, start + 6));
}

#[test]
fn a_use_index_that_cannot_be_placed_is_a_gap_and_one_that_can_is_not() {
    // The phrase is longer than the text that is read for a `USE-INDEX`.
    let filler = "customer.CustNum = 1 AND ".repeat(400);
    let long = format!(
        "FIND FIRST customer WHERE {filler}customer.CustNum = 2 USE-INDEX Region NO-LOCK.\n"
    );
    assert!(long.len() > 8192);
    let dir = workspace(&[("src/long.p", &long)]);
    let daemon = Daemon::start(dir.path());
    let answer = daemon.query(index("Region"), false);
    let reasons: Vec<&str> = answer.gaps.iter().map(|gap| gap.reason.as_str()).collect();
    assert!(
        reasons
            .iter()
            .any(|reason| reason.contains("cannot place the name")),
        "{reasons:?}"
    );
    // The search of `a.p` is still placed.
    assert_eq!(code_places(&answer).len(), 1, "{:?}", code_places(&answer));
}
