//! `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage`, asked of the
//! daemon in the process after the handshake.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::AtomicBool;

use oxabl_daemon::references::{ReferenceQuery, answer_references};
use oxabl_daemon::usage::answer_table_usage;
use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{
    CONTRACT_VERSION, ClientKind, FieldUsageResponse, HandshakeRequest, IndexState,
    IndexUsageResponse, Sourced, TableUsageRequest, TableUsageResponse, method,
};
use serde_json::{Value, json};

const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 30\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n\
    ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD INDEX \"CustNumRegion\" ON \"customer\"\n  AREA \"Data\"\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n.\n";

const TOML: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n";

const A: &str = "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n\
    FOR EACH customer NO-LOCK BY customer.Region:\nEND.\n\
    FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustNa = \"x\".\n";
const B: &str = "{inc/rd.i}\n";
const RD: &str =
    "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Region.\nDISPLAY customer.CustNum.\n";
const C: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
    h:QUERY-PREPARE(\"FOR EACH customer\").\n";
const D: &str = "FOR EACH customer NO-LOCK:\nEND.\n";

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

    fn call<T: serde::de::DeserializeOwned>(&mut self, name: &str, params: Value) -> Sourced<T> {
        let answer = self
            .dispatch
            .call(&self.host, &mut self.client, name, params)
            .unwrap_or_else(|error| panic!("{name} failed: {error}"));
        serde_json::from_value(answer).unwrap()
    }

    fn table(&mut self, params: Value) -> TableUsageResponse {
        available(self.call(method::TABLE_USAGE, params))
    }

    fn field(&mut self, params: Value) -> FieldUsageResponse {
        available(self.call(method::FIELD_USAGE, params))
    }

    fn index(&mut self, params: Value) -> IndexUsageResponse {
        available(self.call(method::INDEX_USAGE, params))
    }

    fn error(&mut self, name: &str, params: Value) -> oxabl_daemon::MethodError {
        self.dispatch
            .call(&self.host, &mut self.client, name, params)
            .expect_err("the request is refused")
    }

    /// An editor holds `name` open with `text`.
    fn open(&self, name: &str, text: &str) {
        self.host.with(|sessions| {
            sessions.for_root(&self.root).set_buffer(
                name,
                text.to_string(),
                Some(self.root.join(name)),
            );
        });
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

fn available<T>(answer: Sourced<T>) -> T {
    match answer {
        Sourced::Available { value } => value,
        Sourced::Unavailable { reason } => panic!("unavailable: {reason}"),
    }
}

/// `path` with `/` between its parts, to compare with a literal on every system.
fn slashed(path: &Path) -> String {
    path.to_string_lossy().replace('\\', "/")
}

fn names(root: &Path, paths: impl IntoIterator<Item = PathBuf>) -> Vec<String> {
    let mut found: Vec<String> = paths
        .into_iter()
        .map(|path| slashed(path.strip_prefix(root).unwrap_or(&path)))
        .collect();
    found.sort();
    found
}

fn workspace() -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix("us-").tempdir().unwrap();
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
    write("src/c.p", C);
    write("src/d.p", D);
    dir
}

#[test]
fn the_contract_is_thirteen_at_the_handshake() {
    assert_eq!(CONTRACT_VERSION, 13);
    let dir = workspace();
    // `start` checks the version the daemon answers with.
    Daemon::start(dir.path());
}

#[test]
fn a_table_answer_names_each_unit_with_its_statements() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.table(json!({"table": "customer"}));
    assert_eq!(answer.table.as_deref(), Some("customer"));
    assert!(answer.schema.loaded);
    assert_eq!(answer.total_units, 3);
    let roots = names(
        &daemon.root,
        answer.units.iter().map(|unit| unit.root.clone()),
    );
    assert_eq!(roots, ["src/a.p", "src/b.p", "src/d.p"]);

    let a = &answer.units[0];
    assert_eq!(a.unit, "main");
    let operations: Vec<(&str, Option<&str>)> = a
        .effects
        .iter()
        .map(|effect| (effect.operation.as_str(), effect.lock.as_deref()))
        .collect();
    assert_eq!(
        operations,
        [
            ("read", Some("no-lock")),
            ("read", Some("no-lock")),
            ("read", Some("exclusive-lock")),
            ("update", None),
        ]
    );
    let first = a.effects[0]
        .access
        .as_ref()
        .expect("a search has an access");
    assert_eq!(first.kind, "index");
    assert_eq!(first.index.as_deref(), Some("CustNum"));
    assert_eq!(first.reason.as_deref(), Some("unique-equality"));
    assert_eq!(a.effects[0].read.as_deref(), Some("find"));
    assert_eq!(a.effects[0].shape, "once");
    assert_eq!(a.effects[0].place.span.start, 0);

    // The statement of `b.p` is written in the include.
    let b = &answer.units[1];
    assert!(b.effects[0].place.include, "{b:?}");
    assert!(b.effects[0].place.path.ends_with("inc/rd.i"), "{b:?}");
}

#[test]
fn each_answer_names_the_schema_it_was_read_under_and_the_state_of_its_pass() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let table = daemon.table(json!({"table": "customer"}));
    let field = daemon.field(json!({"table": "customer", "field": "Region"}));
    let index = daemon.index(json!({"table": "customer"}));
    let stamps = [
        (&table.schema, &table.freshness),
        (&field.schema, &field.freshness),
        (&index.schema, &index.freshness),
    ];
    for (schema, freshness) in stamps {
        assert!(schema.loaded, "{schema:?}");
        assert_eq!(schema.table_count, 2, "{schema:?}");
        assert_ne!(schema.revision, 0, "{schema:?}");
        assert_eq!(freshness.state, IndexState::Ready, "{freshness:?}");
        assert_eq!(freshness.unanalysed_files, 0, "{freshness:?}");
        // `a.p`, `b.p`, `c.p` and `d.p`: the include is no root.
        assert_eq!(freshness.indexed_files, 4, "{freshness:?}");
    }
    // One pass, one schema: the three answers agree.
    assert_eq!(table.schema, field.schema);
    assert_eq!(table.schema, index.schema);
    // The edit of a buffer makes another pass, and the answer says which
    // schema that pass read: the same one.
    daemon.open("src/d.p", "FOR EACH customer EXCLUSIVE-LOCK:\nEND.\n");
    let after = daemon.table(json!({"table": "customer"}));
    assert_eq!(after.schema, table.schema);
    assert_eq!(after.freshness.state, IndexState::Ready);
}

#[test]
fn a_dynamic_query_is_listed_as_unknown_and_never_as_a_use() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.table(json!({"table": "customer"}));
    assert!(
        answer
            .units
            .iter()
            .all(|unit| !unit.root.ends_with("src/c.p")),
        "{answer:?}"
    );
    let unknown: Vec<_> = answer
        .unknowns
        .iter()
        .map(|gap| {
            (
                gap.root.file_name().unwrap().to_string_lossy().into_owned(),
                gap.reason.as_str(),
            )
        })
        .collect();
    assert_eq!(unknown, [("c.p".to_string(), "dynamic")], "{answer:?}");
}

#[test]
fn a_table_name_resolves_as_the_schema_does() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let prefix = daemon.table(json!({"table": "CUST"}));
    assert_eq!(prefix.table.as_deref(), Some("customer"));
    assert_eq!(prefix.total_units, 3);
    let none = daemon.table(json!({"table": "nosuch"}));
    assert_eq!(none.table, None);
    assert!(none.units.is_empty());
}

#[test]
fn a_page_of_units_has_a_cursor_that_a_new_pass_makes_stale() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let first = daemon.table(json!({"table": "customer", "limit": 1}));
    assert_eq!(first.units.len(), 1);
    assert_eq!(first.total_units, 3);
    let cursor = first.next.clone().expect("more units follow");
    let second = daemon.table(json!({"table": "customer", "limit": 1, "cursor": cursor}));
    assert!(second.units[0].root.ends_with("src/b.p"), "{second:?}");

    // The editor saves another text of `a.p`: a new pass, so the cursor of the
    // old one cannot be read.
    daemon.open("src/a.p", "FIND FIRST customer NO-LOCK.\n");
    let error = daemon.error(
        method::TABLE_USAGE,
        json!({"table": "customer", "limit": 1, "cursor": cursor}),
    );
    assert_eq!(error.code, -32801, "{error:?}");
    assert!(error.message.contains("ask again without a cursor"));
    let again = daemon.table(json!({"table": "customer", "limit": 1}));
    assert_eq!(again.total_units, 3);

    let malformed = daemon.error(
        method::TABLE_USAGE,
        json!({"table": "customer", "cursor": "later"}),
    );
    assert_eq!(malformed.code, -32602);
}

#[test]
fn a_session_that_never_asks_keeps_no_usage_and_one_that_asks_keeps_it_across_edits() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    daemon
        .dispatch
        .call(&daemon.host, &mut daemon.client, method::REINDEX, json!({}))
        .expect("a pass runs");
    // The pass of a session that did not ask has no rows.
    assert_eq!(
        oxabl_daemon::usage::stored_usage_rows(&daemon.host, &daemon.root),
        None
    );
    daemon.table(json!({"table": "customer"}));
    let rows = oxabl_daemon::usage::stored_usage_rows(&daemon.host, &daemon.root);
    assert!(rows.is_some_and(|rows| rows > 0), "{rows:?}");
    // An edit of one file keeps the rows: the next pass is incremental.
    daemon.open("src/d.p", "FOR EACH customer EXCLUSIVE-LOCK:\nEND.\n");
    let after = daemon.table(json!({"table": "customer"}));
    let d = after
        .units
        .iter()
        .find(|unit| unit.root.ends_with("src/d.p"))
        .expect("d.p still reads the table");
    assert_eq!(d.effects[0].lock.as_deref(), Some("exclusive-lock"));
    assert!(oxabl_daemon::usage::stored_usage_rows(&daemon.host, &daemon.root).is_some());
}

#[test]
fn a_field_answer_lists_each_use_with_its_flags() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let name = daemon.field(json!({"table": "customer", "field": "CustName"}));
    assert_eq!(name.field.as_deref(), Some("CustName"));
    assert_eq!(name.rows.len(), 1, "{name:?}");
    let row = &name.rows[0];
    assert!(row.write && row.abbreviated && !row.whole_record, "{row:?}");
    assert_eq!(row.written, "CustNa");
    assert!(row.root.ends_with("src/a.p"));
    assert_eq!(
        &A[row.place.span.start as usize..row.place.span.end as usize],
        "CustNa"
    );

    let region = daemon.field(json!({"table": "customer", "field": "Region"}));
    let places: Vec<(String, bool)> = region
        .rows
        .iter()
        .map(|row| {
            (
                row.place
                    .path
                    .file_name()
                    .unwrap()
                    .to_string_lossy()
                    .into_owned(),
                row.place.include,
            )
        })
        .collect();
    assert_eq!(
        places,
        [("a.p".to_string(), false), ("rd.i".to_string(), true)],
        "{region:?}"
    );
    assert!(!region.rows[0].write && !region.rows[0].abbreviated);
    // A dynamic query can use any field: the gap names it, and no row.
    assert!(
        region.gaps.iter().any(|gap| gap.contains("c.p")),
        "{:?}",
        region.gaps
    );
}

#[test]
fn a_field_name_is_read_as_the_table_reads_it() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let prefix = daemon.field(json!({"table": "customer", "field": "regi"}));
    assert_eq!(prefix.field.as_deref(), Some("Region"));
    let none = daemon.field(json!({"table": "customer", "field": "nosuch"}));
    assert_eq!(
        (none.table.as_deref(), none.field),
        (Some("customer"), None)
    );
    // `Cust` is a prefix of two fields: it names none.
    let ambiguous = daemon.field(json!({"table": "customer", "field": "Cust"}));
    assert_eq!(ambiguous.field, None);
}

#[test]
fn a_page_of_field_rows_has_a_cursor() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let first = daemon.field(json!({"table": "customer", "field": "Region", "limit": 1}));
    assert_eq!((first.rows.len(), first.total_rows), (1, 2));
    let cursor = first.next.expect("one more row");
    let rest =
        daemon.field(json!({"table": "customer", "field": "Region", "limit": 1, "cursor": cursor}));
    assert!(
        rest.rows[0].place.include && rest.next.is_none(),
        "{rest:?}"
    );
}

#[test]
fn the_index_answer_counts_the_searches_that_chose_each_index() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.index(json!({"table": "customer"}));
    let row = |name: &str| answer.indexes.iter().find(|row| row.name == name).unwrap();
    // `a.p` finds by `CustNum` and sorts by `Region`; the two other searches on
    // `CustNum` read the primary index whole.
    assert_eq!(row("CustNum").searches, 4, "{answer:?}");
    assert_eq!(row("CustNum").whole, 3);
    assert_eq!(row("Region").searches, 1);
    assert!(!row("CustNum").unused && !row("Region").unused);
    // No known search chose `CustNumRegion`, and the dynamic query of `c.p`
    // can have: its use is not known.
    assert!(!row("CustNumRegion").unused && row("CustNumRegion").use_unknown);
    assert!(!row("CustNum").use_unknown && !row("Region").use_unknown);
    assert!(answer.indexes.iter().all(|row| row.redundant_to.is_none()));
    let whole: Vec<_> = answer
        .searches
        .iter()
        .filter(|search| search.access.whole)
        .map(|search| {
            search
                .root
                .file_name()
                .unwrap()
                .to_string_lossy()
                .into_owned()
        })
        .collect();
    assert!(whole.contains(&"d.p".to_string()), "{whole:?}");
    // The dynamic query is no search of any index, and is listed apart.
    assert!(answer.searches.iter().all(|s| !s.root.ends_with("src/c.p")));
    assert!(
        answer.unknown.iter().any(|s| s.root.ends_with("src/c.p")),
        "{answer:?}"
    );
    assert!(!answer.truncated);
}

#[test]
fn the_units_of_the_table_answer_are_the_routines_of_the_effects_tool() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let usage = daemon.table(json!({"table": "customer"}));
    let from_usage: std::collections::BTreeSet<(String, String)> = usage
        .units
        .iter()
        .flat_map(|unit| {
            let root = daemon.root.clone();
            unit.effects.iter().map(move |effect| {
                let shown = effect
                    .place
                    .path
                    .strip_prefix(&root)
                    .unwrap()
                    .to_string_lossy()
                    .into_owned();
                (shown, unit.unit.clone())
            })
        })
        .collect();
    let tool = daemon
        .dispatch
        .call(
            &daemon.host,
            &mut daemon.client,
            method::TOOL,
            json!({"tool": "effects", "table": "customer"}),
        )
        .unwrap();
    let text = tool["text"].as_str().unwrap();
    let from_tool: std::collections::BTreeSet<(String, String)> = text
        .lines()
        .filter_map(|line| {
            let (place, rest) = line.split_once("  ")?;
            let (routine, _) = rest.split_once(": ")?;
            let (file, _) = place.rsplit_once(':')?;
            Some((file.to_string(), routine.to_string()))
        })
        .collect();
    assert_eq!(from_usage, from_tool, "{text}");
    assert!(
        from_usage
            .iter()
            .any(|(file, routine)| slashed(Path::new(file)) == "inc/rd.i" && routine == "main"),
        "{from_usage:?}"
    );
}

#[test]
fn the_rows_of_a_field_are_the_places_that_find_references_gives() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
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
    let a = daemon.path("src/a.p");
    daemon.open("src/a.p", A);
    // `CustNum` is named in `a.p` and in the include `rd.i`; no statement that
    // the references search cannot read names it.
    let at = u32::try_from(A.find("customer.CustNum").unwrap() + "customer.".len()).unwrap();
    let query = ReferenceQuery::References {
        file: a.clone(),
        offset: at,
        include_declaration: false,
    };
    let found = answer_references(
        &daemon.host,
        &daemon.root,
        &a,
        &query,
        &AtomicBool::new(false),
    )
    .expect("the search answers");
    assert!(found.resolved && found.gaps.is_empty(), "{:?}", found.gaps);
    let mut from_references: Vec<(PathBuf, u32, u32)> = found
        .locations
        .iter()
        .map(|target| {
            let span = target.span.expect("a use has a span");
            (target.path.clone(), span.start, span.end)
        })
        .collect();
    from_references.sort();

    let usage = daemon.field(json!({"table": "customer", "field": "CustNum"}));
    let mut from_usage: Vec<(PathBuf, u32, u32)> = usage
        .rows
        .iter()
        .map(|row| {
            (
                row.place.path.clone(),
                row.place.span.start,
                row.place.span.end,
            )
        })
        .collect();
    from_usage.sort();
    assert_eq!(from_usage, from_references);
    assert!(
        from_usage
            .iter()
            .any(|(path, _, _)| path.ends_with("inc/rd.i"))
    );
}

#[test]
fn the_lens_count_of_a_field_is_the_places_of_its_references_search_from_the_df() {
    use oxabl_pipeline::schema_document::{GapSummary, SchemaObject, object_use};
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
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
    let object = SchemaObject::Field {
        table: "customer".into(),
        field: "CustNum".into(),
    };
    let found = answer_references(
        &daemon.host,
        &daemon.root,
        &daemon.path("schema.df"),
        &ReferenceQuery::Schema {
            object: object.clone(),
            include_declaration: false,
            document: None,
        },
        &AtomicBool::new(false),
    )
    .expect("the search answers");
    let mut from_references: Vec<(PathBuf, u32, u32)> = found
        .locations
        .iter()
        .filter(|target| target.path.extension().is_none_or(|ext| ext != "df"))
        .map(|target| {
            let span = target.span.expect("a use has a span");
            (target.path.clone(), span.start, span.end)
        })
        .collect();
    from_references.sort();

    oxabl_daemon::usage::wait_for_index(&daemon.host, &daemon.root, &|| false).expect("usage");
    let latest = oxabl_daemon::usage::latest(&daemon.host, &daemon.root).expect("a pass");
    let gaps = GapSummary::of(latest.index());
    let lens = object_use(latest.index(), latest.schema(), &gaps, &object).expect("the field");
    assert_eq!(usize::try_from(lens.count).unwrap(), from_references.len());
    let mut from_lens: Vec<(PathBuf, u32, u32)> = lens
        .places
        .iter()
        .map(|place| (place.path.clone(), place.start, place.end))
        .collect();
    from_lens.sort();
    assert_eq!(from_lens, from_references);
    // `c.p` runs a query that is made at run time: the count is a lower bound.
    assert!(!lens.incomplete.is_empty());
}

#[test]
fn a_cancelled_request_answers_nothing_and_the_pass_goes_on() {
    let dir = workspace();
    let daemon = Daemon::start(dir.path());
    let cancelled = AtomicBool::new(true);
    let request: TableUsageRequest = serde_json::from_value(json!({"table": "customer"})).unwrap();
    let answer = answer_table_usage(&daemon.host, &daemon.root, &request, &cancelled).unwrap();
    assert!(answer.is_none());
    let live = AtomicBool::new(false);
    let answer = answer_table_usage(&daemon.host, &daemon.root, &request, &live)
        .unwrap()
        .expect("an answer");
    assert_eq!(available(answer).total_units, 3);
}

#[test]
fn a_workspace_with_no_schema_says_so() {
    let dir = tempfile::Builder::new().prefix("us-").tempdir().unwrap();
    fs::write(dir.path().join("oxabl.toml"), "[workspace]\nname = \"p\"\n").unwrap();
    fs::write(dir.path().join("a.p"), "DISPLAY 1.\n").unwrap();
    let mut daemon = Daemon::start(dir.path());
    for (name, params) in [
        (method::TABLE_USAGE, json!({"table": "customer"})),
        (
            method::FIELD_USAGE,
            json!({"table": "customer", "field": "f"}),
        ),
        (method::INDEX_USAGE, json!({"table": "customer"})),
    ] {
        let answer: Sourced<Value> = daemon.call(name, params);
        assert_eq!(answer.reason(), Some("no schema is loaded"), "{name}");
    }
}

#[test]
fn an_index_is_unused_when_every_search_of_the_workspace_is_known() {
    let dir = workspace();
    fs::remove_file(dir.path().join("src/c.p")).unwrap();
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.index(json!({"table": "customer"}));
    let row = answer
        .indexes
        .iter()
        .find(|row| row.name == "CustNumRegion")
        .unwrap();
    assert!(row.unused && !row.use_unknown, "{answer:?}");
}

#[test]
fn two_requests_that_race_for_the_index_of_a_pass_collect_its_parts_once() {
    let dir = workspace();
    // The build of the index waits 1.5 s: the second request arrives during it.
    fs::write(
        dir.path().join("oxabl-relations.toml"),
        "# OXABL-TEST-HOLD:daemon.usage-index@1500\n",
    )
    .unwrap();
    let daemon = Daemon::start(dir.path());
    let request: TableUsageRequest = serde_json::from_value(json!({"table": "customer"})).unwrap();
    let ask = || {
        let (host, root, request) = (daemon.host.clone(), daemon.root.clone(), request.clone());
        std::thread::spawn(move || {
            answer_table_usage(&host, &root, &request, &AtomicBool::new(false))
                .unwrap()
                .expect("an answer")
        })
    };
    let first = ask();
    // Some thread (the first request, or the job of the pass) is in the build.
    let limit = std::time::Instant::now() + std::time::Duration::from_secs(30);
    while !oxabl_daemon::usage::job_stats(&daemon.host, &daemon.root)
        .is_some_and(|stats| stats.inputs_collected > 0)
    {
        assert!(std::time::Instant::now() < limit, "no build started");
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
    let second = ask();
    assert_eq!(available(first.join().unwrap()).total_units, 3);
    assert_eq!(available(second.join().unwrap()).total_units, 3);
    let stats = oxabl_daemon::usage::job_stats(&daemon.host, &daemon.root).unwrap();
    assert_eq!(stats.inputs_collected, 1, "{stats:?}");
}

#[test]
fn a_pass_without_usage_that_ends_after_a_request_asked_for_it_is_not_the_answer() {
    let dir = workspace();
    // The first pass has no usage rows and waits at this file.
    fs::write(
        dir.path().join("src/slow.p"),
        "/* OXABL-TEST-HOLD:daemon.pass-file@1500 */\nDISPLAY 1.\n",
    )
    .unwrap();
    let mut daemon = Daemon::start(dir.path());
    let first = {
        let (host, root) = (daemon.host.clone(), daemon.root.clone());
        std::thread::spawn(move || oxabl_daemon::methods::reference_graph(&host, &root))
    };
    let limit = std::time::Instant::now() + std::time::Duration::from_secs(30);
    while !oxabl_daemon::usage::pass_running(&daemon.host, &daemon.root) {
        assert!(std::time::Instant::now() < limit, "no pass started");
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
    // A usage request comes while that pass runs and waits for it.
    let request: TableUsageRequest = serde_json::from_value(json!({"table": "customer"})).unwrap();
    let asking = {
        let (host, root, request) = (daemon.host.clone(), daemon.root.clone(), request.clone());
        std::thread::spawn(move || {
            answer_table_usage(&host, &root, &request, &AtomicBool::new(false))
                .unwrap()
                .expect("an answer")
        })
    };
    while !oxabl_daemon::usage::usage_wanted(&daemon.host, &daemon.root) {
        assert!(std::time::Instant::now() < limit, "no request asked");
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
    // The buffers move in a way that the running pass reads the same: an open
    // of a file with its disk text.
    daemon.open("src/d.p", D);
    let _ = first.join().unwrap();
    let answer = asking.join().unwrap();
    assert_eq!(available(answer).total_units, 3);
    // Asking again gets the rows too, not the pass that kept none.
    assert_eq!(daemon.table(json!({"table": "customer"})).total_units, 3);
}

#[test]
fn a_cancelled_request_does_not_wait_for_the_build_of_the_index() {
    let dir = workspace();
    // The build of the index is held for 6 s by one request. A second request
    // that is cancelled while it waits for that build answers at once, with
    // no answer, and the first request still gets its own.
    fs::write(
        dir.path().join("oxabl-relations.toml"),
        "# OXABL-TEST-HOLD:daemon.usage-index@6000\n",
    )
    .unwrap();
    let daemon = Daemon::start(dir.path());
    let request: TableUsageRequest = serde_json::from_value(json!({"table": "customer"})).unwrap();
    let first = {
        let (host, root, request) = (daemon.host.clone(), daemon.root.clone(), request.clone());
        std::thread::spawn(move || {
            answer_table_usage(&host, &root, &request, &AtomicBool::new(false))
                .unwrap()
                .expect("an answer")
        })
    };
    let limit = std::time::Instant::now() + std::time::Duration::from_secs(30);
    while !oxabl_daemon::usage::job_stats(&daemon.host, &daemon.root)
        .is_some_and(|stats| stats.inputs_collected > 0)
    {
        assert!(std::time::Instant::now() < limit, "no build started");
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
    let cancel = std::sync::Arc::new(AtomicBool::new(false));
    let second = {
        let (host, root, request) = (daemon.host.clone(), daemon.root.clone(), request.clone());
        let cancel = std::sync::Arc::clone(&cancel);
        std::thread::spawn(move || answer_table_usage(&host, &root, &request, &cancel).unwrap())
    };
    // The second request waits for the build that the first one holds.
    while oxabl_daemon::usage::job_stats(&daemon.host, &daemon.root)
        .unwrap()
        .index_waits
        == 0
    {
        assert!(std::time::Instant::now() < limit, "no request waited");
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
    cancel.store(true, std::sync::atomic::Ordering::Relaxed);
    // The held build is still on when the cancelled request has ended.
    let answer = second.join().unwrap();
    assert!(answer.is_none(), "a cancelled request answered");
    assert!(
        !oxabl_daemon::usage::job_stats(&daemon.host, &daemon.root)
            .unwrap()
            .index_built,
        "the build ended before the cancelled request did"
    );
    assert_eq!(available(first.join().unwrap()).total_units, 3);
}

/// Programs that name `acct-hist` as `acct`, or its field `hk`, with no
/// statement on a record.
const NAMING: [(&str, &str); 6] = [
    ("src/like.p", "DEFINE VARIABLE v LIKE acct.hk.\n"),
    ("src/on.p", "ON ASSIGN OF acct.hk DO:\n  MESSAGE 1.\nEND.\n"),
    (
        "src/param.p",
        "PROCEDURE p:\n  DEFINE PARAMETER BUFFER b FOR acct.\nEND PROCEDURE.\n",
    ),
    ("src/query.p", "DEFINE QUERY q FOR acct.\n"),
    ("src/source.p", "DEFINE DATA-SOURCE ds FOR acct.\n"),
    ("src/trigger.p", "TRIGGER PROCEDURE FOR WRITE OF acct.\n"),
];

fn naming_workspace() -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix("un-").tempdir().unwrap();
    fs::create_dir_all(dir.path().join("src")).unwrap();
    fs::write(dir.path().join("oxabl.toml"), TOML).unwrap();
    let schema = "ADD TABLE \"acct-hist\"\n  AREA \"Data\"\n\n\
        ADD FIELD \"hk\" OF \"acct-hist\" AS character\n  ORDER 10\n\n.\n";
    fs::write(dir.path().join("schema.df"), schema).unwrap();
    for (name, text) in NAMING {
        fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

#[test]
fn a_name_with_no_statement_on_a_record_is_a_use_in_the_usage_requests() {
    let dir = naming_workspace();
    let mut daemon = Daemon::start(dir.path());
    let table = daemon.table(json!({"table": "acct-hist"}));
    let rows: Vec<(String, &str)> = table
        .units
        .iter()
        .flat_map(|unit| {
            let root = names(&daemon.root, [unit.root.clone()]).remove(0);
            unit.effects
                .iter()
                .map(move |effect| (root.clone(), effect.operation.as_str()))
        })
        .collect();
    let wanted: Vec<(String, &str)> = NAMING
        .iter()
        .map(|(name, _)| (name.to_string(), "names"))
        .collect();
    assert_eq!(rows, wanted, "{table:?}");
    assert_eq!(table.unknowns, [], "{table:?}");

    let field = daemon.field(json!({"table": "acct-hist", "field": "hk"}));
    let roots = names(&daemon.root, field.rows.iter().map(|row| row.root.clone()));
    assert_eq!(roots, ["src/like.p", "src/on.p"], "{field:?}");
}
