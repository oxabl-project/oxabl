//! The files that a schema change affects, and the findings it adds, over real
//! analyses: `schema_impact::affected` and `what_if::compare`.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

use oxabl_common::FileId;
use oxabl_pipeline::schema_impact::{
    Affected, ChangedNames, affected, changed_names, changed_names_of_databases,
};
use oxabl_pipeline::usage::{FileUsage, UsageIndex};
use oxabl_pipeline::what_if::{FileOutcome, ProposedError, WhatIfInput, compare, proposed_schema};
use oxabl_pipeline::{ConfigOverrides, LintPipeline, PipelineConfig, ReverseGraph, Subject};
use oxabl_schema::test_support::schema_from_df;
use oxabl_schema::{
    CANDIDATES_MAX, DatabaseFile, DatabaseFiles, OPERANDS_MAX, RenameHints, Schema, SchemaLoader,
    diff, diff_databases, fold_atom,
};
use oxabl_workspace::{FileSystem, InMemoryFileSystem, RealFileSystem};

const SEQUENCES: &str = "ADD SEQUENCE \"Cust-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n\
    ADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n";

const CUSTOMER: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n";

const ORDHEAD: &str = "ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n";

/// The text of a schema made of the given parts.
fn df(parts: &[&str]) -> String {
    format!("{}.\n", parts.concat())
}

struct Workspace {
    _tmp: tempfile::TempDir,
    root: PathBuf,
    config: PipelineConfig,
    files: Vec<PathBuf>,
    graph: ReverseGraph,
    index: UsageIndex,
}

impl Workspace {
    fn new(schema: &str, programs: &[(&str, &str)]) -> Workspace {
        Self::with_missing(schema, programs, &[])
    }

    /// `missing` are listed as roots but not written: the pass cannot read them.
    fn with_missing(schema: &str, programs: &[(&str, &str)], missing: &[&str]) -> Workspace {
        let tmp = tempfile::TempDir::new().unwrap();
        let root = oxabl_common::canonical_path(tmp.path()).unwrap();
        fs::write(root.join("schema.df"), schema).unwrap();
        fs::write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n",
        )
        .unwrap();
        for (name, text) in programs {
            fs::write(root.join(name), text).unwrap();
        }
        let first = root.join(programs[0].0);
        let (mut config, warnings) = PipelineConfig::resolve(&first, &ConfigOverrides::default());
        assert!(warnings.is_empty(), "{warnings:?}");
        config.include_paths = vec![root.clone()];
        let files: Vec<PathBuf> = programs
            .iter()
            .map(|(name, _)| *name)
            .chain(missing.iter().copied())
            .map(|name| root.join(name))
            .collect();
        let real = RealFileSystem;
        let (graph, usage) = ReverseGraph::build_with(
            &files,
            1,
            || LintPipeline::new(&config, &real).with_usage(true),
            |_, _, result| result.usage().cloned(),
        );
        let parts: Vec<Arc<FileUsage>> = usage.into_iter().flatten().collect();
        let index = UsageIndex::build(parts, Vec::new());
        Workspace {
            _tmp: tmp,
            root,
            config,
            files,
            graph,
            index,
        }
    }

    fn names(&self, paths: &[PathBuf]) -> Vec<String> {
        paths
            .iter()
            .map(|path| path.file_name().unwrap().to_string_lossy().into_owned())
            .collect()
    }

    /// The roots that changing the schema to `proposed` affects, with the
    /// conflicts of the usage index.
    fn affected(&self, proposed: &Schema, with_index: bool) -> Affected {
        let changed = changed_names(&diff(
            &self.config.schema,
            proposed,
            &RenameHints::default(),
        ));
        let conflicts = with_index.then(|| {
            self.index
                .abbreviation_conflicts(&self.config.schema, &changed.new_names())
        });
        affected(&self.graph, &changed, conflicts.as_deref())
    }

    fn compare(&self, proposed: Schema, cancel: &AtomicBool) -> Option<Vec<FileOutcome>> {
        let fs = RealFileSystem;
        self.compare_over(&fs, proposed, cancel)
    }

    fn compare_over(
        &self,
        fs: &dyn FileSystem,
        proposed: Schema,
        cancel: &AtomicBool,
    ) -> Option<Vec<FileOutcome>> {
        compare(&WhatIfInput {
            config: &self.config,
            proposed: Arc::new(proposed),
            roots: &self.files,
            fs,
            cancel,
            jobs: 1,
        })
    }
}

fn schema(parts: &[&str]) -> Schema {
    schema_from_df(&df(parts))
}

/// The same schema without `CustName`.
fn customer_without_name() -> String {
    CUSTOMER.replace(
        "ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n",
        "",
    )
}

const READS_CUSTOMER: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
const READS_ORDER: &str = "FIND FIRST ordhead NO-LOCK.\nDISPLAY ordhead.OrdNum.\n";
const NO_DATABASE: &str = "MESSAGE \"nothing\".\n";

fn base() -> String {
    df(&[CUSTOMER, ORDHEAD, SEQUENCES])
}

#[test]
fn the_dependents_of_a_changed_table_are_affected_and_no_others() {
    let ws = Workspace::new(
        &base(),
        &[
            ("cust.p", READS_CUSTOMER),
            ("order.p", READS_ORDER),
            ("none.p", NO_DATABASE),
        ],
    );
    let proposed = schema(&[&customer_without_name(), ORDHEAD, SEQUENCES]);
    let answer = ws.affected(&proposed, true);
    assert_eq!(ws.names(&answer.roots), vec!["cust.p"]);
    assert_eq!(answer.by_name, vec![("customer".to_string(), 1)]);
    assert!(answer.unanalysed.is_empty());
}

#[test]
fn a_file_that_reaches_a_changed_table_only_through_another_file_is_affected() {
    // `caller.p` runs `cust.p`, which reads the table: its compilation depends on
    // `cust.p` as `oxabl/impact` says. `none.p` depends on nothing.
    let ws = Workspace::new(
        &base(),
        &[
            ("cust.p", READS_CUSTOMER),
            ("caller.p", "RUN cust.p.\n"),
            ("none.p", NO_DATABASE),
        ],
    );
    let proposed = schema(&[&customer_without_name(), ORDHEAD, SEQUENCES]);
    let answer = ws.affected(&proposed, true);
    assert_eq!(ws.names(&answer.roots), vec!["caller.p", "cust.p"]);
    // The count of a name is of its direct dependents.
    assert_eq!(answer.by_name, vec![("customer".to_string(), 1)]);
}

#[test]
fn a_dropped_sequence_affects_its_readers_and_every_dynamic_caller() {
    let head = "DEFINE VARIABLE i AS INT64 NO-UNDO.\nDEFINE VARIABLE n AS CHARACTER NO-UNDO.\n";
    let ws = Workspace::new(
        &base(),
        &[
            ("cust.p", &format!("{head}i = NEXT-VALUE(Cust-Seq).\n")),
            ("order.p", &format!("{head}i = NEXT-VALUE(Order-Seq).\n")),
            (
                "computed.p",
                &format!("{head}i = DYNAMIC-NEXT-VALUE(n, \"db\").\n"),
            ),
            ("none.p", NO_DATABASE),
        ],
    );
    let only_order = "ADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n";
    let proposed = schema(&[CUSTOMER, ORDHEAD, only_order]);
    let answer = ws.affected(&proposed, true);
    // `order.p` reads the other sequence by name: no dependent of `cust-seq`.
    assert_eq!(ws.names(&answer.roots), vec!["computed.p", "cust.p"]);
    assert_eq!(answer.by_name, vec![("cust-seq".to_string(), 2)]);
}

#[test]
fn a_new_table_affects_only_the_roots_of_its_conflicts_with_an_index() {
    // `cust.p` writes `ordh`, a use of `ordhead` that the new table `ordheader`
    // would make ambiguous; `order.p` writes the full name.
    let abbreviated = "FIND FIRST ordh NO-LOCK.\n";
    let ws = Workspace::new(
        &base(),
        &[
            ("short.p", abbreviated),
            ("order.p", READS_ORDER),
            ("cust.p", READS_CUSTOMER),
        ],
    );
    let ordheader = "ADD TABLE \"ordheader\"\n  AREA \"Data\"\n\n\
        ADD FIELD \"Num\" OF \"ordheader\" AS integer\n  ORDER 10\n\n";
    let proposed = schema(&[CUSTOMER, ORDHEAD, ordheader, SEQUENCES]);
    let answer = ws.affected(&proposed, true);
    assert_eq!(ws.names(&answer.roots), vec!["short.p"]);

    // With no index, every dependent of a table that starts with `o` is added:
    // an upper bound.
    let bound = ws.affected(&proposed, false);
    assert_eq!(ws.names(&bound.roots), vec!["order.p", "short.p"]);
}

#[test]
fn a_file_the_pass_could_not_read_is_listed_and_never_safe() {
    let ws = Workspace::with_missing(
        &base(),
        &[("cust.p", READS_CUSTOMER), ("none.p", NO_DATABASE)],
        &["gone.p"],
    );
    let proposed = schema(&[&customer_without_name(), ORDHEAD, SEQUENCES]);
    let answer = ws.affected(&proposed, true);
    let named: Vec<String> = answer
        .unanalysed
        .iter()
        .map(|(path, _)| ws.names(std::slice::from_ref(path)).remove(0))
        .collect();
    assert_eq!(named, vec!["gone.p"]);
    assert!(
        !answer.roots.iter().any(|path| path.ends_with("gone.p")),
        "an unread file is no root to compare"
    );
}

fn found(outcomes: &[FileOutcome], name: &str) -> FileOutcome {
    outcomes
        .iter()
        .find(|outcome| outcome.path.ends_with(name))
        .unwrap_or_else(|| panic!("no outcome for {name}"))
        .clone()
}

#[test]
fn a_dropped_field_adds_an_unknown_field_finding_and_an_unrelated_change_adds_none() {
    let ws = Workspace::new(
        &base(),
        &[("cust.p", READS_CUSTOMER), ("order.p", READS_ORDER)],
    );
    let stop = AtomicBool::new(false);

    let dropped = schema(&[&customer_without_name(), ORDHEAD, SEQUENCES]);
    let outcomes = ws.compare(dropped, &stop).expect("not cancelled");
    let cust = found(&outcomes, "cust.p");
    assert_eq!(cust.failed, None);
    assert!(cust.removed.is_empty(), "{:?}", cust.removed);
    assert!(
        cust.added
            .iter()
            .any(|f| f.diagnostic.message.contains("CustName")),
        "a use of the dropped field is a finding: {:?}",
        cust.added
    );
    // The control: the file of the other table is the same on both sides.
    let order = found(&outcomes, "order.p");
    assert!(order.added.is_empty() && order.removed.is_empty());

    // A change that touches neither file's names breaks nothing.
    let extra = "ADD SEQUENCE \"Other-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n";
    let unrelated = schema(&[CUSTOMER, ORDHEAD, SEQUENCES, extra]);
    let outcomes = ws.compare(unrelated, &stop).expect("not cancelled");
    assert!(
        outcomes
            .iter()
            .all(|o| o.failed.is_none() && o.added.is_empty() && o.removed.is_empty()),
        "{outcomes:?}"
    );
}

/// Counts the reads of the roots, and sets `cancel` at the first one.
struct CancelAtFirstRead<'a> {
    inner: RealFileSystem,
    reads: AtomicUsize,
    cancel: &'a AtomicBool,
    roots: Vec<PathBuf>,
}

impl FileSystem for CancelAtFirstRead<'_> {
    fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
        if self.roots.iter().any(|root| root == path) {
            self.reads.fetch_add(1, Ordering::SeqCst);
            self.cancel.store(true, Ordering::SeqCst);
        }
        self.inner.read(path)
    }

    fn exists(&self, path: &Path) -> bool {
        self.inner.exists(path)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        self.inner.find_ignoring_case(dir, relative)
    }

    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        self.inner.find_ignoring_case_listing(dir, relative, listed)
    }

    fn list_dir(&self, dir: &Path) -> Option<Vec<oxabl_workspace::DirEntry>> {
        self.inner.list_dir(dir)
    }
}

#[test]
fn a_cancel_stops_before_the_next_file_and_gives_no_partial_answer() {
    let ws = Workspace::new(
        &base(),
        &[
            ("a.p", READS_CUSTOMER),
            ("b.p", READS_CUSTOMER),
            ("c.p", READS_CUSTOMER),
        ],
    );
    let cancel = AtomicBool::new(false);
    let fs = CancelAtFirstRead {
        inner: RealFileSystem,
        reads: AtomicUsize::new(0),
        cancel: &cancel,
        roots: ws.files.clone(),
    };
    let proposed = schema(&[&customer_without_name(), ORDHEAD, SEQUENCES]);
    assert!(ws.compare_over(&fs, proposed, &cancel).is_none());
    assert_eq!(
        fs.reads.load(Ordering::SeqCst),
        1,
        "the flag is read before each file"
    );
}

#[test]
fn a_proposal_loads_the_given_texts_then_the_delta() {
    let ws = Workspace::new(&base(), &[("cust.p", READS_CUSTOMER)]);
    let real = RealFileSystem;
    let schema_df = ws.root.join("schema.df");

    // The configured file with a new text in place.
    let replaced = proposed_schema(
        &ws.config,
        &real,
        &[(schema_df.clone(), df(&[CUSTOMER]))],
        None,
        &[],
    )
    .expect("a configured file");
    assert!(replaced.problems.is_empty(), "{:?}", replaced.problems);
    assert!(replaced.schema.table_id(&fold_atom("ordhead")).is_none());
    assert!(replaced.schema.table_id(&fold_atom("customer")).is_some());

    // A delta after the configured files.
    let delta = "DROP FIELD \"CustName\" OF \"customer\"\n";
    let with_delta = proposed_schema(&ws.config, &real, &[], Some(delta), &[]).expect("a delta");
    assert!(with_delta.problems.is_empty(), "{:?}", with_delta.problems);
    let table = with_delta.schema.table_id(&fold_atom("customer")).unwrap();
    let customer = with_delta.schema.get_by_id(table).unwrap();
    assert!(
        customer
            .fields
            .iter()
            .all(|f| !f.name.as_str().eq_ignore_ascii_case("custname"))
    );

    // A path that is no configured schema file.
    let other = ws.root.join("other.df");
    assert_eq!(
        proposed_schema(
            &ws.config,
            &real,
            &[(other.clone(), String::new())],
            None,
            &[]
        )
        .unwrap_err(),
        ProposedError::NotConfigured(other)
    );
}

/// A client may spell the root another way than the canonical session root: a
/// `subst` drive, an 8.3 short name or a linked directory. The same file is
/// still a configured schema file.
#[cfg(unix)]
#[test]
fn a_proposed_file_under_another_spelling_of_the_root_is_the_configured_file() {
    let ws = Workspace::new(&base(), &[("cust.p", READS_CUSTOMER)]);
    let real = RealFileSystem;
    let links = tempfile::TempDir::new().unwrap();
    let link = links.path().join("linked-root");
    std::os::unix::fs::symlink(&ws.root, &link).unwrap();

    let proposed = proposed_schema(
        &ws.config,
        &real,
        &[(link.join("schema.df"), df(&[CUSTOMER]))],
        None,
        &[],
    )
    .expect("the same file through a link");
    assert!(proposed.problems.is_empty(), "{:?}", proposed.problems);
    assert!(proposed.schema.table_id(&fold_atom("ordhead")).is_none());
    assert!(proposed.schema.table_id(&fold_atom("customer")).is_some());

    // A file of the linked directory that is not configured stays refused.
    let other = link.join("other.df");
    assert_eq!(
        proposed_schema(
            &ws.config,
            &real,
            &[(other.clone(), String::new())],
            None,
            &[]
        )
        .unwrap_err(),
        ProposedError::NotConfigured(other)
    );
}

#[test]
fn a_changed_name_list_is_empty_for_equal_schemas() {
    let same = schema(&[CUSTOMER, ORDHEAD, SEQUENCES]);
    let changed: ChangedNames = changed_names(&diff(&same, &same, &RenameHints::default()));
    assert!(changed.is_empty());
}

// ----- Two or more databases -----

/// A layout: each database with the text of its schema file. `None` is a
/// database listed with no file.
type Layout = [(&'static str, Option<String>)];

fn table(name: &str, fields: &[&str]) -> String {
    let fields: String = fields
        .iter()
        .map(|field| format!("ADD FIELD \"{field}\" OF \"{name}\" AS integer\n\n"))
        .collect();
    format!("ADD TABLE \"{name}\"\n\n{fields}")
}

fn sequence(name: &str) -> String {
    format!("ADD SEQUENCE \"{name}\"\n\n")
}

fn joined_schema(layout: &Layout) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let databases: Vec<DatabaseFiles> = layout
        .iter()
        .zip(1u32..)
        .map(|((name, text), id)| {
            let path = PathBuf::from(format!("/schema/{name}.df"));
            let files = text.iter().map(|text| {
                fs.insert(path.clone(), text.clone());
                DatabaseFile {
                    id: FileId::new(id),
                    path: path.clone(),
                }
            });
            DatabaseFiles {
                name: (*name).to_string(),
                files: files.collect(),
            }
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&databases, &[], &fs);
    assert_eq!(diagnostics, []);
    schema
}

/// What `after` changes of `before`, database by database.
fn changes(before: &Layout, after: &Layout) -> ChangedNames {
    let alone = |layout: &Layout| -> Vec<(String, Schema)> {
        layout
            .iter()
            .filter_map(|(name, text)| Some(((*name).to_string(), schema_from_df(text.as_ref()?))))
            .collect()
    };
    changed_names_of_databases(&diff_databases(&alone(before), &alone(after)))
}

fn multi_graph(layout: &Layout, programs: &[(&str, &str)]) -> ReverseGraph {
    let mut fs = InMemoryFileSystem::new();
    let files: Vec<PathBuf> = programs
        .iter()
        .map(|(name, text)| {
            let path = PathBuf::from(format!("/proj/{name}"));
            fs.insert(path.clone(), *text);
            path
        })
        .collect();
    let config = PipelineConfig {
        schema: joined_schema(layout),
        schema_loaded: true,
        include_paths: vec![PathBuf::from("/proj")],
        ..PipelineConfig::default()
    };
    let pipeline = LintPipeline::new(&config, &fs).with_known_files(&files);
    ReverseGraph::build(&pipeline, &files)
}

fn file_names(paths: &[PathBuf]) -> Vec<String> {
    paths
        .iter()
        .map(|path| path.file_name().unwrap().to_string_lossy().into_owned())
        .collect()
}

/// The roots of the change, with no usage index.
fn roots(graph: &ReverseGraph, changed: &ChangedNames) -> Vec<String> {
    file_names(&affected(graph, changed, None).roots)
}

#[test]
fn the_changes_of_one_database_have_its_name_in_every_key() {
    let dba = table("acct", &["k"]) + &sequence("seqa");
    let before: &Layout = &[
        ("dba", Some(dba.clone())),
        (
            "DBB",
            Some(table("acct", &["k"]) + &table("Gone", &["x"]) + &sequence("Old")),
        ),
    ];
    let after: &Layout = &[
        ("dba", Some(dba)),
        (
            "DBB",
            Some(table("acct", &["k", "Added"]) + &table("Fab", &["f"]) + &sequence("Fresh")),
        ),
    ];
    let changed = changes(before, after);
    assert_eq!(
        changed.tables.iter().collect::<Vec<_>>(),
        ["dbb.acct", "dbb.gone"]
    );
    assert_eq!(changed.new_tables, ["dbb.fab"]);
    assert_eq!(
        changed.new_fields,
        [("dbb.acct".to_string(), "Added".to_string())]
    );
    assert_eq!(changed.sequences.iter().collect::<Vec<_>>(), ["dbb.old"]);
    assert_eq!(changed.new_sequences, ["dbb.fresh"]);
    assert!(changes(before, before).is_empty());
}

#[test]
fn a_new_sequence_reaches_the_reads_that_it_can_make_ambiguous() {
    let before: &Layout = &[
        ("dba", Some(sequence("seqab"))),
        ("dbb", Some(table("acct", &["k"]))),
    ];
    let after: &Layout = &[
        ("dba", Some(sequence("seqab"))),
        ("dbb", Some(table("acct", &["k"]) + &sequence("seqab"))),
    ];
    let changed = changes(before, after);
    assert_eq!(changed.new_sequences, ["dbb.seqab"]);
    assert!(!changed.is_empty());
    let graph = multi_graph(
        before,
        &[
            ("any.p", "MESSAGE NEXT-VALUE(seqab).\n"),
            ("dba.p", "MESSAGE NEXT-VALUE(seqab, dba).\n"),
        ],
    );
    assert_eq!(roots(&graph, &changed), ["any.p"]);
}

// MN18: `dbb.fa` is the field `fa` of the table `dbb` until the database `dbb`
// has a table that `fa` abbreviates.
#[test]
fn a_new_table_reaches_a_field_position_that_it_turns_into_a_record() {
    let dba = table("dbb", &["fa"]);
    let before: &Layout = &[
        ("dba", Some(dba.clone())),
        ("dbb", Some(table("acct", &["k"]))),
    ];
    let after: &Layout = &[
        ("dba", Some(dba)),
        ("dbb", Some(table("acct", &["k"]) + &table("fab", &["f"]))),
    ];
    let graph = multi_graph(
        before,
        &[
            ("field.p", "FIND FIRST dbb.\nDISPLAY dbb.fa.\n"),
            ("other.p", "FIND FIRST dbb.acct.\n"),
        ],
    );
    assert_eq!(roots(&graph, &changes(before, after)), ["field.p"]);
}

#[test]
fn a_new_table_reaches_a_name_that_a_database_with_no_file_may_hold() {
    let before: &Layout = &[("dba", Some(table("acct", &["k"]))), ("audit", None)];
    let after: &Layout = &[
        (
            "dba",
            Some(table("acct", &["k"]) + &table("audtab", &["a"])),
        ),
        ("audit", None),
    ];
    let graph = multi_graph(before, &[("aud.p", "FIND FIRST audtab.\n")]);
    assert_eq!(roots(&graph, &changes(before, after)), ["aud.p"]);
}

/// Without `dropped`, and with the table `untouched` changed when asked.
fn dbb_without(dropped: &str, extra: &[&str]) -> String {
    let tables = [("acct", &["k"][..]), ("q", &["c"]), ("untouched", extra)];
    tables
        .iter()
        .filter(|(name, _)| *name != dropped)
        .map(|(name, fields)| table(name, fields))
        .collect()
}

#[test]
fn a_list_of_names_that_was_cut_is_a_root_of_every_table_change() {
    let many: String = (0..=CANDIDATES_MAX)
        .map(|at| table(&format!("zz{at:02}"), &["k"]))
        .collect::<String>()
        + &table("p", &["c"]);
    let before: &Layout = &[
        ("dba", Some(many.clone())),
        ("dbb", Some(dbb_without("", &["u"]))),
    ];
    let after: &Layout = &[
        ("dba", Some(many)),
        ("dbb", Some(dbb_without("", &["u", "v"]))),
    ];
    let graph = multi_graph(before, &[("cut.p", "FIND FIRST xx.zz.\n")]);
    assert_eq!(roots(&graph, &changes(before, after)), ["cut.p"]);
    let impact = graph.dependents(&Subject::table("dbb.acct"));
    assert_eq!(impact.files(), [Path::new("/proj/cut.p")]);
}

#[test]
fn a_statement_cut_at_the_operand_cap_is_never_safe() {
    let dba = table("p", &["c"]) + &table("onlya", &["x"]);
    let before: &Layout = &[
        ("dba", Some(dba.clone())),
        ("dbb", Some(dbb_without("", &["u"]))),
    ];
    let after: &Layout = &[
        ("dba", Some(dba)),
        ("dbb", Some(dbb_without("acct", &["u"]))),
    ];
    let program = |columns: usize| {
        let columns = "dba.onlya.x ".repeat(columns);
        format!("DISPLAY 1 WITH FRAME f {columns}dbb.acct.k.\n")
    };
    let changed = changes(before, after);

    let over = multi_graph(before, &[("over.p", &program(OPERANDS_MAX))]);
    let answer = affected(&over, &changed, None);
    assert_eq!(file_names(&answer.roots), ["over.p"]);
    let reasons: Vec<&str> = answer.unanalysed.iter().map(|(_, r)| r.as_str()).collect();
    assert_eq!(reasons, ["its edges are incomplete: too_many_operands"]);
    let impact = over.dependents(&Subject::table("dbb.acct"));
    assert_eq!(impact.files(), [Path::new("/proj/over.p")]);

    let under = multi_graph(before, &[("under.p", &program(1))]);
    let answer = affected(&under, &changed, None);
    assert_eq!(file_names(&answer.roots), ["under.p"]);
    assert_eq!(answer.unanalysed, []);
    let other = under.dependents(&Subject::table("dbb.untouched"));
    assert_eq!(other.files(), Vec::<&Path>::new());
}

// Each program names the dropped table only in an operand that the AST holds as
// no record.
#[test]
fn a_dropped_table_reaches_the_operand_that_is_its_only_use() {
    let acct = table("acct", &["k"]) + "ADD FIELD \"arr\" OF \"acct\" AS integer\n  EXTENT 3\n\n";
    let q = table("q", &["c"]);
    let dbb = acct.clone() + &q;
    let dba = table("p", &["c"]);
    let before: &Layout = &[("dba", Some(dba.clone())), ("dbb", Some(dbb))];
    let graph = multi_graph(
        before,
        &[
            (
                "extent.p",
                "PROCEDURE p:\n  REPEAT i = 1 TO EXTENT(dbb.acct.arr):\n    LEAVE.\n  END.\n\
                 END PROCEDURE.\n",
            ),
            (
                "of.p",
                "PROCEDURE pr:\n  IF CAN-FIND(FIRST dba.p OF dbb.q) THEN MESSAGE 1.\n\
                 END PROCEDURE.\n",
            ),
            (
                "editing.p",
                "PROCEDURE pr:\n  IF CAN-FIND(FIRST dba.p OF dbb.q) THEN UPDATE v WITH FRAME f \
                 EDITING: READKEY. APPLY LASTKEY. END.\nEND PROCEDURE.\n",
            ),
        ],
    );
    let dropped = |left: &str| {
        let after: &Layout = &[("dba", Some(dba.clone())), ("dbb", Some(left.to_string()))];
        roots(&graph, &changes(before, after))
    };
    assert_eq!(dropped(&q), ["extent.p"]);
    assert_eq!(dropped(&acct), ["editing.p", "of.p"]);
}

// MN25: `wz` means `dbb.wzc` because `dba` has two tables that it abbreviates.
#[test]
fn a_dropped_table_reaches_a_name_that_it_can_make_ambiguous() {
    let before: &Layout = &[
        ("dba", Some(table("wza", &["k"]) + &table("wzb", &["k"]))),
        ("dbb", Some(table("wzc", &["k"]))),
    ];
    let after: &Layout = &[
        ("dba", Some(table("wza", &["k"]))),
        ("dbb", Some(table("wzc", &["k"]))),
    ];
    let graph = multi_graph(before, &[("wz.p", "FIND FIRST wz.\n")]);
    let changed = changes(before, after);
    let answer = affected(&graph, &changed, None);
    assert_eq!(file_names(&answer.roots), ["wz.p"]);
    assert_eq!(answer.by_name, [("dba.wzb".to_string(), 1)]);
}

#[test]
fn a_new_table_of_a_second_database_reaches_the_unqualified_uses_of_its_name() {
    let dba = table("acct", &["k"]);
    let before: &Layout = &[
        ("dba", Some(dba.clone())),
        ("dbb", Some(table("q", &["c"]))),
    ];
    let after: &Layout = &[
        ("dba", Some(dba)),
        ("dbb", Some(table("q", &["c"]) + &table("acct", &["k"]))),
    ];
    let graph = multi_graph(
        before,
        &[
            ("any.p", "FIND FIRST acct.\n"),
            ("dba.p", "FIND FIRST dba.acct.\n"),
        ],
    );
    assert_eq!(roots(&graph, &changes(before, after)), ["any.p"]);
}
