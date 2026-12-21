//! The files that a schema change affects, and the findings it adds, over real
//! analyses: `schema_impact::affected` and `what_if::compare`.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

use oxabl_pipeline::schema_impact::{Affected, ChangedNames, affected, changed_names};
use oxabl_pipeline::usage::{FileUsage, UsageIndex};
use oxabl_pipeline::what_if::{FileOutcome, ProposedError, WhatIfInput, compare, proposed_schema};
use oxabl_pipeline::{ConfigOverrides, LintPipeline, PipelineConfig, ReverseGraph};
use oxabl_schema::test_support::schema_from_df;
use oxabl_schema::{RenameHints, Schema, diff, fold_atom};
use oxabl_workspace::{FileSystem, RealFileSystem};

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
    )
    .expect("a configured file");
    assert!(replaced.problems.is_empty(), "{:?}", replaced.problems);
    assert!(replaced.schema.table_id(&fold_atom("ordhead")).is_none());
    assert!(replaced.schema.table_id(&fold_atom("customer")).is_some());

    // A delta after the configured files.
    let delta = "DROP FIELD \"CustName\" OF \"customer\"\n";
    let with_delta = proposed_schema(&ws.config, &real, &[], Some(delta)).expect("a delta");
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
        proposed_schema(&ws.config, &real, &[(other.clone(), String::new())], None).unwrap_err(),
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
    )
    .expect("the same file through a link");
    assert!(proposed.problems.is_empty(), "{:?}", proposed.problems);
    assert!(proposed.schema.table_id(&fold_atom("ordhead")).is_none());
    assert!(proposed.schema.table_id(&fold_atom("customer")).is_some());

    // A file of the linked directory that is not configured stays refused.
    let other = link.join("other.df");
    assert_eq!(
        proposed_schema(&ws.config, &real, &[(other.clone(), String::new())], None).unwrap_err(),
        ProposedError::NotConfigured(other)
    );
}

#[test]
fn a_changed_name_list_is_empty_for_equal_schemas() {
    let same = schema(&[CUSTOMER, ORDHEAD, SEQUENCES]);
    let changed: ChangedNames = changed_names(&diff(&same, &same, &RenameHints::default()));
    assert!(changed.is_empty());
}
