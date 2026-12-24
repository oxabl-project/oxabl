use oxabl_pipeline::{LintPipeline, PipelineConfig, RunSummaries};
use oxabl_schema::test_support::customer_schema;
use oxabl_workspace::InMemoryFileSystem;
use std::path::{Path, PathBuf};
use std::sync::Arc;

fn config() -> PipelineConfig {
    let mut config = PipelineConfig {
        schema: customer_schema(),
        schema_loaded: true,
        include_paths: vec!["/src".into()],
        ..PipelineConfig::default()
    };
    config
        .lint_severities
        .base_mut()
        .enable_group("strict.transactions");
    config
}

fn findings(files: &[(&str, &str)], source: &str) -> Vec<u32> {
    let mut fs = InMemoryFileSystem::new();
    for (name, text) in files {
        fs.insert(PathBuf::from("/src").join(name), *text);
    }
    fs.insert(PathBuf::from("/src/main.p"), source);
    let config = config();
    let lint = LintPipeline::new(&config, &fs);
    let run = lint.with_file("/src/main.p");
    let whole = tx004(&run, source);
    let on_demand = run.with_run_summaries(Arc::default());
    assert_eq!(
        tx004(&on_demand, source),
        whole,
        "the summaries of a lint run answer as whole summaries do"
    );
    whole
}

/// Where TX004 is reported in `source`.
fn tx004(run: &LintPipeline<'_>, source: &str) -> Vec<u32> {
    let result = run.run(source);
    assert!(!result.failed_run());
    result
        .all()
        .filter(|d| d.diagnostic.code.0 == "TX004")
        .map(|d| d.diagnostic.span.span.start)
        .collect()
}

#[test]
fn complete_read_only_transitive_callee_is_silent() {
    assert!(
        findings(
            &[("a.p", "RUN b.p."), ("b.p", "FIND FIRST Customer NO-LOCK.")],
            "DO TRANSACTION:\nRUN a.p.\nEND."
        )
        .is_empty()
    );
}

#[test]
fn writes_partial_and_missing_summaries_keep_findings() {
    let src = "DO TRANSACTION:\nRUN a.p.\nEND.";
    for files in [
        vec![("a.p", "RUN b.p."), ("b.p", "CREATE Customer.")],
        vec![("a.p", "RUN VALUE(\"b.p\").")],
        vec![("a.p", "{missing.i}")],
        vec![("a.p", "RUN b.p."), ("b.p", "DEFINE VARIABLE broken AS .")],
        vec![],
    ] {
        assert_eq!(findings(&files, src), [16], "{files:?}");
    }
}

#[test]
fn persistent_procedure_uses_the_named_unit() {
    let files = [(
        "library.p",
        "CREATE Customer.\nPROCEDURE read-only:\nFIND FIRST Customer NO-LOCK.\nEND PROCEDURE.",
    )];
    let src = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nRUN library.p PERSISTENT SET h.\nDO TRANSACTION:\nRUN read-only IN h.\nEND.";
    assert!(findings(&files, src).is_empty());
}

/// The routine is found by its kind and its name: a routine of another kind can
/// have the name, and another procedure can come first.
#[test]
fn a_named_unit_is_not_the_first_procedure_or_a_function_of_the_name() {
    let files = [(
        "library.p",
        "FUNCTION add-one RETURNS LOGICAL ():\nRETURN TRUE.\nEND FUNCTION.\nPROCEDURE read-only:\nFIND FIRST Customer NO-LOCK.\nEND PROCEDURE.\nPROCEDURE add-one:\nCREATE Customer.\nEND PROCEDURE.",
    )];
    let call = |name: &str| {
        format!(
            "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nRUN library.p PERSISTENT SET h.\nDO TRANSACTION:\nRUN {name} IN h.\nEND."
        )
    };
    assert!(findings(&files, &call("read-only")).is_empty());
    assert_eq!(findings(&files, &call("add-one")).len(), 1);
}

const PEEK: &str = "PROCEDURE peek:\nDEFINE INPUT PARAMETER hb AS HANDLE NO-UNDO.\nFIND FIRST Customer NO-LOCK.\nDISPLAY hb::name.\nEND PROCEDURE.";
const PEEK_AND_CREATE: &str = "PROCEDURE peek:\nDEFINE INPUT PARAMETER hb AS HANDLE NO-UNDO.\nCREATE Customer.\nDISPLAY hb::name.\nEND PROCEDURE.";
const CALL_PEEK: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nRUN library.p PERSISTENT SET h.\nDO TRANSACTION:\nRUN peek IN h (INPUT BUFFER Customer:HANDLE).\nEND.";

/// A field that the callee names at run time does not change which tables it
/// touches, so its summary stays complete: the callee reads, and the `RUN` is
/// silent, as it is when the callee names every field in the source.
#[test]
fn a_callee_that_names_a_field_at_run_time_keeps_a_complete_summary() {
    assert!(findings(&[("library.p", PEEK)], CALL_PEEK).is_empty());
    // A write in the same callee still keeps the finding.
    assert_eq!(
        findings(&[("library.p", PEEK_AND_CREATE)], CALL_PEEK).len(),
        1
    );
}

/// The summaries that hover and `explain` build keep the field facts, and
/// give the same answer.
#[test]
fn summaries_with_the_field_facts_give_the_same_findings() {
    for (callee, expected) in [(PEEK, 0), (PEEK_AND_CREATE, 1)] {
        let mut fs = InMemoryFileSystem::new();
        fs.insert("/src/library.p".into(), callee);
        let config = config();
        let run = LintPipeline::new(&config, &fs);
        let handle = run.with_file("/src/main.p");
        let expansion = handle.expand(CALL_PEEK);
        let summaries = handle.build_effect_summaries(&expansion, &[]);
        let result = run
            .with_file("/src/main.p")
            .with_effect_summaries(std::sync::Arc::new(summaries))
            .run(CALL_PEEK);
        let count = result
            .all()
            .filter(|d| d.diagnostic.code.0 == "TX004")
            .count();
        assert_eq!(count, expected, "{callee}");
    }
}

#[test]
fn recursive_graph_reaches_a_fixed_point() {
    let src = "DO TRANSACTION:\nRUN a.p.\nEND.";
    assert!(findings(&[("a.p", "RUN b.p."), ("b.p", "RUN a.p.")], src).is_empty());
    assert_eq!(
        findings(
            &[("a.p", "RUN b.p."), ("b.p", "RUN a.p.\nCREATE Customer.")],
            src
        ),
        [16]
    );
}

#[test]
fn root_buffer_overrides_disk_when_a_callee_calls_back() {
    let config = config();
    let mut fs = InMemoryFileSystem::new();
    fs.insert("/src/main.p".into(), "CREATE Customer.");
    fs.insert("/src/a.p".into(), "RUN main.p.");
    let run = LintPipeline::new(&config, &fs);
    let source = "DO TRANSACTION:\nRUN a.p.\nEND.";
    let result = run.with_file("/src/main.p").run(source);
    assert!(!result.all().any(|d| d.diagnostic.code.0 == "TX004"));
}

#[test]
fn batch_caches_once_and_default_never_reads_seeded_files() {
    struct CountFs {
        reads: std::sync::atomic::AtomicUsize,
        inner: InMemoryFileSystem,
    }
    impl oxabl_workspace::FileSystem for CountFs {
        fn read(&self, p: &Path) -> std::io::Result<std::sync::Arc<str>> {
            self.reads
                .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            self.inner.read(p)
        }
        fn exists(&self, p: &Path) -> bool {
            self.inner.exists(p)
        }
    }
    let mut inner = InMemoryFileSystem::new();
    inner.insert("/src/other.p".into(), "FIND FIRST Customer NO-LOCK.");
    let fs = CountFs {
        reads: Default::default(),
        inner,
    };
    let known = vec![PathBuf::from("/src/other.p")];
    let mut cfg = config();
    cfg.lint_severities
        .base_mut()
        .disable_group("strict.transactions");
    let off = LintPipeline::new(&cfg, &fs).with_known_files(&known);
    off.with_file("/src/main.p").run("MESSAGE \"hi\".");
    assert_eq!(fs.reads.load(std::sync::atomic::Ordering::Relaxed), 0);
    cfg.lint_severities
        .base_mut()
        .enable_group("strict.transactions");
    let on = LintPipeline::new(&cfg, &fs).with_known_files(&known);
    on.with_file("/src/main.p")
        .run("DO TRANSACTION: RUN other.p. END.");
    let count = fs.reads.load(std::sync::atomic::Ordering::Relaxed);
    on.with_file("/src/main.p")
        .run("DO TRANSACTION: RUN other.p. END.");
    assert_eq!(fs.reads.load(std::sync::atomic::Ordering::Relaxed), count);
}

#[test]
fn an_edited_root_does_not_reuse_call_offsets_from_old_text() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert("/src/a.p".into(), "MESSAGE \"hi\".");
    fs.insert("/src/b.p".into(), "CREATE Customer.");
    let config = config();
    let run = LintPipeline::new(&config, &fs);
    let handle = run.with_file("/src/main.p");
    assert!(
        !handle
            .run("DO TRANSACTION: RUN a.p. END.")
            .all()
            .any(|d| d.diagnostic.code.0 == "TX004")
    );
    assert!(
        handle
            .run("DO TRANSACTION: RUN b.p. END.")
            .all()
            .any(|d| d.diagnostic.code.0 == "TX004")
    );
}

#[test]
fn per_directory_opt_in_enables_the_provider() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert("/src/a.p".into(), "FIND FIRST Customer NO-LOCK.");
    let mut config = config();
    config.lint_severities = Default::default();
    let mut layer = oxabl_common::LintLayer::new();
    layer.enable_group("strict.transactions");
    assert!(
        config
            .lint_severities
            .add_scope(Path::new("/src"), &["enabled".into()], layer)
            .is_empty()
    );
    let run = LintPipeline::new(&config, &fs);
    let handle = run.with_file("/src/enabled/main.p");
    assert!(handle.callee_summaries_enabled());
    assert!(
        !handle
            .run("DO TRANSACTION: RUN a.p. END.")
            .all()
            .any(|d| d.diagnostic.code.0 == "TX004")
    );
    assert!(
        !run.with_file("/src/other/main.p")
            .callee_summaries_enabled()
    );
}

/// Programs three calls deep behind each root, with shared callees, a cycle,
/// a persistent library and a missing program, so later frontiers find
/// programs that earlier ones also reach.
fn call_tree() -> (InMemoryFileSystem, Vec<PathBuf>) {
    let mut fs = InMemoryFileSystem::new();
    let mut known = Vec::new();
    for k in 0..12 {
        let root = PathBuf::from(format!("/src/r{k:02}.p"));
        fs.insert(
            root.clone(),
            format!(
                "DO TRANSACTION:\nRUN m{}.p.\nRUN m{}.p.\nEND.\nRUN lib.p PERSISTENT.\nRUN q{k}.p.",
                k % 5,
                (k * 7) % 5
            ),
        );
        known.push(root);
    }
    for m in 0..5 {
        fs.insert(
            PathBuf::from(format!("/src/m{m}.p")),
            format!(
                "RUN l{}.p.\nRUN l{}.p.\nFIND FIRST Customer NO-LOCK.",
                m % 3,
                (m + 1) % 3
            ),
        );
    }
    fs.insert(
        "/src/l0.p".into(),
        "RUN l1.p.\nFIND FIRST Customer NO-LOCK.",
    );
    fs.insert("/src/l1.p".into(), "RUN l0.p.\nRUN read-only IN h.");
    fs.insert("/src/l2.p".into(), "CREATE Customer.\nRUN deep.p.");
    fs.insert("/src/deep.p".into(), "{missing.i}\nRUN l0.p.");
    fs.insert(
        "/src/lib.p".into(),
        "PROCEDURE read-only:\nFIND FIRST Customer NO-LOCK.\nEND PROCEDURE.",
    );
    known.push("/src/l2.p".into());
    known.push("/src/notes.i".into());
    (fs, known)
}

#[test]
fn the_thread_count_changes_no_summary() {
    let (fs, known) = call_tree();
    let config = config();
    let run = LintPipeline::new(&config, &fs);
    let mut paths = known.clone();
    paths.extend(["m0", "m4", "l0", "l1", "deep", "lib"].map(|p| format!("/src/{p}.p").into()));
    let report = |effects: oxabl_pipeline::WorkspaceEffects| {
        let files: Vec<_> = paths
            .iter()
            .map(|p| {
                effects
                    .file(p)
                    .map(|f| (f.summaries().to_vec(), f.effect_lenses()))
            })
            .collect();
        let any = effects.file(&known[0]).unwrap();
        let names: Vec<&str> = (0..).map_while(|n| any.callee_name(n)).collect();
        format!("{files:?}\n{names:?}")
    };
    let serial = report(run.build_workspace_effect_summaries(&known));
    assert!(serial.contains("/src/deep.p::"), "{serial}");
    assert!(
        serial.contains("Partial") || serial.contains("partial"),
        "{serial}"
    );
    for threads in [1, 2, 3, 8, 64] {
        assert_eq!(
            report(run.build_workspace_effect_summaries_parallel(&known, threads)),
            serial,
            "{threads} threads"
        );
    }
}

const FIELDS_DF: &str = "\
ADD TABLE \"customer\"
ADD FIELD \"CustNum\" OF \"customer\" AS integer
ADD FIELD \"CustName\" OF \"customer\" AS character
ADD FIELD \"Region\" OF \"customer\" AS character
ADD INDEX \"CustNum\" ON \"customer\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING
";

/// The hover text of procedure `name` in `/src/main.p`.
fn hover(source: &str, name: &str) -> String {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/src/main.p"), source);
    let config = PipelineConfig {
        schema: oxabl_schema::test_support::schema_from_df(FIELDS_DF),
        schema_loaded: true,
        include_paths: vec!["/src".into()],
        ..PipelineConfig::default()
    };
    let run = LintPipeline::new(&config, &fs);
    let effects = run.build_workspace_effect_summaries(&[PathBuf::from("/src/main.p")]);
    let routine = oxabl_pipeline::Routine::Unit {
        file: PathBuf::from("/src/main.p"),
        kind: oxabl_flow::UnitKind::Procedure,
        name: name.to_string(),
        elsewhere: None,
    };
    effects.routine_markdown(&routine).expect("a hover")
}

#[test]
fn the_hover_of_a_procedure_lists_the_fields_it_writes_and_reads() {
    let text = hover(
        "PROCEDURE bump:\n\
         FIND FIRST customer WHERE customer.CustNum = 1 EXCLUSIVE-LOCK.\n\
         customer.Region = \"n\".\n\
         END PROCEDURE.",
        "bump",
    );
    assert!(
        text.contains("\n\nWrites fields: customer.Region"),
        "{text}"
    );
    assert!(
        text.contains("\n\nReads fields: customer.CustNum"),
        "{text}"
    );
}

#[test]
fn a_whole_record_write_shows_as_all_fields() {
    let text = hover(
        "PROCEDURE load:\nCREATE customer.\nIMPORT customer.\nEND PROCEDURE.",
        "load",
    );
    assert!(text.contains("Writes fields: customer.*"), "{text}");
}

#[test]
fn a_hover_with_no_fields_has_no_field_lines() {
    let text = hover(
        "PROCEDURE all-rows:\nFOR EACH customer NO-LOCK: END.\nEND PROCEDURE.",
        "all-rows",
    );
    assert!(!text.contains("fields:"), "{text}");
}

#[test]
fn the_field_lines_stop_at_ten_names() {
    let mut df = String::from("ADD TABLE \"wide\"\n");
    for i in 0..13 {
        df.push_str(&format!("ADD FIELD \"f{i}\" OF \"wide\" AS integer\n"));
    }
    let mut body = String::from("PROCEDURE many:\nFIND FIRST wide EXCLUSIVE-LOCK.\n");
    for i in 0..13 {
        body.push_str(&format!("wide.f{i} = {i}.\n"));
    }
    body.push_str("END PROCEDURE.");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/src/main.p"), body.as_str());
    let config = PipelineConfig {
        schema: oxabl_schema::test_support::schema_from_df(&df),
        schema_loaded: true,
        include_paths: vec!["/src".into()],
        ..PipelineConfig::default()
    };
    let run = LintPipeline::new(&config, &fs);
    let effects = run.build_workspace_effect_summaries(&[PathBuf::from("/src/main.p")]);
    let routine = oxabl_pipeline::Routine::Unit {
        file: PathBuf::from("/src/main.p"),
        kind: oxabl_flow::UnitKind::Procedure,
        name: "many".to_string(),
        elsewhere: None,
    };
    let text = effects.routine_markdown(&routine).expect("a hover");
    let line = text
        .lines()
        .find(|l| l.starts_with("Writes fields:"))
        .expect("a line");
    assert_eq!(line.matches("wide.f").count(), 10, "{line}");
    assert!(line.ends_with(", +3 more"), "{line}");
}

/// Programs that run each other, and two that nothing runs. The text of `a.p`
/// does not say which program it runs.
const RUN_WORKSPACE: [(&str, &str); 7] = [
    (
        "main.p",
        "DO TRANSACTION:\nRUN a.p.\nRUN writes.p.\nEND.\nRUN lib.p PERSISTENT.",
    ),
    ("a.p", "&SCOPED-DEFINE next b.p\nRUN {&next}."),
    ("b.p", "FIND FIRST Customer NO-LOCK."),
    ("writes.p", "CREATE Customer."),
    (
        "lib.p",
        "PROCEDURE peek:\nFIND FIRST Customer NO-LOCK.\nEND PROCEDURE.",
    ),
    (
        "top.p",
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nRUN lib.p PERSISTENT SET h.\nDO TRANSACTION:\nRUN peek IN h.\nRUN a.p.\nRUN writes.p.\nRUN VALUE(\"b.p\").\nEND.",
    ),
    ("quiet.p", "CREATE Customer."),
];

fn run_workspace() -> (InMemoryFileSystem, Vec<PathBuf>) {
    let mut fs = InMemoryFileSystem::new();
    let known = RUN_WORKSPACE.map(|(name, text)| {
        let path = Path::new("/src").join(name);
        fs.insert(path.clone(), text);
        path
    });
    (fs, known.into())
}

/// A lint run reads a callee when a finding first asks for it. It gives each
/// file the findings that summaries of every file give, on one thread or many.
#[test]
fn a_lint_run_gives_the_findings_of_whole_summaries() {
    let (fs, known) = run_workspace();
    let config = config();
    let run = LintPipeline::new(&config, &fs);
    let whole = Arc::new(run.build_workspace_effect_summaries(&known));
    let every = RUN_WORKSPACE.map(|(name, text)| {
        let handle = run.with_file(Path::new("/src").join(name));
        tx004(&handle.with_effect_summaries(Arc::clone(&whole)), text)
    });
    for threads in [1, 4] {
        let summaries = Arc::new(RunSummaries::default());
        let shared = std::thread::scope(|scope| {
            let workers: Vec<_> = (0..threads)
                .map(|_| {
                    let summaries = Arc::clone(&summaries);
                    let (fs, config) = (&fs, &config);
                    scope.spawn(move || {
                        RUN_WORKSPACE.map(|(name, text)| {
                            let lint = LintPipeline::new(config, fs);
                            let handle = lint
                                .with_file(Path::new("/src").join(name))
                                .with_run_summaries(Arc::clone(&summaries));
                            tx004(&handle, text)
                        })
                    })
                })
                .collect();
            workers
                .into_iter()
                .map(|worker| worker.join().expect("a worker lints every file"))
                .collect::<Vec<_>>()
        });
        assert_eq!(shared, vec![every.clone(); threads]);
    }
    // `writes.p` in `main.p`, then `writes.p` and `RUN VALUE` in `top.p`.
    assert_eq!(
        every.iter().map(Vec::len).collect::<Vec<_>>(),
        [1, 0, 0, 0, 0, 2, 0]
    );
}

/// The callees whose effects a lint of `files` analyses.
fn analysed(label: &'static str, files: &[(&str, &str)]) -> usize {
    use oxabl_common::test_tally;
    let (fs, _) = run_workspace();
    let config = config();
    let summaries = Arc::new(RunSummaries::default());
    test_tally::within(
        || label.to_string(),
        || {
            for (name, text) in files {
                let lint = LintPipeline::new(&config, &fs);
                let run = lint
                    .with_file(Path::new("/src").join(name))
                    .with_run_summaries(Arc::clone(&summaries));
                tx004(&run, text);
            }
        },
    );
    let counts = test_tally::counts().expect("a test build counts");
    counts
        .iter()
        .find(|(of, event, _)| of == label && *event == test_tally::SUMMARY_EFFECTS)
        .map_or(0, |(_, _, count)| *count)
}

/// A file whose `RUN`s are outside every transaction asks for no summary, so
/// its callees are not read. The files that do ask share what they read.
#[test]
fn a_lint_run_analyses_the_callees_of_its_findings_alone() {
    let quiet: Vec<_> = RUN_WORKSPACE
        .into_iter()
        .filter(|(name, _)| !matches!(*name, "main.p" | "top.p"))
        .collect();
    assert_eq!(analysed("no finding asks", &quiet), 0);
    // `a.p`, `b.p`, `writes.p` and `lib.p`, each once for both askers.
    assert_eq!(analysed("two files ask", &RUN_WORKSPACE), 4);
}
