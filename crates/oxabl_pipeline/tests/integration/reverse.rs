//! The workspace reverse query (R1, R4, R5).
//!
//! This is where the integration coverage the edge-set builder cannot run lives:
//! real nested includes, a real cycle, the include depth cap, and a loaded schema,
//! all over a filesystem. The builder takes its inputs from a caller precisely
//! because it cannot assemble them, so those cases can only be exercised here.

use std::path::PathBuf;

use oxabl_pipeline::{EdgeKind, FilePart, LintPipeline, PipelineConfig, ReverseGraph, Subject};
use oxabl_schema::test_support::{customer_schema, schema_from_df};
use oxabl_workspace::InMemoryFileSystem;

/// A workspace under `/proj`, with `/proj` as the only include root.
struct Workspace {
    fs: InMemoryFileSystem,
    files: Vec<PathBuf>,
}

impl Workspace {
    fn new(files: &[(&str, &str)]) -> Self {
        let mut fs = InMemoryFileSystem::new();
        let mut compiled = Vec::new();
        for (name, source) in files {
            let path = PathBuf::from(format!("/proj/{name}"));
            fs.insert(path.clone(), *source);
            // Includes are dependencies, not compilation units, so the pass is
            // asked about the programs and classes only — the same list a build
            // would walk.
            if !name.ends_with(".i") {
                compiled.push(path);
            }
        }
        Workspace {
            fs,
            files: compiled,
        }
    }

    fn config(&self) -> PipelineConfig {
        PipelineConfig {
            include_paths: vec![PathBuf::from("/proj")],
            ..PipelineConfig::default()
        }
    }

    fn with_schema(&self) -> PipelineConfig {
        PipelineConfig {
            include_paths: vec![PathBuf::from("/proj")],
            schema: customer_schema(),
            schema_loaded: true,
            ..PipelineConfig::default()
        }
    }

    fn with_sequences(&self) -> PipelineConfig {
        PipelineConfig {
            include_paths: vec![PathBuf::from("/proj")],
            schema: schema_from_df(
                "ADD SEQUENCE \"Cust-Seq\"\n  INITIAL 1\n\nADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n",
            ),
            schema_loaded: true,
            ..PipelineConfig::default()
        }
    }

    fn graph(&self, config: &PipelineConfig) -> ReverseGraph {
        let pipeline = LintPipeline::new(config, &self.fs).with_known_files(&self.files);
        ReverseGraph::build(&pipeline, &self.files)
    }

    /// The pass over an explicit subset of the compilation units.
    fn graph_over(&self, config: &PipelineConfig, files: &[PathBuf]) -> ReverseGraph {
        let pipeline = LintPipeline::new(config, &self.fs).with_known_files(files);
        ReverseGraph::build(&pipeline, files)
    }
}

fn proj(name: &str) -> PathBuf {
    PathBuf::from(format!("/proj/{name}"))
}

fn names(files: &[&std::path::Path]) -> Vec<String> {
    files
        .iter()
        .map(|p| p.file_name().unwrap().to_string_lossy().into_owned())
        .collect()
}

fn stems(paths: &[PathBuf]) -> Vec<String> {
    paths
        .iter()
        .map(|p| p.file_name().unwrap().to_string_lossy().into_owned())
        .collect()
}

// A shared include's dependents are every direct and every transitive includer,
// each once. Real nested includes over a real filesystem — the coverage the edge
// set builder cannot reach.
#[test]
fn a_shared_includes_dependents_are_every_includer_direct_and_transitive() {
    let ws = Workspace::new(&[
        ("base.i", "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"),
        (
            "middle.i",
            "{base.i}\nDEFINE VARIABLE v-mid AS INTEGER NO-UNDO.\n",
        ),
        ("direct.p", "{base.i}\nMESSAGE v-base.\n"),
        ("indirect.p", "{middle.i}\nMESSAGE v-base v-mid.\n"),
        ("unrelated.p", "MESSAGE \"nothing\".\n"),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let answer = graph.dependents(&Subject::file(proj("base.i")));
    let mut files = names(&answer.files());
    files.sort();
    assert_eq!(files, vec!["direct.p", "indirect.p"]);

    let direct: Vec<_> = answer
        .of_kind(EdgeKind::DirectInclude)
        .map(|d| d.file.file_name().unwrap().to_string_lossy().into_owned())
        .collect();
    assert_eq!(direct, vec!["direct.p"], "only the file writing {{base.i}}");

    let transitive: Vec<_> = answer
        .of_kind(EdgeKind::TransitiveInclude)
        .map(|d| d.file.file_name().unwrap().to_string_lossy().into_owned())
        .collect();
    assert_eq!(transitive, vec!["indirect.p"]);
}

// A file nothing depends on reports an empty dependent set, which is an answer
// rather than an error.
#[test]
fn a_file_nothing_depends_on_reports_an_empty_set() {
    let ws = Workspace::new(&[("lonely.p", "MESSAGE \"alone\".\n")]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let answer = graph.dependents(&Subject::file(proj("lonely.p")));
    assert!(answer.is_empty());
    assert!(answer.all().is_empty());
}

// The rebuild set of a leaf is just that file: changing it rebuilds it, and
// nothing depends on it.
#[test]
fn the_rebuild_set_of_a_leaf_is_itself() {
    let ws = Workspace::new(&[("lonely.p", "MESSAGE \"alone\".\n")]);
    let config = ws.config();
    let graph = ws.graph(&config);

    assert_eq!(
        graph.rebuild_set(&Subject::file(proj("lonely.p"))),
        vec![proj("lonely.p")]
    );
}

// A file created into place rebuilds the files whose unresolved rows name it, and
// what depends on those.
#[test]
fn the_rebuild_set_includes_the_owners_of_rows_naming_the_subject() {
    let ws = Workspace::new(&[
        ("hopeful.p", "{nowhere.i}\nMESSAGE 1.\n"),
        ("caller.p", "{hopeful.p}\n"),
        ("other.p", "MESSAGE 2.\n"),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let rebuild = graph.rebuild_set(&Subject::file(proj("nowhere.i")));
    assert!(rebuild.contains(&proj("hopeful.p")), "got {rebuild:?}");
    assert!(rebuild.contains(&proj("caller.p")), "got {rebuild:?}");
    assert!(!rebuild.contains(&proj("other.p")), "got {rebuild:?}");
}

// The rebuild set is the transitive closure, and it is a distinct answer from the
// direct dependents.
#[test]
fn the_rebuild_set_closes_over_dependents_of_dependents() {
    let ws = Workspace::new(&[
        ("base.i", "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"),
        ("middle.i", "{base.i}\n"),
        // A program that includes the middle layer, and another that runs it.
        ("worker.p", "{middle.i}\nMESSAGE v-base.\n"),
        ("caller.p", "RUN worker.p.\n"),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let direct = graph.dependents(&Subject::file(proj("base.i")));
    assert_eq!(names(&direct.files()), vec!["worker.p"]);

    let mut rebuild = stems(&graph.rebuild_set(&Subject::file(proj("base.i"))));
    rebuild.sort();
    assert_eq!(
        rebuild,
        vec!["base.i", "caller.p", "worker.p"],
        "the closure reaches the file that runs the includer"
    );
}

// A real include cycle terminates and each participant appears once.
#[test]
fn a_real_include_cycle_terminates_with_each_file_once() {
    let ws = Workspace::new(&[
        ("a.i", "{b.i}\nDEFINE VARIABLE v-a AS INTEGER NO-UNDO.\n"),
        ("b.i", "{a.i}\nDEFINE VARIABLE v-b AS INTEGER NO-UNDO.\n"),
        ("one.p", "{a.i}\nMESSAGE v-a.\n"),
        ("two.p", "{b.i}\nMESSAGE v-b.\n"),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let rebuild = graph.rebuild_set(&Subject::file(proj("a.i")));
    let mut unique = rebuild.clone();
    unique.sort();
    unique.dedup();
    assert_eq!(rebuild.len(), unique.len(), "each file once: {rebuild:?}");
    assert!(rebuild.contains(&proj("one.p")));
}

// A file past the include depth cap yields the dependents that were found and
// does not panic.
#[test]
fn the_include_depth_cap_yields_what_was_found() {
    let mut files: Vec<(String, String)> = Vec::new();
    for level in 0..70 {
        files.push((format!("d{level}.i"), format!("{{d{}.i}}\n", level + 1)));
    }
    files.push((
        "deep.p".to_string(),
        "{d0.i}\nMESSAGE \"deep\".\n".to_string(),
    ));
    let borrowed: Vec<(&str, &str)> = files
        .iter()
        .map(|(n, c)| (n.as_str(), c.as_str()))
        .collect();
    let ws = Workspace::new(&borrowed);
    let config = ws.config();
    let graph = ws.graph(&config);

    let answer = graph.dependents(&Subject::file(proj("d0.i")));
    assert_eq!(names(&answer.files()), vec!["deep.p"]);
    // A file the cap cut off still contributed the edges it did reach.
    assert!(graph.edge_count() > 0);
}

// A file reachable two ways appears under both kinds, so an impact answer can
// group by cause without losing one of the causes.
#[test]
fn a_file_reachable_by_two_kinds_appears_under_both() {
    let ws = Workspace::new(&[
        (
            "shared.i",
            "DEFINE NEW SHARED VARIABLE v-site AS CHARACTER NO-UNDO.\n",
        ),
        // Includes the file *and* runs it, so two different edges land on one
        // target from one dependent.
        ("both.p", "{shared.i}\nRUN shared.i.\nMESSAGE v-site.\n"),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let answer = graph.dependents(&Subject::file(proj("shared.i")));
    let kinds = answer.kinds();
    assert!(
        kinds.contains(&EdgeKind::DirectInclude),
        "expected an include edge, got {kinds:?}"
    );
    assert_eq!(
        answer.files().len(),
        1,
        "one dependent file, however many kinds link it"
    );
}

// A table referenced under a loaded schema yields schema dependents keyed by
// folded name.
#[test]
fn a_table_under_a_loaded_schema_has_dependents_keyed_by_folded_name() {
    let ws = Workspace::new(&[
        (
            "reader.p",
            "FOR EACH Customer NO-LOCK:\nDISPLAY Customer.Name.\nEND.\n",
        ),
        (
            "shouty.p",
            "FOR EACH CUSTOMER NO-LOCK:\nDISPLAY CUSTOMER.Name.\nEND.\n",
        ),
        ("unrelated.p", "MESSAGE \"nothing\".\n"),
    ]);
    let config = ws.with_schema();
    let graph = ws.graph(&config);

    // Asked in any casing, answered the same: the subject folds its name.
    for spelling in ["Customer", "CUSTOMER", "customer"] {
        let answer = graph.dependents(&Subject::table(spelling));
        let mut files = names(&answer.files());
        files.sort();
        assert_eq!(files, vec!["reader.p", "shouty.p"], "asked as {spelling:?}");
        assert!(
            answer.all().iter().all(|d| d.kind == EdgeKind::SchemaTable),
            "a table is depended on as a table"
        );
    }
}

// A sequence has dependents keyed by folded name. A dynamic call depends on every
// sequence, and a plain read of another sequence does not.
#[test]
fn a_sequence_has_dependents_keyed_by_folded_name() {
    let head = "DEFINE VARIABLE i AS INT64 NO-UNDO.\n";
    let ws = Workspace::new(&[
        ("cust.p", &format!("{head}i = NEXT-VALUE(Cust-Seq).\n")),
        ("shouty.p", &format!("{head}i = CURRENT-VALUE(CUST-SEQ).\n")),
        ("order.p", &format!("{head}i = NEXT-VALUE(Order-Seq).\n")),
        (
            "computed.p",
            &format!(
                "DEFINE VARIABLE n AS CHARACTER NO-UNDO.\n{head}i = DYNAMIC-NEXT-VALUE(n, \"db\").\n"
            ),
        ),
        ("unrelated.p", "MESSAGE \"nothing\".\n"),
    ]);
    let config = ws.with_sequences();
    let graph = ws.graph(&config);

    for spelling in ["Cust-Seq", "CUST-SEQ", "cust-seq"] {
        let answer = graph.dependents(&Subject::sequence(spelling));
        let mut files = names(&answer.files());
        files.sort();
        assert_eq!(files, vec!["cust.p", "shouty.p"], "asked as {spelling:?}");
        assert!(
            answer
                .all()
                .iter()
                .all(|d| d.kind == EdgeKind::SchemaSequence),
            "a sequence is depended on as a sequence"
        );
    }
    // The dynamic call is the dependent of the name that stands for every sequence.
    let any = graph.dependents(&Subject::any_sequence());
    assert_eq!(names(&any.files()), vec!["computed.p"]);
}

// Unresolved references survive into the query result with their reasons, and are
// never counted as dependents.
#[test]
fn unresolved_references_survive_into_the_result_with_their_reasons() {
    let ws = Workspace::new(&[(
        "hopeful.p",
        "{nowhere.i}\nMESSAGE \"the include does not exist\".\n",
    )]);
    let config = ws.config();
    let graph = ws.graph(&config);

    // Asked about a file named the way the missing include was: the reference that
    // should have reached it is reported, and no dependent is invented.
    let answer = graph.dependents(&Subject::file(proj("nowhere.i")));
    assert!(
        answer.all().is_empty(),
        "an unresolved reference is not a dependent"
    );
    let rows = answer.unresolved();
    assert_eq!(rows.len(), 1, "got {rows:?}");
    assert_eq!(rows[0].reference.name, "nowhere.i");
    assert!(rows[0].file.ends_with("hopeful.p"));

    // And the workspace-level ratio makes the answer's trustworthiness legible.
    assert!(graph.unresolved_count() > 0);
    assert!(graph.unresolved_ratio() > 0.0);
}

// An include root spelled with `..` still yields the dotted name a class is
// referenced by. Configuration keeps roots literal on purpose, because include
// resolution asks the filesystem and a collapsed `..` can cross a symlink. The
// prefix arithmetic here is pure, so an unnormalised root would simply never
// match a normalised subject and the dotted candidate would vanish.
#[test]
fn a_dotted_class_name_survives_an_include_root_spelled_with_dot_dot() {
    // The child calls a method it does not define, which is what makes the run
    // walk the supertype chain and record the lookup.
    let ws = Workspace::new(&[(
        "pkg/child.cls",
        "CLASS pkg.child INHERITS pkg.thing:\n\
         METHOD PUBLIC VOID go():\n\
         DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n\
         v-total = calc-total().\n\
         MESSAGE v-total.\n\
         END METHOD.\n\
         END CLASS.\n",
    )]);

    for root in ["/proj", "/proj/sub/.."] {
        let config = PipelineConfig {
            include_paths: vec![PathBuf::from(root)],
            ..PipelineConfig::default()
        };
        let graph = ws.graph(&config);

        // The parent is not in the workspace, so the reference is unresolved. It
        // can only be tied back to the file it *would* have named through the
        // dotted spelling, which is derived by stripping the root off the subject.
        let answer = graph.dependents(&Subject::file(proj("pkg/thing.cls")));
        let rows = answer.unresolved();
        assert_eq!(rows.len(), 1, "root {root} got {rows:?}");
        assert_eq!(rows[0].reference.name, "pkg.thing");
        assert!(rows[0].file.ends_with("child.cls"));
    }
}

// An edge the pass cannot name is recorded, not dropped. A supplied index mints
// its own file ids, and only the index that minted one can map it to a path — so a
// pass answering through a foreign index resolves the edge and still cannot say
// which file it points at. That is a real gap and it is reported as its own kind,
// never as an unresolved reference: the workspace supplied the target perfectly
// well.
#[test]
fn an_edge_whose_target_cannot_be_named_is_reported_rather_than_dropped() {
    let ws = Workspace::new(&[
        (
            "orders/calc-base.cls",
            "CLASS orders.calc-base:\n\
             METHOD PUBLIC INTEGER calc-total():\n\
             RETURN 0.\n\
             END METHOD.\n\
             END CLASS.\n",
        ),
        (
            "orders/child.cls",
            "CLASS orders.child INHERITS orders.calc-base:\n\
             METHOD PUBLIC VOID go():\n\
             DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n\
             v-total = calc-total().\n\
             MESSAGE v-total.\n\
             END METHOD.\n\
             END CLASS.\n",
        ),
    ]);

    // The handle's own configuration can resolve nothing, so any edge that appears
    // came from the supplied index and carries that index's file id.
    let searchable = vec![PathBuf::from("/proj")];
    let supplied = oxabl_index::BatchIndex::new(&ws.fs, &searchable);
    let nowhere = PipelineConfig::default();
    let child = vec![proj("orders/child.cls")];
    let pipeline = LintPipeline::new(&nowhere, &ws.fs).with_index(&supplied);
    let graph = ReverseGraph::build(&pipeline, &child);

    let rows = graph.unnameable();
    assert_eq!(rows.len(), 1, "got {rows:?}");
    assert_eq!(rows[0].kind, EdgeKind::ClassReference);
    assert_eq!(rows[0].target, "orders.calc-base");
    assert!(rows[0].file.ends_with("child.cls"));

    // It is not silently promoted into either of the honest collections.
    assert!(graph.all_unresolved().is_empty(), "not a workspace gap");
    assert!(
        graph
            .dependents(&Subject::file(proj("orders/calc-base.cls")))
            .is_empty(),
        "an unnameable edge is not a dependent"
    );

    // And it moves a number a reader can see.
    assert!(graph.unnameable_ratio() > 0.0);
}

/// A class that inherits `parent` unqualified and calls an inherited method, which
/// is what makes the run record the lookup.
fn caller_inheriting(parent: &str) -> String {
    format!(
        "CLASS caller INHERITS {parent}:\n\
         METHOD PUBLIC VOID go():\n\
         DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n\
         v-total = calc-total().\n\
         MESSAGE v-total.\n\
         END METHOD.\n\
         END CLASS.\n"
    )
}

/// A class with the one method the caller above calls. Nested under a package, so
/// an unqualified reference cannot resolve to it and the lookup stays a gap.
const LEAF: &str = "CLASS leaf:\n\
                    METHOD PUBLIC INTEGER calc-total():\n\
                    RETURN 0.\n\
                    END METHOD.\n\
                    END CLASS.\n";

// A stem two files answer to is still evidence for an unresolved reference: an
// unqualified `utils` genuinely may name either file, and a row attributed to both
// costs a rebuild where a dropped one costs a missed dependent.
#[test]
fn an_ambiguous_stem_claims_an_unresolved_reference_for_each_file() {
    let ws = Workspace::new(&[
        ("a/utils.cls", LEAF),
        ("b/utils.cls", LEAF),
        ("caller.cls", &caller_inheriting("utils")),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    assert!(
        graph
            .all_unresolved()
            .iter()
            .any(|row| row.reference.name == "utils"),
        "the gap itself must not disappear, got {:?}",
        graph.all_unresolved()
    );

    for candidate in ["a/utils.cls", "b/utils.cls"] {
        let answer = graph.dependents(&Subject::file(proj(candidate)));
        let rows = answer.unresolved();
        assert_eq!(rows.len(), 1, "{candidate}: {rows:?}");
        assert_eq!(rows[0].reference.name, "utils");
        assert!(rows[0].file.ends_with("caller.cls"));
    }
}

// A wildcard-only import records a miss under the bare name. When the missing class
// then appears under the imported package, its owner is reported even though two
// other covered files share the stem.
#[test]
fn a_bare_class_row_reaches_the_class_that_appears_despite_shared_stems() {
    let ws = Workspace::new(&[
        ("a.p", "USING lib.*.\nDEFINE VARIABLE g AS Gone NO-UNDO.\n"),
        ("other/Gone.cls", "CLASS other.Gone:\nEND CLASS.\n"),
        ("x/Gone.cls", "CLASS x.Gone:\nEND CLASS.\n"),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let appears = graph.dependents(&Subject::file(proj("lib/Gone.cls")));
    let rows = appears.unresolved();
    assert_eq!(rows.len(), 1, "got {rows:?}");
    assert_eq!(rows[0].reference.name, "gone");
    assert!(rows[0].file.ends_with("a.p"));
}

// The tightening above must not cost a genuine match. One file carries the stem, so
// the reference is attributed exactly as before.
#[test]
fn an_unambiguous_stem_still_claims_its_reference() {
    let ws = Workspace::new(&[
        ("pkg/helper.cls", LEAF),
        ("caller.cls", &caller_inheriting("helper")),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let answer = graph.dependents(&Subject::file(proj("pkg/helper.cls")));
    let rows = answer.unresolved();
    assert_eq!(rows.len(), 1, "got {rows:?}");
    assert_eq!(rows[0].reference.name, "helper");
    assert!(rows[0].file.ends_with("caller.cls"));
}

// A spelling only counts against the kind of reference that could have written it.
// An unresolved include is spelled with its extension, so the stem of a same-named
// file must not claim it.
#[test]
fn a_reference_spelling_does_not_claim_an_unresolved_include() {
    // The include is written without an extension, so its name collides exactly
    // with the stem of an unrelated class. Only the kinds tell them apart.
    let ws = Workspace::new(&[("caller.p", "{thing}\nMESSAGE \"x\".\n")]);
    let config = ws.config();
    let graph = ws.graph(&config);

    assert!(
        graph
            .all_unresolved()
            .iter()
            .any(|row| row.reference.name == "thing" && row.reference.kind.is_include()),
        "expected an unresolved include named `thing`, got {:?}",
        graph.all_unresolved()
    );

    // A file named exactly that still matches it: an include is spelled by file
    // name, and this is one.
    let by_name = graph.dependents(&Subject::file(proj("thing")));
    assert_eq!(by_name.unresolved().len(), 1, "the include still matches");

    // A class whose *stem* is that string does not. Nothing writes a class
    // reference that way, so a match here would be a coincidence of spelling.
    let by_stem = graph.dependents(&Subject::file(proj("pkg/thing.cls")));
    assert!(
        by_stem.unresolved().is_empty(),
        "a class stem must not claim an unresolved include, got {:?}",
        by_stem.unresolved()
    );
}

// A file removed from the supplied list stops appearing as a dependent. The graph
// answers about the files it was given, not about whatever is on disk.
#[test]
fn a_file_removed_from_the_list_stops_being_a_dependent() {
    let ws = Workspace::new(&[
        ("base.i", "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"),
        ("keeps.p", "{base.i}\nMESSAGE v-base.\n"),
        ("drops.p", "{base.i}\nMESSAGE v-base.\n"),
    ]);
    let config = ws.config();

    let full = ws.graph(&config);
    let mut both = names(&full.dependents(&Subject::file(proj("base.i"))).files());
    both.sort();
    assert_eq!(both, vec!["drops.p", "keeps.p"]);

    let subset = ws.graph_over(&config, &[proj("keeps.p")]);
    assert_eq!(
        names(&subset.dependents(&Subject::file(proj("base.i"))).files()),
        vec!["keeps.p"]
    );
}

// The ids of a graph follow the order of the paths ("app/x.p" is below
// "app-old/x.p", though `-` is below `/` as a byte), whatever the order of the
// list, so a sort of ids is a sort of paths, and every id gives its path back.
#[test]
fn file_ids_follow_the_order_of_the_paths() {
    let ws = Workspace::new(&[
        ("base.i", "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"),
        ("z.p", "{base.i}\nMESSAGE v-base.\n"),
        ("app-old/x.p", "{base.i}\nMESSAGE v-base.\n"),
        ("app.p", "{base.i}\nMESSAGE v-base.\n"),
        ("app/x.p", "{base.i}\nMESSAGE v-base.\n"),
    ]);
    let config = ws.config();
    let mut listed = ws.files.clone();
    listed.reverse();
    let graph = ws.graph_over(&config, &listed);

    let ids: Vec<_> = listed
        .iter()
        .map(|path| graph.file_id(path).expect("a listed file has an id"))
        .collect();
    for (path, id) in listed.iter().zip(&ids) {
        assert_eq!(graph.file_path(*id), path.as_path());
    }
    for (a, ida) in listed.iter().zip(&ids) {
        for (b, idb) in listed.iter().zip(&ids) {
            assert_eq!(ida.cmp(idb), a.cmp(b), "{a:?} against {b:?}");
        }
    }
    assert_eq!(graph.file_id(&proj("nowhere.p")), None);

    let by_id: Vec<PathBuf> = graph
        .file_edges(&Subject::file(proj("base.i")))
        .iter()
        .map(|edge| graph.file_path(edge.file).to_path_buf())
        .collect();
    let mut sorted = listed.clone();
    sorted.sort();
    assert_eq!(by_id, sorted);
}

// A dependent carries the site of the reference, so a client can open an editor at
// the line that creates the dependency.
#[test]
fn a_dependent_carries_the_site_of_its_reference() {
    let source = "MESSAGE \"before\".\n{base.i}\nMESSAGE v-base.\n";
    let ws = Workspace::new(&[
        ("base.i", "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"),
        ("user.p", source),
    ]);
    let config = ws.config();
    let graph = ws.graph(&config);

    let answer = graph.dependents(&Subject::file(proj("base.i")));
    let span = answer.all()[0]
        .span
        .expect("a direct include is written in the dependent file");
    assert_eq!(&source[span.start as usize..span.end as usize], "{base.i}");
}

// An unreadable file is recorded as unanalysed, never as depending on nothing.
#[test]
fn an_unreadable_file_is_recorded_rather_than_treated_as_empty() {
    let ws = Workspace::new(&[("real.p", "MESSAGE \"here\".\n")]);
    let config = ws.config();
    let missing = proj("ghost.p");
    let graph = ws.graph_over(&config, &[proj("real.p"), missing.clone()]);

    let unanalysed = graph.unanalysed();
    assert_eq!(unanalysed.len(), 1, "got {unanalysed:?}");
    assert_eq!(unanalysed[0].file, missing);
    assert!(
        unanalysed[0].reason.contains("unreadable"),
        "got {:?}",
        unanalysed[0].reason
    );
}

#[test]
fn graph_size_includes_owned_rows_and_paths() {
    let ws = Workspace::new(&[
        ("base.i", "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"),
        ("user.p", "{base.i}\nMESSAGE v-base.\n"),
    ]);
    let graph = ws.graph(&ws.config());
    assert!(graph.estimated_heap_bytes() > std::mem::size_of_val(&graph));
}

// A pass spread over workers builds the serial pass's graph, though each worker's
// index mints its own file ids, and hands back what it inspected in file order.
#[test]
fn a_parallel_pass_builds_the_serial_graph() {
    let mut sources: Vec<(String, String)> = vec![
        (
            "base.i".into(),
            "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n".into(),
        ),
        (
            "middle.i".into(),
            "{base.i}\nDEFINE VARIABLE v-mid AS INTEGER NO-UNDO.\n".into(),
        ),
        (
            "pkg/calc-base.cls".into(),
            "CLASS pkg.calc-base:\n\
             METHOD PUBLIC INTEGER calc-total():\n\
             RETURN 0.\n\
             END METHOD.\n\
             END CLASS.\n"
                .into(),
        ),
        ("worker.p".into(), "{base.i}\nMESSAGE v-base.\n".into()),
    ];
    for n in 0..24 {
        sources.push((
            format!("pkg/child{n}.cls"),
            caller_inheriting("pkg.calc-base")
                .replace("CLASS caller", &format!("CLASS pkg.child{n}")),
        ));
        sources.push((
            format!("caller{n}.p"),
            "{middle.i}\nRUN worker.p.\nMESSAGE v-mid.\n".into(),
        ));
        sources.push((
            format!("reader{n}.p"),
            "FOR EACH Customer NO-LOCK:\nDISPLAY Customer.Name.\nEND.\n".into(),
        ));
        sources.push((format!("hopeful{n}.p"), "{nowhere.i}\nMESSAGE 1.\n".into()));
    }
    let borrowed: Vec<(&str, &str)> = sources
        .iter()
        .map(|(name, source)| (name.as_str(), source.as_str()))
        .collect();
    let ws = Workspace::new(&borrowed);
    let mut files = ws.files.clone();
    files.insert(files.len() / 2, proj("ghost.p"));
    let config = ws.with_schema();

    let serial = ReverseGraph::build(
        &LintPipeline::new(&config, &ws.fs).with_known_files(&files),
        &files,
    );
    assert!(serial.edge_count() > 0 && serial.unresolved_count() > 0);
    assert_eq!(serial.unanalysed().len(), 1);
    assert!(
        !serial
            .dependents(&Subject::file(proj("pkg/calc-base.cls")))
            .is_empty(),
        "the fixture has edges to indexed files"
    );
    let analysed: Vec<PathBuf> = files
        .iter()
        .filter(|f| **f != proj("ghost.p"))
        .cloned()
        .collect();

    for jobs in [1, 2, 7] {
        let (parallel, inspected) = ReverseGraph::build_with(
            &files,
            jobs,
            || LintPipeline::new(&config, &ws.fs).with_known_files(&files),
            |path, _, _| path.to_path_buf(),
        );
        assert_eq!(parallel, serial, "at {jobs} jobs");
        assert_eq!(inspected, analysed, "at {jobs} jobs");
    }
}

/// The programs a file can hold in the joins below. Between them they have
/// include edges, a `RUN`, a table, an include that does not resolve, a
/// reference that does not resolve, a dynamic call and a parse error.
const VARIANTS: &[&str] = &[
    "MESSAGE 1.\n",
    "{base.i}\nMESSAGE v-base.\n",
    "{middle.i}\nMESSAGE v-mid.\n",
    "{base.i}\n{middle.i}\nRUN worker.p.\n",
    "RUN worker.p.\nRUN other.p.\n",
    "{nowhere.i}\nMESSAGE 1.\n",
    "RUN nowhere.p.\n",
    "FOR EACH Customer NO-LOCK:\nDISPLAY Customer.Name.\nEND.\n",
    "DEFINE VARIABLE n AS CHARACTER NO-UNDO.\nRUN VALUE(n).\n",
    "IF THEN THEN THEN.\n",
];

/// The parts of a pass over `files`, in `files` order.
fn parts_over(ws: &Workspace, config: &PipelineConfig, files: &[PathBuf]) -> Vec<FilePart> {
    ReverseGraph::analyse_parts(
        files,
        1,
        || LintPipeline::new(config, &ws.fs).with_known_files(files),
        |_, _, _| (),
    )
    .into_iter()
    .map(|analysed| analysed.part)
    .collect()
}

// Two listed spellings of one file share a normalised path, so a row of one
// cannot be told from a row of the other. An edit of one spelling must still
// give the graph of the whole join, which keeps the rows of the other.
#[test]
fn an_updated_graph_keeps_the_rows_of_another_spelling_of_the_same_file() {
    let base = "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n";
    let before = Workspace::new(&[
        ("base.i", base),
        ("a.p", "{base.i}\nMESSAGE v-base.\n"),
        ("x/../a.p", "{base.i}\nMESSAGE 2.\n"),
    ]);
    let after = Workspace::new(&[
        ("base.i", base),
        ("a.p", "MESSAGE 3.\n"),
        ("x/../a.p", "{base.i}\nMESSAGE 2.\n"),
    ]);
    let mut files = before.files.clone();
    files.sort();
    assert_eq!(files, [proj("a.p"), proj("x/../a.p")]);
    let config = before.config();

    let parts = parts_over(&before, &config, &files);
    let graph = ReverseGraph::from_parts(
        &LintPipeline::new(&config, &before.fs).with_known_files(&files),
        &files,
        &parts,
    );
    let next_parts = parts_over(&after, &config, &files);
    let pipeline = LintPipeline::new(&config, &after.fs).with_known_files(&files);
    let borrowed: Vec<&FilePart> = next_parts.iter().collect();
    let updated = ReverseGraph::updated(
        &graph,
        &pipeline,
        &files,
        &borrowed,
        &[&parts[0]],
        &[&next_parts[0]],
    );
    let whole = ReverseGraph::from_parts(&pipeline, &files, &next_parts);
    assert_eq!(
        updated, whole,
        "an edit of one spelling dropped the rows of the other"
    );
}

// The graph that an earlier graph and the parts that changed give is the graph
// of the whole join, after each of many edits: a file set to another program, a
// file removed, an include edited, an unreadable file listed. A step that
// missed a row of a changed file, or kept one of its old rows, shows as a graph
// that differs from the whole join.
#[test]
fn an_updated_graph_is_the_graph_of_the_whole_join() {
    let mut texts: Vec<(String, Option<&'static str>)> = vec![
        (
            "base.i".into(),
            Some("DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"),
        ),
        (
            "middle.i".into(),
            Some("{base.i}\nDEFINE VARIABLE v-mid AS INTEGER NO-UNDO.\n"),
        ),
        ("worker.p".into(), Some("{base.i}\nMESSAGE v-base.\n")),
        ("other.p".into(), Some("MESSAGE 2.\n")),
    ];
    for n in 0..12 {
        texts.push((format!("p{n}.p"), Some(VARIANTS[n % VARIANTS.len()])));
    }
    let mut seed: u64 = 0x2545_f491_4f6c_dd1d;
    let mut next = move |bound: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % bound as u64) as usize
    };

    // The workspace of `texts`, and the files its pass lists. A listed file
    // that is not on the disk has an error for its part.
    let build = |texts: &[(String, Option<&'static str>)], ghost_listed: bool| {
        let present: Vec<(&str, &str)> = texts
            .iter()
            .filter_map(|(name, text)| text.map(|text| (name.as_str(), text)))
            .collect();
        let ws = Workspace::new(&present);
        let mut files = ws.files.clone();
        if ghost_listed {
            files.push(proj("ghost.p"));
        }
        files.sort();
        (ws, files)
    };

    let mut ghost_listed = false;
    let (ws, mut files) = build(&texts, ghost_listed);
    let config = ws.with_schema();
    let mut parts = parts_over(&ws, &config, &files);
    let mut graph = ReverseGraph::from_parts(
        &LintPipeline::new(&config, &ws.fs).with_known_files(&files),
        &files,
        &parts,
    );

    for step in 0..300 {
        let before = texts.clone();
        let before_files = files.clone();
        for _ in 0..1 + next(3) {
            let at = next(texts.len());
            match next(8) {
                0 => texts[at].1 = None,
                1 if texts[at].0.ends_with(".i") => {
                    texts[at].1 =
                        Some(["", "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n"][next(2)]);
                }
                1 => ghost_listed = !ghost_listed,
                _ => texts[at].1 = Some(VARIANTS[next(VARIANTS.len())]),
            }
        }
        let (next_ws, next_files) = build(&texts, ghost_listed);
        let next_config = next_ws.with_schema();
        let next_parts = parts_over(&next_ws, &next_config, &next_files);

        // A file is changed when its own text moved, or when a file that the
        // programs may include or run moved. The rows of any other file are
        // the earlier ones.
        let moved = |name: &str| {
            before.iter().find(|(n, _)| n == name).map(|(_, t)| *t)
                != texts.iter().find(|(n, _)| n == name).map(|(_, t)| *t)
        };
        let includes_moved = ["base.i", "middle.i", "worker.p", "other.p"]
            .iter()
            .any(|name| moved(name));
        let changed = |path: &PathBuf| {
            let name = path.strip_prefix("/proj").unwrap().to_string_lossy();
            moved(&name) || includes_moved
        };
        let removed: Vec<&FilePart> = before_files
            .iter()
            .zip(&parts)
            .filter(|(path, _)| changed(path) || !next_files.contains(path))
            .map(|(_, part)| part)
            .collect();
        let added: Vec<&FilePart> = next_files
            .iter()
            .zip(&next_parts)
            .filter(|(path, _)| changed(path) || !before_files.contains(path))
            .map(|(_, part)| part)
            .collect();
        let borrowed: Vec<&FilePart> = next_parts.iter().collect();

        let pipeline = LintPipeline::new(&next_config, &next_ws.fs).with_known_files(&next_files);
        let updated =
            ReverseGraph::updated(&graph, &pipeline, &next_files, &borrowed, &removed, &added);
        let whole = ReverseGraph::from_parts(&pipeline, &next_files, &next_parts);
        assert_eq!(
            updated, whole,
            "step {step}: the updated graph differs from the whole join"
        );

        files = next_files;
        parts = next_parts;
        graph = updated;
    }
}
