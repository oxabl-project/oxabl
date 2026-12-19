//! The workspace pass after an edit, through the daemon's own entry point.
//!
//! The daemon keeps one workspace pass for each root (`methods::reference_graph`
//! is the call that find references, the reference lenses and the call hierarchy
//! make to get it). An edit of an open buffer makes the next call run a pass
//! again. These benches time that one call, after one edit, on a workspace of
//! 1,200 roots that `oxabl_bench::generate` writes once in the setup:
//!
//! - `edit_pass/leaf`: the edited program is run by two other programs.
//! - `edit_pass/shared_include`: the edited file is a hot include that
//!   hundreds of the roots read.
//! - `edit_pass/shared_include_comment`: as `shared_include`, but the edit
//!   adds a comment line and no token, so the pass keeps the parts of the
//!   roots that read the include (`docs/design/workspace-pass.md`,
//!   "Token-equal edits").
//! - `edit_pass/no_edit`: no edit between two calls. The stored pass is current.
//! - `edit_pass/leaf_large_schema`: as `leaf`, on a workspace whose schema has
//!   1,230 tables. What a pass does for a schema, whatever the edit, is the
//!   difference from `leaf`.
//!
//! The edit is the one an editor makes: `Session::set_buffer` with new text for
//! a file that is open. Each call of the setup makes new text, so each iteration
//! is a real change. Nothing is saved to disk in the timed part.
//!
//! **File-system calls.** The pass reads `oxabl.toml`, walks the root and reads
//! the files through the real file system: the daemon has no in-memory file
//! system for a pass, and the workspace is written once, in the setup, to a
//! temporary directory. The edited file is the open buffer, so its text does not
//! come from disk. A pass still stats and lists; CodSpeed's simulation leaves
//! those calls out and warns that the bench is dominated by system calls, so
//! the wall time of `cargo bench` is the number to read for the whole cost.
//!
//! **One thread.** The daemon analyses the files of a pass on as many threads
//! as the machine has cores. CodSpeed's simulation counts the instructions of
//! the thread that runs the bench and none of a worker's, so a bench on the
//! default threads times the stat sweep and little else, and it reads the same
//! before and after a change that makes the pass analyse fewer files. The bench
//! calls `methods::limit_pass_jobs(1)`: the pass then runs on the calling
//! thread, and the timed part holds all of its work. The graph is the same for
//! any thread count. The wall time of `cargo bench` is then the sum of the
//! work, not the time a daemon takes on many cores.
//!
//! The setup opens the edited buffers with the text of the files and runs one
//! full pass, so each timed call is a warm pass after an edit. No request asks
//! for the subtype index, so no pass starts a build of it, and each call
//! checks that.

use std::path::PathBuf;

use criterion::{BatchSize, Criterion, black_box, criterion_group, criterion_main};
use oxabl_bench::generate::{GenFile, Knobs, Preset, Workspace, generate};
use oxabl_daemon::SessionHost;
use oxabl_daemon::hierarchy::subtype_index_builds;
use oxabl_daemon::methods::{limit_pass_jobs, reference_graph};
use oxabl_daemon::session::canonical_root;

/// The tables of the schema of `leaf_large_schema`: those of a large real
/// schema.
const LARGE_SCHEMA_TABLES: usize = 1_230;

/// The roots that read `h0.i`: a hot include of the `ci` preset.
const SHARED_INCLUDE: &str = "inc/hot/h0.i";

/// The `ci` preset with `NEW SHARED` producers and their consumers, so the
/// pass builds the map of producers as it does on a real workspace. A new
/// workspace, so the pinned `ci` workspace of the other benches does not move.
/// `tables` is the size of its schema; `None` keeps the preset's.
fn knobs(tables: Option<usize>) -> Knobs {
    let preset = Preset::Ci.knobs();
    Knobs {
        programs: 1_100,
        classes: 100,
        lib_includes: 240,
        chain_programs: 40,
        shared_producers: 40,
        shared_vars: 4,
        shared_consumers: 20,
        tables: tables.unwrap_or(preset.tables),
        ..preset
    }
}

/// The text of a file with one more line at the end. A line of code, never a
/// comment, so the analysis reads it. `n` makes each text different.
fn edited(text: &str, n: u64) -> String {
    format!("{text}\nMESSAGE \"edit {n}\".\n")
}

/// The text of a file with one more comment line at the end: the same tokens.
fn commented(text: &str, n: u64) -> String {
    format!("{text}\n/* edit {n} */\n")
}

/// A program that exactly two other roots run, by the `RUN <path>` text of the
/// generated files.
fn leaf(workspace: &Workspace) -> &GenFile {
    workspace
        .files
        .iter()
        .filter(|file| file.root && file.path.ends_with(".p"))
        .find(|file| {
            let target = file.path.strip_prefix("src/").unwrap_or(&file.path);
            let call = format!("RUN {target} ");
            let readers = workspace
                .roots()
                .filter(|other| other.path != file.path && other.text.contains(&call))
                .count();
            readers == 2
        })
        .expect("the generated workspace has a program that two roots run")
}

/// A workspace root on disk, a host with a session for it, and one edited file.
struct Fixture {
    host: SessionHost,
    root: PathBuf,
    key: String,
    path: PathBuf,
    original: String,
    /// The edit of the `n`th call: [`edited`] or [`commented`].
    edit_of: fn(&str, u64) -> String,
    // Removes the directory when the fixture drops.
    _dir: tempfile::TempDir,
}

impl Fixture {
    fn new(workspace: &Workspace, edited_path: &str, edit_of: fn(&str, u64) -> String) -> Fixture {
        let dir = tempfile::tempdir().expect("a temporary directory");
        workspace
            .write(dir.path())
            .expect("the workspace is written");
        let root = canonical_root(dir.path()).expect("the root is on disk");
        let file = workspace.file(edited_path).expect("the file is generated");
        let path = root.join(&file.path);
        let key = path.to_string_lossy().into_owned();
        let host = SessionHost::new();
        host.with(|sessions| {
            let session = sessions.for_root(&root);
            // An editor registers the watch of the files, so a pass after an
            // edit keeps the list of files of the pass before.
            session.watch_files();
            session.set_buffer(&key, file.text.clone(), Some(path.clone()));
        });
        let fixture = Fixture {
            host,
            root,
            key,
            path,
            original: file.text.clone(),
            edit_of,
            _dir: dir,
        };
        // The first pass is the full one, outside the timed part.
        fixture.pass();
        fixture
    }

    /// The text of the `n`th edit. It differs from the text of every other edit.
    fn changed(&self, n: u64) -> String {
        (self.edit_of)(&self.original, n)
    }

    fn edit(&self, text: String) {
        self.host.with(|sessions| {
            sessions
                .for_root(&self.root)
                .set_buffer(&self.key, text, Some(self.path.clone()));
        });
    }

    /// One call for the workspace pass. An error or a refusal fails the bench:
    /// a bench that times a refusal reports a number that means nothing.
    fn pass(&self) -> usize {
        let graph = reference_graph(&self.host, &self.root)
            .expect("the pass runs")
            .expect("the workspace has include paths");
        assert!(
            graph.gaps.is_empty(),
            "the pass is current: {:?}",
            graph.gaps
        );
        // No request asked for the subtype index, so the pass starts no build
        // of it: the number is the pass alone.
        assert_eq!(subtype_index_builds(&self.host, &self.root), 0);
        graph.graph.tracked_files().len()
    }
}

fn edit_pass_benchmarks(c: &mut Criterion) {
    limit_pass_jobs(1);
    let workspace = generate(&knobs(None));
    assert_eq!(workspace.roots().count(), 1_200);
    let leaf_path = leaf(&workspace).path.clone();
    let shared = workspace
        .files
        .iter()
        .position(|file| file.path == SHARED_INCLUDE)
        .expect("the hot include is generated");
    let readers = workspace
        .files
        .iter()
        .filter(|file| file.includes.contains(&shared))
        .count();
    assert!(readers >= 100, "the shared include has {readers} readers");

    let mut group = c.benchmark_group("edit_pass");
    // A pass over 1,200 files takes tens of milliseconds at the least.
    group.sample_size(10);

    let large = generate(&knobs(Some(LARGE_SCHEMA_TABLES)));
    let large_leaf_path = leaf(&large).path.clone();
    let token: fn(&str, u64) -> String = edited;
    for (name, edited_workspace, edited_path, edit_of) in [
        ("leaf", &workspace, leaf_path.as_str(), token),
        ("shared_include", &workspace, SHARED_INCLUDE, token),
        (
            "shared_include_comment",
            &workspace,
            SHARED_INCLUDE,
            commented,
        ),
        ("leaf_large_schema", &large, large_leaf_path.as_str(), token),
    ] {
        let fixture = Fixture::new(edited_workspace, edited_path, edit_of);
        let tracked = fixture.pass();
        assert!(tracked >= 1_200, "{name}: the pass tracks {tracked} files");
        let mut edits = 0_u64;
        group.bench_function(name, |bencher| {
            bencher.iter_batched(
                || {
                    // New text for every call of the setup. CodSpeed's bencher
                    // calls the setup twice before a measured run and uses the
                    // second text, so two texts that alternate would make the
                    // measured edit equal to the buffer, and the pass would see
                    // no change.
                    edits += 1;
                    fixture.changed(edits)
                },
                |text| {
                    fixture.edit(text);
                    black_box(fixture.pass())
                },
                BatchSize::PerIteration,
            );
        });
    }

    {
        let fixture = Fixture::new(&workspace, &leaf_path, edited);
        group.bench_function("no_edit", |bencher| {
            bencher.iter(|| black_box(fixture.pass()));
        });
    }

    group.finish();
}

criterion_group!(benches, edit_pass_benchmarks);
criterion_main!(benches);
