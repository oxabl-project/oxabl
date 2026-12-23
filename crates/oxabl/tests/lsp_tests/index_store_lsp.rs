//! A second start of the language server on a workspace: the daemon reads the
//! facts of the last pass from the store, analyses only what changed since, and
//! gives the answers of a daemon with no store.
//!
//! All fixtures are synthetic.

use crate::common::wait;
use crate::incremental_pass_lsp::{
    CONFIG, UTIL, Workspace, answers_in, assert_same, catalog, fresh_answers_in, passes,
};
use crate::session;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

use serde_json::{Value, json};
use session::{Launch, Session};

const SCHEMA: &str = "ADD TABLE \"Customer\"\n\
    ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n";

/// The files that the sessions open. No test changes one on disk: the text of
/// an open buffer would stand for the file, and a stale record would not show.
const OPEN: [&str; 4] = ["app/Calc.cls", "consumer.p", "other.p", "producer.p"];

/// The store of one test, and the runs of the editor over it.
struct Store {
    dir: tempfile::TempDir,
}

/// What one start of the editor did and answered.
struct Run {
    /// `(analysed, files)` of the first pass.
    first: (usize, usize),
    answers: BTreeMap<String, Value>,
}

impl Store {
    fn new() -> Store {
        Store {
            dir: tempfile::tempdir().unwrap(),
        }
    }

    fn directory(&self) -> PathBuf {
        self.dir.path().join("index")
    }

    /// The facts files of every root.
    fn facts(&self) -> Vec<PathBuf> {
        let below = |directory: &Path| -> Vec<PathBuf> {
            std::fs::read_dir(directory)
                .into_iter()
                .flatten()
                .flatten()
                .map(|entry| entry.path())
                .collect()
        };
        below(&self.directory())
            .iter()
            .flat_map(|root| below(root))
            .filter(|path| {
                path.extension()
                    .is_some_and(|extension| extension == "facts")
            })
            .collect()
    }

    /// A new daemon over `ws` with this store and `env`, with [`OPEN`] open.
    fn session(&self, ws: &Workspace, env: &[(&str, &str)]) -> Session {
        self.session_of(None, ws, env)
    }

    fn session_of(&self, program: Option<&Path>, ws: &Workspace, env: &[(&str, &str)]) -> Session {
        let directory = self.directory();
        let mut all = vec![
            ("OXABL_TEST_PASS_COUNTS", "1"),
            ("OXABL_INDEX_STORE_DIR", directory.to_str().unwrap()),
            // A CI runner sets `CI`, which turns the store off.
            ("OXABL_CACHE_MODE", "developer"),
            ("OXABL_INDEX_STORE", "on"),
            // So that `end` does not wait ten minutes.
            ("OXABL_DAEMON_IDLE_TIMEOUT", "1s"),
        ];
        all.extend_from_slice(env);
        let launch = Launch {
            program,
            env: &all,
            ..Launch::default()
        };
        let params = json!({
            "capabilities": {"textDocument": {"codeLens": {"dynamicRegistration": false}}},
            "initializationOptions": {"referenceLenses": {"enable": true}}
        });
        let mut session = Session::launch_with(&ws.root, params, launch, |_| {})
            .await_initialize()
            .0;
        for name in OPEN {
            session.open(&ws.path(name), &ws.texts[name]);
        }
        session
    }

    fn written(&self) -> BTreeMap<PathBuf, Vec<u8>> {
        self.facts()
            .into_iter()
            .filter_map(|path| Some((path.clone(), std::fs::read(path).ok()?)))
            .collect()
    }

    /// One start of the editor, until its daemon has ended, which writes what
    /// waits for the store before it exits.
    fn run(&self, ws: &Workspace) -> Run {
        self.run_of(None, ws, &[])
    }

    fn run_of(&self, program: Option<&Path>, ws: &Workspace, env: &[(&str, &str)]) -> Run {
        let mut session = self.session_of(program, ws, env);
        let answers = answers_in(&mut session, ws, &OPEN);
        let first = passes(&session)[0];
        end(session);
        Run { first, answers }
    }
}

/// Close the editor and wait until its daemon ends on its own.
fn end(mut session: Session) {
    let daemon = session.daemon_pid().unwrap();
    session.end_client();
    wait::until("the daemon ends", || !session::is_running(daemon));
}

/// Change a file that no buffer holds, and wait for the pass that analyses it.
fn analyse_a_change(session: &mut Session, ws: &mut Workspace) {
    let seen = passes(session).len();
    change(ws, "third.p", "RUN lib/util.p.\n".to_owned());
    wait::until("the change is analysed", || {
        answers_in(session, ws, &OPEN);
        passes(session)[seen..]
            .iter()
            .any(|&(analysed, _)| analysed > 0)
    });
}

fn write(ws: &Workspace, name: &str, text: &str) {
    let path = ws.path(name);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, text).unwrap();
}

/// Replace the text of `name` on disk and in the buffer of the next start.
fn change(ws: &mut Workspace, name: &'static str, text: String) {
    write(ws, name, &text);
    ws.texts.insert(name, text);
}

#[test]
fn a_second_start_analyses_no_file_and_gives_the_same_answers() {
    let ws = Workspace::new();
    write(
        &ws,
        "oxabl.toml",
        &format!("{CONFIG}[workspace.schema]\nfiles = [\"shop.df\"]\n"),
    );
    write(&ws, "shop.df", SCHEMA);
    let store = Store::new();

    let cold = store.run(&ws);
    assert_eq!(cold.first, (ws.files(), ws.files()));
    let facts = store.facts();
    assert_eq!(facts.len(), 1, "one build and one root: {facts:?}");
    let written = std::fs::read(&facts[0]).unwrap();

    let warm = store.run(&ws);
    assert_eq!(warm.first, (0, ws.files()));
    assert_same(&warm.answers, &cold.answers, "a second start");
    assert_same(
        &warm.answers,
        &fresh_answers_in(&ws, &OPEN),
        "a second start",
    );
    assert_eq!(
        std::fs::read(&facts[0]).unwrap(),
        written,
        "a pass that analyses nothing writes nothing"
    );
}

/// A cold pass, `change` while no daemon runs, and a start that analyses
/// `analysed` files and answers as a daemon with no store does.
#[track_caller]
fn after_a_change(
    mut ws: Workspace,
    what: &str,
    analysed: usize,
    files: usize,
    make: impl FnOnce(&mut Workspace),
) {
    let store = Store::new();
    store.run(&ws);
    make(&mut ws);
    let warm = store.run(&ws);
    assert_eq!(warm.first, (analysed, files), "after {what}");
    assert_same(&warm.answers, &fresh_answers_in(&ws, &OPEN), what);
}

#[test]
fn a_changed_program_is_analysed_again() {
    let ws = Workspace::new();
    let files = ws.files();
    // `main.p` and `other.p` run it, so they read it.
    after_a_change(ws, "a change of a program", 3, files, |ws| {
        let text = format!("{UTIL}PROCEDURE extra:\n    RUN helper.\nEND PROCEDURE.\n");
        change(ws, "lib/util.p", text);
    });
}

#[test]
fn a_changed_include_analyses_the_files_that_read_it() {
    let ws = Workspace::new();
    let files = ws.files();
    after_a_change(ws, "a change of an include", 1, files, |ws| {
        change(
            ws,
            "defs.i",
            "PROCEDURE other:\nEND PROCEDURE.\n".to_owned(),
        );
    });
}

#[test]
fn a_removed_file_is_gone() {
    let ws = Workspace::new();
    let files = ws.files() - 1;
    after_a_change(ws, "the removal of a file", 0, files, |ws| {
        std::fs::remove_file(ws.path("third.p")).unwrap();
        ws.texts.remove("third.p");
    });
}

#[test]
fn a_new_file_is_analysed() {
    let ws = Workspace::new();
    let files = ws.files() + 1;
    after_a_change(ws, "a new file", 1, files, |ws| {
        change(ws, "fourth.p", "RUN lib/util.p.\n".to_owned());
    });
}

#[test]
fn a_new_include_earlier_on_the_include_path_is_read() {
    let ws = Workspace::new();
    write(
        &ws,
        "oxabl.toml",
        &CONFIG.replace("[\".\"]", "[\"first\", \".\"]"),
    );
    let files = ws.files();
    after_a_change(ws, "a new include on the include path", 1, files, |ws| {
        write(ws, "first/defs.i", "PROCEDURE other:\nEND PROCEDURE.\n");
    });
}

#[test]
fn new_text_of_the_same_size_and_the_old_time_is_analysed() {
    let ws = Workspace::new();
    let files = ws.files();
    after_a_change(ws, "a rewrite with the old time", 3, files, |ws| {
        let path = ws.path("lib/util.p");
        let modified = std::fs::metadata(&path).unwrap().modified().unwrap();
        let text = UTIL.replace("RUN helper.", "RUN doWork.");
        assert_eq!(text.len(), UTIL.len());
        change(ws, "lib/util.p", text);
        std::fs::File::options()
            .write(true)
            .open(&path)
            .unwrap()
            .set_modified(modified)
            .unwrap();
    });
}

/// With a lookup that ignores case, `main.p` finds `{Defs.i}` in a listing of
/// the root, so an entry that comes there analyses it again, and no other
/// start does.
#[test]
fn a_listed_directory_with_a_new_entry_analyses_the_files_that_listed_it() {
    let mut ws = Workspace::new();
    write(
        &ws,
        "oxabl.toml",
        &format!("{CONFIG}case_insensitive_lookup = true\n"),
    );
    let main = ws.texts["main.p"].replace("{defs.i}", "{Defs.i}");
    change(&mut ws, "main.p", main);
    let store = Store::new();
    let files = ws.files();
    store.run(&ws);
    assert_eq!(store.run(&ws).first, (0, files));
    change(&mut ws, "fourth.p", "MESSAGE \"fourth\".\n".to_owned());
    let warm = store.run(&ws);
    // The new file and `main.p`. A Windows file system finds `Defs.i` itself, so
    // the lookup lists no directory there.
    let analysed = if cfg!(windows) { 1 } else { 2 };
    assert_eq!(warm.first, (analysed, files + 1));
    assert_same(&warm.answers, &fresh_answers_in(&ws, &OPEN), "a new entry");
}

/// A cold pass, `make` while no daemon runs, and a start that analyses every
/// file.
#[track_caller]
fn cold_after(ws: Workspace, what: &str, make: impl FnOnce(&Workspace, &Store)) {
    let store = Store::new();
    store.run(&ws);
    make(&ws, &store);
    let next = store.run(&ws);
    assert_eq!(next.first, (ws.files(), ws.files()), "after {what}");
    assert_same(&next.answers, &fresh_answers_in(&ws, &OPEN), what);
}

#[test]
fn a_changed_configuration_analyses_every_file() {
    cold_after(Workspace::new(), "a change of oxabl.toml", |ws, _| {
        let text = format!("{CONFIG}[workspace.preprocessor]\nbatch-mode = true\n");
        write(ws, "oxabl.toml", &text);
    });
}

#[test]
fn a_changed_schema_analyses_every_file() {
    let ws = Workspace::new();
    write(
        &ws,
        "oxabl.toml",
        &format!("{CONFIG}[workspace.schema]\nfiles = [\"shop.df\"]\n"),
    );
    write(&ws, "shop.df", SCHEMA);
    cold_after(ws, "a change of a .df file", |ws, _| {
        let text = format!("{SCHEMA}ADD FIELD \"Name\" OF \"Customer\" AS character\n");
        write(ws, "shop.df", &text);
    });
}

#[test]
fn a_changed_dotnet_catalog_analyses_every_file() {
    let ws = Workspace::new();
    write(
        &ws,
        "oxabl.toml",
        &format!("{CONFIG}[dotnet]\ncatalog = \"catalog.json\"\n"),
    );
    write(&ws, "catalog.json", &catalog("Other.Thing"));
    cold_after(ws, "a change of the .NET catalog", |ws, _| {
        write(ws, "catalog.json", &catalog("Acme.Widget"));
    });
}

/// A copy has another inode, so it is another build. Windows knows a build by
/// its bytes.
#[cfg(unix)]
#[test]
fn another_build_has_its_own_store() {
    let ws = Workspace::new();
    let store = Store::new();
    store.run(&ws);
    let other = store.dir.path().join("oxabl");
    std::fs::copy(env!("CARGO_BIN_EXE_oxabl"), &other).unwrap();
    // A thread of another test can hold the file open for a moment.
    wait::until("the copy starts", || {
        std::process::Command::new(&other)
            .arg("--version")
            .output()
            .is_ok()
    });
    let copied = store.run_of(Some(&other), &ws, &[]);
    assert_eq!(copied.first, (ws.files(), ws.files()));
    assert_eq!(store.facts().len(), 2);
    assert_eq!(store.run(&ws).first, (0, ws.files()));
}

#[test]
fn a_damaged_store_costs_one_cold_pass() {
    type Damage = fn(&mut Vec<u8>);
    let damages: [(&str, Damage); 3] = [
        ("a short store", |bytes| bytes.truncate(bytes.len() / 2)),
        ("an empty store", |bytes| bytes.clear()),
        ("a changed byte", |bytes| {
            let middle = bytes.len() / 2;
            bytes[middle] ^= 1;
        }),
    ];
    let ws = Workspace::new();
    let store = Store::new();
    store.run(&ws);
    for (what, damage) in damages {
        let facts = store.facts().remove(0);
        let mut bytes = std::fs::read(&facts).unwrap();
        damage(&mut bytes);
        std::fs::write(&facts, &bytes).unwrap();
        let next = store.run(&ws);
        assert_eq!(next.first, (ws.files(), ws.files()), "after {what}");
        // The cold pass wrote a good store again.
        assert_eq!(store.run(&ws).first, (0, ws.files()), "after {what}");
    }
}

#[test]
fn a_store_that_is_off_is_not_written() {
    let ws = Workspace::new();
    let offs: [&[(&str, &str)]; 3] = [
        &[("OXABL_INDEX_STORE", "off")],
        &[("OXABL_CACHE_MODE", "read-only")],
        &[("OXABL_CACHE_MODE", "off")],
    ];
    for env in offs {
        let store = Store::new();
        store.run_of(None, &ws, env);
        assert!(!store.directory().exists(), "with {env:?}");
    }
}

/// A session whose first pass is stored, and the store as it is then.
fn stored_session(
    store: &Store,
    ws: &Workspace,
    delay_ms: &str,
) -> (Session, BTreeMap<PathBuf, Vec<u8>>) {
    let mut session = store.session(ws, &[("OXABL_TEST_INDEX_STORE_DELAY_MS", delay_ms)]);
    answers_in(&mut session, ws, &OPEN);
    wait::until("the first pass is stored", || !store.facts().is_empty());
    let written = store.written();
    (session, written)
}

#[test]
fn a_change_is_stored_when_the_session_ends_and_not_before() {
    let mut ws = Workspace::new();
    let store = Store::new();
    // The first pass is stored at once, whatever the delay is.
    let (mut session, first) = stored_session(&store, &ws, "3600000");

    analyse_a_change(&mut session, &mut ws);
    assert_eq!(store.written(), first, "the write waits");
    end(session);
    assert_ne!(store.written(), first, "the end of the session writes");

    let warm = store.run(&ws);
    assert_eq!(warm.first, (0, ws.files()));
    assert_same(
        &warm.answers,
        &fresh_answers_in(&ws, &OPEN),
        "a later write",
    );
}

#[test]
fn a_change_is_stored_when_no_more_passes_run() {
    let mut ws = Workspace::new();
    let store = Store::new();
    let (mut session, first) = stored_session(&store, &ws, "100");

    analyse_a_change(&mut session, &mut ws);
    wait::until("the change is stored", || store.written() != first);
}

/// A name that the store gives to a directory or a build.
fn name(digit: char) -> String {
    digit.to_string().repeat(64)
}

/// A file of `bytes` zero bytes in the store, last used `days` ago.
fn plant(store: &Store, root: &str, file: &str, days: u64, bytes: u64) -> PathBuf {
    let directory = store.directory().join(root);
    let mut private = std::fs::DirBuilder::new();
    private.recursive(true);
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut private, 0o700);
    private.create(&directory).unwrap();
    let path = directory.join(file);
    let planted = std::fs::File::create(&path).unwrap();
    planted.set_len(bytes).unwrap();
    make_older(&path, days);
    path
}

/// Move the time of a file that was just written `days` into the past. Returns
/// the time that it had.
fn make_older(path: &Path, days: u64) -> SystemTime {
    let file = std::fs::File::options().write(true).open(path).unwrap();
    let written = file.metadata().unwrap().modified().unwrap();
    let age = Duration::from_secs(days * 24 * 60 * 60);
    file.set_modified(written - age).unwrap();
    written
}

#[test]
fn a_start_that_reads_a_store_counts_as_a_use() {
    let ws = Workspace::new();
    let store = Store::new();
    store.run(&ws);
    let facts = store.facts().remove(0);
    let written = make_older(&facts, 31);

    // It analyses nothing, so it writes nothing.
    assert_eq!(store.run(&ws).first, (0, ws.files()));

    let used = std::fs::metadata(&facts).unwrap().modified().unwrap();
    assert!(used >= written, "the read sets the time of the store");
}

#[test]
fn a_root_that_was_not_used_for_30_days_is_removed() {
    let ws = Workspace::new();
    let store = Store::new();
    let facts = format!("{}.facts", name('1'));
    let old = plant(&store, &name('a'), &facts, 31, 8);
    let shared = plant(&store, &name('b'), &facts, 31, 8);
    let foreign = plant(&store, &name('b'), "keep.txt", 31, 8);
    let recent = plant(&store, &name('c'), &facts, 29, 8);
    let unknown = plant(&store, "notes", &facts, 31, 8);

    store.run(&ws);

    assert!(!old.parent().unwrap().exists(), "an old root goes");
    assert!(!shared.exists(), "the store of an old root goes");
    assert!(foreign.exists(), "a file of another program stays");
    assert!(recent.exists(), "a root that was used 29 days ago stays");
    assert!(unknown.exists(), "a directory of another program stays");
}

/// The planted files have no blocks on disk. On Windows they would.
#[cfg(unix)]
#[test]
fn the_oldest_roots_go_while_all_stores_exceed_2_gib() {
    let ws = Workspace::new();
    let store = Store::new();
    let facts = format!("{}.facts", name('1'));
    let large = 900 << 20;
    let oldest = plant(&store, &name('a'), &facts, 3, large);
    let older = plant(&store, &name('b'), &facts, 2, large);
    let newer = plant(&store, &name('c'), &facts, 1, large);

    store.run(&ws);

    assert!(!oldest.exists(), "the oldest root goes");
    assert!(
        older.exists() && newer.exists(),
        "1.8 GiB is within the limit"
    );
}

#[test]
fn a_root_keeps_the_two_builds_that_were_used_last() {
    let mut ws = Workspace::new();
    let store = Store::new();
    store.run(&ws);
    let current = store.facts().remove(0);
    let root = current
        .parent()
        .unwrap()
        .file_name()
        .unwrap()
        .to_str()
        .unwrap();
    let temporary = |days: u64, number: u8| {
        let file = format!("{}.1-{number}-0123456789abcdef.tmp", name('1'));
        plant(&store, root, &file, days, 8)
    };
    let second = plant(&store, root, &format!("{}.facts", name('2')), 1, 8);
    let third = plant(&store, root, &format!("{}.facts", name('3')), 2, 8);
    let left_behind = temporary(2, 0);
    let in_use = temporary(0, 1);

    change(&mut ws, "third.p", "RUN lib/util.p.\n".to_owned());
    store.run(&ws);

    assert!(current.exists() && second.exists(), "two builds stay");
    assert!(!third.exists(), "the third build goes");
    assert!(!left_behind.exists(), "an old temporary file goes");
    assert!(in_use.exists(), "another daemon can be writing this one");
}

/// The free space is asked on Unix only.
#[cfg(unix)]
#[test]
fn a_store_is_not_written_with_less_than_1_gib_free() {
    let ws = Workspace::new();
    for (free, written) in [((1u64 << 30) - 1, 0), (1 << 30, 1)] {
        let store = Store::new();
        let free = free.to_string();
        store.run_of(None, &ws, &[("OXABL_TEST_INDEX_STORE_FREE_BYTES", &free)]);
        assert_eq!(store.facts().len(), written, "with {free} bytes free");
    }
}
