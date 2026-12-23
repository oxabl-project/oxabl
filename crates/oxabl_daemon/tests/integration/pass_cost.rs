//! What a workspace pass after an edit does, in counts, on workspaces of two
//! sizes. The work of a pass must follow the change and not the workspace.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use oxabl_common::test_tally;
use oxabl_daemon::SessionHost;
use oxabl_daemon::methods::includer_contexts;
use oxabl_daemon::session::canonical_root;

/// What the passes of one root counted.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
struct Work {
    walked: usize,
    stamped: usize,
    checked: usize,
    dirs_stamped: usize,
}

impl Work {
    fn of(root: &Path) -> Work {
        let label = format!("pass {}", root.display());
        let mut work = Work::default();
        for (at, event, count) in test_tally::counts().expect("a test build counts") {
            if at != label {
                continue;
            }
            match event {
                test_tally::PASS_WALKED => work.walked = count,
                test_tally::PASS_STAMPED => work.stamped = count,
                test_tally::PASS_CHECKED => work.checked = count,
                test_tally::PASS_DIR_STAMPED => work.dirs_stamped = count,
                _ => {}
            }
        }
        work
    }

    fn since(self, before: Work) -> Work {
        Work {
            walked: self.walked - before.walked,
            stamped: self.stamped - before.stamped,
            checked: self.checked - before.checked,
            dirs_stamped: self.dirs_stamped - before.dirs_stamped,
        }
    }
}

/// `roots` programs in directories of 100. Each reads one of 10 includes, and
/// each but the first runs the one before it, so each program is a leaf of one
/// or two files.
struct Fixture {
    host: SessionHost,
    root: PathBuf,
    leaf: PathBuf,
    edits: u32,
    _dir: tempfile::TempDir,
}

fn program(n: usize) -> String {
    let mut text = format!("{{inc/i{}.i}}\n", n % 10);
    if n > 0 {
        writeln!(text, "RUN d{}/p{}.p.", (n - 1) / 100, n - 1).expect("a write to a string");
    }
    text
}

impl Fixture {
    fn new(roots: usize) -> Fixture {
        let dir = tempfile::tempdir().expect("a temporary directory");
        let root = canonical_root(dir.path()).expect("the root is on disk");
        let write = |path: PathBuf, text: String| {
            std::fs::create_dir_all(path.parent().expect("a parent")).expect("a directory");
            std::fs::write(path, text).expect("a file");
        };
        write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"cost\"\n[workspace.sources]\ninclude_paths = [\".\"]\n"
                .to_string(),
        );
        for n in 0..10 {
            write(
                root.join(format!("inc/i{n}.i")),
                format!("DEFINE VARIABLE v{n} AS INTEGER NO-UNDO.\n"),
            );
        }
        for n in 0..roots {
            write(root.join(format!("d{}/p{n}.p", n / 100)), program(n));
        }
        // The last program: no file runs it.
        let leaf = root.join(format!("d{}/p{}.p", (roots - 1) / 100, roots - 1));
        let host = SessionHost::new();
        let text = std::fs::read_to_string(&leaf).expect("the leaf");
        host.with(|sessions| {
            let session = sessions.for_root(&root);
            session.watch_files();
            session.set_buffer(&leaf.to_string_lossy(), text, Some(leaf.clone()));
        });
        let fixture = Fixture {
            host,
            root,
            leaf,
            edits: 0,
            _dir: dir,
        };
        fixture.pass();
        fixture
    }

    /// A request that runs a pass when the index is behind, and that does not
    /// check the disk itself as a references request does.
    fn pass(&self) {
        let include = self.root.join("inc/i0.i");
        let contexts = test_tally::within(
            || format!("pass {}", self.root.display()),
            || includer_contexts(&self.host, &self.root, &include),
        )
        .expect("the pass runs")
        .expect("the workspace has include paths");
        assert!(!contexts.roots.is_empty(), "the programs read the include");
    }

    /// The work of the pass after one more statement in the leaf.
    fn after_an_edit(&mut self) -> Work {
        self.edits += 1;
        let mut text = std::fs::read_to_string(&self.leaf).expect("the leaf");
        writeln!(text, "MESSAGE \"edit {}\".", self.edits).expect("a write to a string");
        let before = Work::of(&self.root);
        self.host.with(|sessions| {
            sessions.for_root(&self.root).set_buffer(
                &self.leaf.to_string_lossy(),
                text,
                Some(self.leaf.clone()),
            );
        });
        self.pass();
        Work::of(&self.root).since(before)
    }

    /// The work of a request with no edit since the pass.
    fn with_no_edit(&self) -> Work {
        let before = Work::of(&self.root);
        self.pass();
        Work::of(&self.root).since(before)
    }
}

#[test]
fn a_pass_after_an_edit_of_a_leaf_does_not_grow_with_the_workspace() {
    let mut small = Fixture::new(1_000);
    let mut large = Fixture::new(4_000);
    assert_eq!(small.with_no_edit(), Work::default());
    assert_eq!(large.with_no_edit(), Work::default());
    let (small, large) = (small.after_an_edit(), large.after_an_edit());
    println!("1,000 roots: {small:?}\n4,000 roots: {large:?}");
    // One stamp for each directory is what still follows the workspace: it is
    // how a pass sees a file that came or went with no event.
    assert_eq!((small.dirs_stamped, large.dirs_stamped), (11, 41));
    let follows_the_change =
        |work: Work| (work.walked, work.stamped - work.dirs_stamped, work.checked);
    assert_eq!(
        follows_the_change(small),
        follows_the_change(large),
        "the work of a pass follows the change"
    );
}
