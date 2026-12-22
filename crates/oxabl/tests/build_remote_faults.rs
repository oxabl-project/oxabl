//! A remote cache that misbehaves costs time, never correctness: every key
//! the cache cannot give is compiled, and the build exits 0 with one warning.

#![cfg(feature = "remote-cache")]

mod common;

use std::process::Command;
use std::time::Duration;

use common::built::{Built, Run};
use common::cache::tree;
use common::remote::proxy::Mode;
use common::remote::world::{UNITS, World, project};
use common::wait;
use tempfile::TempDir;

const IDLE: &str = "[build.cache]\nidle_timeout = \"2s\"\n";
const IDLE_TIMEOUT: Duration = Duration::from_secs(2);

/// A world whose cache holds the units of `project`, written by CI.
fn filled() -> World {
    let world = World::start();
    let ci = project("");
    world.attach(&ci, &world.ci, "ci");
    ci.build().succeeded();
    world
}

fn fetcher(world: &World, extra: &str) -> (Built, TempDir) {
    let local = TempDir::new().unwrap();
    let workspace = project(extra);
    world.attach(&workspace, &world.developer, "developer");
    workspace.cache_in(local.path());
    (workspace, local)
}

/// Every output of a build that compiled for itself names the files it read
/// with the hashes that the files have now.
fn assert_correct(workspace: &Built) {
    let rcode = tree(&workspace.path("build/r"));
    let wanted = ["ar/post.r", "main.r", "pkg/Base.r", "pkg/User.r"];
    for name in wanted {
        assert!(
            rcode.contains_key(name),
            "{name} is missing: {:?}",
            rcode.keys()
        );
        for (path, sha) in workspace.reads(&format!("build/r/{name}")) {
            assert_eq!(workspace.sha256(&path), sha, "{name} read {path}");
        }
    }
}

fn warnings(stderr: &str, about: &str) -> usize {
    stderr
        .lines()
        .filter(|line| line.starts_with("warning:") && line.contains(about))
        .count()
}

#[test]
fn garbage_instead_of_the_packs_gives_misses_a_correct_build_and_one_warning() {
    let world = filled();
    world.proxy.set(Mode::Garbage {
        marker: "/objects/",
    });
    let (workspace, _local) = fetcher(&world, "");

    let run = workspace.build();

    run.succeeded();
    assert_eq!(
        workspace.compiled().len(),
        UNITS,
        "{:?}",
        workspace.compiled()
    );
    assert_eq!(warnings(&run.stderr, "remote cache"), 1, "{}", run.stderr);
    assert_correct(&workspace);
}

#[test]
fn garbage_instead_of_the_lookup_gives_misses_a_correct_build_and_one_warning() {
    let world = filled();
    world.proxy.set(Mode::Garbage { marker: "/lookup" });
    let (workspace, _local) = fetcher(&world, "");

    let run = workspace.build();

    run.succeeded();
    assert_eq!(
        workspace.compiled().len(),
        UNITS,
        "{:?}",
        workspace.compiled()
    );
    assert_eq!(warnings(&run.stderr, "remote cache"), 1, "{}", run.stderr);
    assert_correct(&workspace);
}

#[test]
fn a_server_that_is_down_gives_a_correct_build_and_one_warning() {
    let mut world = filled();
    world.server.stop();
    let (workspace, _local) = fetcher(&world, "");

    let run = workspace.build();

    run.succeeded();
    assert_eq!(
        workspace.compiled().len(),
        UNITS,
        "{:?}",
        workspace.compiled()
    );
    assert_eq!(warnings(&run.stderr, "remote cache"), 1, "{}", run.stderr);
    assert!(
        run.stderr.contains("the remote cache is not used"),
        "{}",
        run.stderr
    );
    assert_correct(&workspace);
}

#[test]
fn a_server_that_sends_slowly_without_a_long_gap_is_not_cut_off() {
    const GAP: Duration = Duration::from_millis(60);
    let world = filled();
    world.proxy.set(Mode::Slow {
        marker: "/objects/",
        piece: 16,
        gap: GAP,
    });
    let (workspace, _local) = fetcher(&world, IDLE);

    let run = workspace.build();

    run.succeeded();
    // The gaps alone make the transfer this long.
    let gaps = GAP * world.proxy.pieces();
    assert!(
        gaps > IDLE_TIMEOUT,
        "the transfer had only {gaps:?} of gaps, not more than the idle timeout"
    );
    assert!(
        workspace.compiled().is_empty(),
        "{:?}",
        workspace.compiled()
    );
    assert_eq!(warnings(&run.stderr, "remote cache"), 0, "{}", run.stderr);
}

#[test]
fn a_server_that_stops_sending_leaves_misses_after_the_idle_timeout_and_a_correct_build() {
    let world = filled();
    world.proxy.set(Mode::Stall {
        marker: "/objects/",
        sent: 64,
    });
    let (workspace, _local) = fetcher(&world, IDLE);
    // The cache client then logs the idle timeout that each fetch gets.
    workspace.env("OXABL_TEST_TALLY", Some("1"));

    let output = wait::output("the idle timeout ends the fetch", workspace.spawn(&[]));

    let run = Run::of(output);
    run.succeeded();
    let timeout = format!("remote.fetch_idle_timeout 1 {}ms", IDLE_TIMEOUT.as_millis());
    assert!(run.stderr.contains(&timeout), "{}", run.stderr);
    assert!(run.stderr.contains(" timed out)"), "{}", run.stderr);
    assert_eq!(
        workspace.compiled().len(),
        UNITS,
        "{:?}",
        workspace.compiled()
    );
    assert_eq!(warnings(&run.stderr, "remote cache"), 1, "{}", run.stderr);
    assert_correct(&workspace);
}

#[test]
fn a_cancel_does_not_wait_for_a_remote_fetch_that_is_still_sending() {
    let world = filled();
    world.proxy.set(Mode::Slow {
        marker: "/objects/",
        piece: 1,
        // A pack takes longer than `HANG_LIMIT` to arrive, so a cancel that waited for
        // the fetch would fail the test as hung.
        gap: Duration::from_millis(500),
    });
    let (workspace, _local) = fetcher(&world, "");
    world.proxy.clear();
    let child = workspace.spawn(&[]);
    wait::until("the build fetches a pack", || {
        world
            .proxy
            .requests()
            .iter()
            .any(|r| r.contains("/objects/"))
    });
    std::thread::sleep(Duration::from_millis(300));

    let status = Command::new("kill")
        .args(["-INT", &child.id().to_string()])
        .status()
        .unwrap();
    assert!(status.success());
    let output = wait::output("the cancel does not wait for the fetch", child);

    assert_eq!(output.status.code(), Some(130));
}
