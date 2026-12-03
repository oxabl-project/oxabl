//! The start-up order: two commands, the key, the wait for `MSG_ENTER`, then `break`, then `cont`.

use std::time::Duration;

use oxabl_debug::{
    BreakpointRequest, BreakpointStatus, Encoding, Event, Resume, SessionError, State, StatusKind,
};

use crate::fake_avm::{Step, expect, send};
use crate::rig::{ENTER, EXIT, Rig, W, listing, must, stopped_status};

fn request(file: &str, line: u32) -> BreakpointRequest {
    BreakpointRequest {
        path: format!("{W}/{file}"),
        line,
    }
}

#[test]
fn a_session_starts_sets_breakpoints_and_continues_to_a_hit() {
    let (mut rig, first) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;B;2;E;/work/dbg1.p;44; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 2), (44, 3)])]),
        expect("cont"),
        send(&[
            &stopped_status(36, "dbg1.p"),
            ENTER,
            &listing("dbg1.p", 44151, 36, &[(36, 2), (44, 3)]),
        ]),
    ]);
    assert_eq!(first.listing.file, "/work/dbg1.p");
    assert_eq!(first.listing.stopped_line, 0);
    assert_eq!(rig.client.state(), State::Stopped);

    let set = must(
        rig.client
            .set_breakpoints(&[request("dbg1.p", 36), request("dbg1.p", 44)]),
    );
    assert_eq!(
        set.iter().map(|b| b.status).collect::<Vec<_>>(),
        [
            BreakpointStatus::Verified { id: 2 },
            BreakpointStatus::Verified { id: 3 },
        ]
    );

    must(rig.client.resume(Resume::Continue));
    assert_eq!(rig.client.state(), State::Running);
    let Event::Stopped(stop) = must(rig.client.wait_stop(Duration::from_secs(5))) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.stopped_line, 36);
    let status = stop.status.expect("a breakpoint hit has a status");
    // The status line is in the expanded listing, the listing's in the source.
    assert_eq!(
        status.kind,
        StatusKind::Stopped {
            line: 36,
            location: "dbg1.p".to_owned()
        }
    );
    assert_eq!(rig.client.state(), State::Stopped);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_key_comes_after_both_commands_and_nothing_goes_before_the_stop() {
    // The script lists the order. `Rig::started` fails if the client sent the key before the
    // second SETPROP (the fake waits for the commands first) or a command before `MSG_ENTER`.
    let (rig, _) = Rig::started(vec![]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_command_that_the_script_does_not_have_fails_the_fake() {
    let (mut rig, _) = Rig::started(vec![expect("cont")]);
    let outcome = rig.client.variables();
    assert!(outcome.is_err());
    let failure = rig.finish().expect_err("the fake must refuse the command");
    assert!(failure.contains("expected \"cont\""), "{failure}");
}

#[test]
fn a_call_before_the_start_is_refused_and_sends_nothing() {
    let mut rig = Rig::new(vec![]);
    assert!(matches!(
        rig.client.stack(),
        Err(SessionError::State {
            operation: "stack",
            state: State::Connected
        })
    ));
    assert!(matches!(
        rig.client.resume(Resume::Continue),
        Err(SessionError::State { .. })
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_second_start_is_refused() {
    let (mut rig, _) = Rig::started(vec![]);
    let outcome = rig.client.start(|| Ok(()));
    assert!(matches!(
        outcome,
        Err(SessionError::State {
            operation: "start",
            ..
        })
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_listing_before_the_enter_frame_is_not_a_stop() {
    let mut rig = Rig::new(vec![
        expect("SETPROP IDE 1"),
        expect("SETPROP RELPATH 0 GENLISTING 1"),
        Step::Key,
        Step::Quiet,
        send(&[&listing("dbg1.p", 44151, 0, &[]), ENTER]),
    ]);
    let key = rig.key();
    let outcome = rig.client.start(move || key.press());
    assert!(matches!(outcome, Err(SessionError::Unexpected(_))));
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_error_instead_of_the_stop_is_an_avm_error() {
    let mut rig = Rig::new(vec![
        expect("SETPROP IDE 1"),
        expect("SETPROP RELPATH 0 GENLISTING 1"),
        Step::Key,
        Step::Quiet,
        send(&["MSG_ERROR;\nInvalid syntax for SETPROP\n"]),
    ]);
    let key = rig.key();
    let outcome = rig.client.start(move || key.press());
    match outcome {
        Err(SessionError::Avm { text, .. }) => assert_eq!(text, "Invalid syntax for SETPROP"),
        other => panic!("{other:?}"),
    }
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn no_stop_within_the_time_is_a_timeout() {
    let mut config = crate::rig::config(Encoding::Utf8);
    config.start_timeout = Duration::from_millis(200);
    let mut rig = Rig::with_config(
        vec![
            expect("SETPROP IDE 1"),
            expect("SETPROP RELPATH 0 GENLISTING 1"),
            Step::Key,
            Step::Quiet,
            Step::Quiet,
        ],
        config,
    );
    let key = rig.key();
    let outcome = rig.client.start(move || key.press());
    assert!(matches!(outcome, Err(SessionError::Timeout { .. })));
    // A second start would send the commands and the key again: the session is over.
    assert_eq!(rig.client.state(), State::Closed);
    assert!(matches!(
        rig.client.start(|| Ok(())),
        Err(SessionError::State {
            operation: "start",
            state: State::Closed
        })
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_program_that_ends_before_its_first_stop_is_exited_and_not_an_unexpected_frame() {
    // The target did not compile, or it has no executable statement.
    let mut rig = Rig::new(vec![
        expect("SETPROP IDE 1"),
        expect("SETPROP RELPATH 0 GENLISTING 1"),
        Step::Key,
        Step::Quiet,
        send(&[EXIT]),
    ]);
    let key = rig.key();
    let outcome = rig.client.start(move || key.press());
    assert!(matches!(outcome, Err(SessionError::Exited)), "{outcome:?}");
    assert_eq!(rig.client.state(), State::Exited);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_default_config_has_bounds_that_a_session_can_use() {
    let config = oxabl_debug::Config::new(oxabl_debug::Encoding::Utf8);
    assert_eq!(config.frame_bytes_max, oxabl_debug::FRAME_BYTES_MAX);
    assert_eq!(config.reply_timeout, oxabl_debug::REPLY_TIMEOUT_DEFAULT);
    assert_eq!(config.start_timeout, oxabl_debug::START_TIMEOUT_DEFAULT);
    assert!(config.reply_timeout > std::time::Duration::ZERO);
    assert!(config.start_timeout > config.reply_timeout);
    let (rig, _) = Rig::started_config(vec![], config);
    assert_eq!(rig.client.state(), oxabl_debug::State::Stopped);
    assert_eq!(rig.finish(), Ok(()));
}
