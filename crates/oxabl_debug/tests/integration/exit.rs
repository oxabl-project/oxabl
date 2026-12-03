//! The end of the program, and a connection that goes away.

use std::time::Duration;

use oxabl_debug::{Event, Resume, SessionError, State};

use crate::fake_avm::{Step, expect, send};
use crate::rig::must;
use crate::rig::{EXIT, Rig};

#[test]
fn the_end_of_the_program_is_an_event_and_the_session_refuses_what_follows() {
    let (mut rig, _) = Rig::started(vec![expect("cont"), send(&[EXIT]), Step::Close]);
    must(rig.client.resume(Resume::Continue));
    assert_eq!(
        must(rig.client.wait_stop(Duration::from_secs(5))),
        Event::Exited
    );
    assert_eq!(rig.client.state(), State::Exited);
    // Nothing is sent after the end: the fake has no command left, and it would fail.
    assert!(matches!(
        rig.client.variables(),
        Err(SessionError::State {
            state: State::Exited,
            ..
        })
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_connection_that_closes_before_the_exit_frame_is_an_error() {
    let (mut rig, _) = Rig::started(vec![expect("cont"), Step::Close]);
    must(rig.client.resume(Resume::Continue));
    let outcome = rig.client.wait_stop(Duration::from_secs(5));
    assert!(matches!(outcome, Err(SessionError::Disconnected)));
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_program_that_runs_on_gives_a_timeout_and_stays_running() {
    let (mut rig, _) = Rig::started(vec![expect("cont")]);
    must(rig.client.resume(Resume::Continue));
    let outcome = rig.client.wait_stop(Duration::from_millis(150));
    assert!(matches!(outcome, Err(SessionError::Timeout { .. })));
    assert_eq!(rig.client.state(), State::Running);
    // While the program runs a question would get no answer: it is refused, not waited for.
    assert!(matches!(
        rig.client.stack(),
        Err(SessionError::State {
            state: State::Running,
            ..
        })
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn stop_program_sends_stop_and_the_exit_frame_ends_the_session() {
    let (mut rig, _) = Rig::started(vec![expect("stop"), send(&[EXIT]), Step::Close]);
    must(rig.client.stop_program());
    assert_eq!(
        must(rig.client.wait_stop(Duration::from_secs(5))),
        Event::Exited
    );
    assert_eq!(rig.client.state(), State::Exited);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn stop_program_is_refused_while_the_program_runs() {
    let (mut rig, _) = Rig::started(vec![expect("cont")]);
    must(rig.client.resume(Resume::Continue));
    // The AVM drops a command that comes while the program runs, so the client does not send it.
    assert!(matches!(
        rig.client.stop_program(),
        Err(SessionError::State {
            state: State::Running,
            ..
        })
    ));
    assert_eq!(rig.finish(), Ok(()));
}
