//! A client that a debug adapter drives while the program runs: a stop whose frames arrive
//! across a time-out, a `break` sent while the program runs, and the end of the program during a
//! question.

use std::time::Duration;

use oxabl_debug::{BreakpointRequest, BreakpointStatus, Event, Resume, SessionError, State};

use crate::fake_avm::{Step, expect, send};
use crate::rig::{ENTER, EXIT, Rig, W, listing, must, stopped_status};

const SHORT: Duration = Duration::from_millis(100);
const LONG: Duration = Duration::from_secs(5);

fn request(file: &str, line: u32) -> BreakpointRequest {
    BreakpointRequest {
        path: format!("{W}/{file}"),
        line,
    }
}

fn statuses(rig: &Rig) -> Vec<BreakpointStatus> {
    rig.client.breakpoints().iter().map(|b| b.status).collect()
}

#[test]
fn a_wait_that_ends_between_enter_and_its_listing_loses_nothing() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        send(&[ENTER]),
        Step::Pause(Duration::from_millis(500)),
        send(&[&listing("dbg1.p", 44151, 7, &[])]),
    ]);
    must(rig.client.resume(Resume::Continue));
    // The first wait ends with `MSG_ENTER` read and its listing not.
    assert!(matches!(
        rig.client.wait_stop(SHORT),
        Err(SessionError::Timeout { .. })
    ));
    assert_eq!(rig.client.state(), State::Running);
    let Event::Stopped(stop) = must(rig.client.wait_stop(LONG)) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.stopped_line, 7);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn poll_gives_none_when_nothing_came_and_then_the_stop() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        Step::Pause(Duration::from_millis(300)),
        send(&[ENTER, &listing("dbg1.p", 44151, 7, &[])]),
    ]);
    must(rig.client.resume(Resume::Continue));
    assert_eq!(must(rig.client.poll(Duration::from_millis(20))), None);
    let mut event = None;
    for _ in 0..100 {
        event = must(rig.client.poll(SHORT));
        if event.is_some() {
            break;
        }
    }
    assert!(matches!(event, Some(Event::Stopped(_))), "{event:?}");
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_break_sent_while_the_program_runs_returns_at_once_and_poll_reports_the_reply() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;B;2;E;/work/dbg1.p;10; ;"),
        // The reply is a listing with no `MSG_ENTER` before it.
        Step::Pause(Duration::from_millis(200)),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 5), (23, 6)])]),
        Step::Pause(Duration::from_millis(100)),
        send(&[
            &stopped_status(36, "dbg1.p"),
            ENTER,
            &listing("dbg1.p", 44151, 36, &[(36, 5), (23, 6)]),
        ]),
    ]);
    must(rig.client.resume(Resume::Continue));
    let set = must(
        rig.client
            .set_breakpoints(&[request("dbg1.p", 36), request("dbg1.p", 10)]),
    );
    assert_eq!(set.len(), 2);
    assert_eq!(statuses(&rig), [BreakpointStatus::Pending; 2]);
    assert_eq!(rig.client.state(), State::Running);

    assert_eq!(must(rig.client.poll(LONG)), Some(Event::BreakpointsChanged));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 5 },
            BreakpointStatus::Moved { id: 6, line: 23 },
        ]
    );
    let Some(Event::Stopped(stop)) = must(rig.client.poll(LONG)) else {
        panic!("no stop");
    };
    assert_eq!(stop.listing.stopped_line, 36);
    assert!(stop.status.is_some());
    assert_eq!(rig.client.state(), State::Stopped);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_reply_to_a_break_that_comes_after_the_stop_is_read_by_the_next_question() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[
            &stopped_status(36, "dbg1.p"),
            ENTER,
            &listing("dbg1.p", 44151, 36, &[(36, 5)]),
        ]),
        expect("show stack-ide"),
        send(&[
            &listing("dbg1.p", 44151, 36, &[(36, 5)]),
            "STACK-IDE;\nY;16;*LOCAL*;Y;Child.cls;Child;Greet;Child.cls;16;\n\n",
        ]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    let Some(Event::Stopped(_)) = must(rig.client.poll(LONG)) else {
        panic!("no stop");
    };
    // The stop came first: the table waits for the reply.
    assert_eq!(statuses(&rig), [BreakpointStatus::Pending]);
    assert_eq!(must(rig.client.stack()).len(), 1);
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 5 }]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_break_is_refused_when_the_program_has_ended() {
    let (mut rig, _) = Rig::started(vec![expect("cont"), send(&[EXIT])]);
    must(rig.client.resume(Resume::Continue));
    assert_eq!(must(rig.client.wait_stop(LONG)), Event::Exited);
    assert!(matches!(
        rig.client.set_breakpoints(&[request("dbg1.p", 36)]),
        Err(SessionError::State {
            state: State::Exited,
            ..
        })
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_end_of_the_program_during_a_question_is_exited_and_not_an_unexpected_frame() {
    let (mut rig, _) = Rig::started(vec![expect("show stack-ide"), send(&[EXIT])]);
    assert!(matches!(rig.client.stack(), Err(SessionError::Exited)));
    assert_eq!(rig.client.state(), State::Exited);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_end_of_the_program_during_a_break_that_waits_is_exited() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[EXIT]),
    ]);
    assert!(matches!(
        rig.client.set_breakpoints(&[request("dbg1.p", 36)]),
        Err(SessionError::Exited)
    ));
    assert_eq!(rig.client.state(), State::Exited);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_error_that_answers_a_break_sent_while_running_is_an_avm_error_and_the_next_listing_is_not_taken_for_it()
 {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&["MSG_ERROR;\nsomething went wrong (9999)\n"]),
        Step::Pause(Duration::from_millis(100)),
        send(&[ENTER, &listing("dbg1.p", 44151, 5, &[(36, 5)])]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    assert!(matches!(
        rig.client.poll(LONG),
        Err(SessionError::Avm { .. })
    ));
    let Some(Event::Stopped(stop)) = must(rig.client.poll(LONG)) else {
        panic!("no stop");
    };
    // The error answered the break, so no reply is due and the stop's listing sets the table.
    assert_eq!(stop.listing.stopped_line, 5);
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 5 }]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_reply_that_a_question_reads_is_reported_by_the_next_poll_once() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[
            &stopped_status(36, "dbg1.p"),
            ENTER,
            &listing("dbg1.p", 44151, 36, &[(36, 5)]),
        ]),
        expect("show stack-ide"),
        send(&[
            &listing("dbg1.p", 44151, 36, &[(36, 5)]),
            "STACK-IDE;\nY;16;*LOCAL*;Y;Child.cls;Child;Greet;Child.cls;16;\n\n",
        ]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    let Some(Event::Stopped(_)) = must(rig.client.poll(LONG)) else {
        panic!("no stop");
    };
    must(rig.client.stack());
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 5 }]);
    assert_eq!(
        must(rig.client.poll(SHORT)),
        Some(Event::BreakpointsChanged)
    );
    assert_eq!(must(rig.client.poll(SHORT)), None);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_reply_that_wait_stop_reads_is_reported_by_the_next_poll() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 5)])]),
        send(&[ENTER, &listing("dbg1.p", 44151, 36, &[(36, 5)])]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    let Event::Stopped(_) = must(rig.client.wait_stop(LONG)) else {
        panic!("no stop");
    };
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 5 }]);
    assert_eq!(
        must(rig.client.poll(SHORT)),
        Some(Event::BreakpointsChanged)
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_reply_that_set_breakpoints_waits_for_is_not_reported_again() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 5)])]),
    ]);
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    assert_eq!(must(rig.client.poll(SHORT)), None);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn only_the_reply_to_the_newest_break_sets_the_table_and_gives_an_event() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        expect("break B;1;E;/work/dbg1.p;10; ;"),
        // The reply to the first set, which the second replaced.
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 5)])]),
        Step::Pause(Duration::from_millis(300)),
        send(&[&listing("dbg1.p", 44151, 0, &[(23, 6)])]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 10)]));
    // The older reply changes nothing and gives no event.
    assert_eq!(must(rig.client.poll(SHORT)), None);
    assert_eq!(statuses(&rig), [BreakpointStatus::Pending]);
    assert_eq!(must(rig.client.poll(LONG)), Some(Event::BreakpointsChanged));
    assert_eq!(
        statuses(&rig),
        [BreakpointStatus::Moved { id: 6, line: 23 }]
    );
    assert_eq!(must(rig.client.poll(SHORT)), None);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_error_while_two_replies_are_due_ends_the_session() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        expect("break B;1;E;/work/dbg1.p;10; ;"),
        send(&["MSG_ERROR;\nsomething went wrong (9999)\n"]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 10)]));
    // It is not known which `break` the error answers.
    assert!(matches!(
        rig.client.poll(LONG),
        Err(SessionError::Avm { .. })
    ));
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_error_that_a_question_reads_while_a_reply_is_due_ends_the_session() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[
            &stopped_status(36, "dbg1.p"),
            ENTER,
            &listing("dbg1.p", 44151, 36, &[(36, 5)]),
        ]),
        expect("list variables"),
        send(&["MSG_ERROR;\nsomething went wrong (9999)\n"]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    let Some(Event::Stopped(_)) = must(rig.client.poll(LONG)) else {
        panic!("no stop");
    };
    // The error is the answer of the question or of the `break`: it is not known.
    assert!(matches!(
        rig.client.variables(),
        Err(SessionError::Avm { .. })
    ));
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_error_while_a_break_waits_with_another_reply_due_ends_the_session() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[
            &stopped_status(36, "dbg1.p"),
            ENTER,
            &listing("dbg1.p", 44151, 36, &[(36, 5)]),
        ]),
        expect("break B;1;E;/work/dbg1.p;10; ;"),
        send(&["MSG_ERROR;\nsomething went wrong (9999)\n"]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    let Some(Event::Stopped(_)) = must(rig.client.poll(LONG)) else {
        panic!("no stop");
    };
    assert!(matches!(
        rig.client.set_breakpoints(&[request("dbg1.p", 10)]),
        Err(SessionError::Avm { .. })
    ));
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_stop_whose_listing_is_too_long_ends_the_session_and_a_later_listing_is_not_its_stop() {
    let mut config = crate::rig::config(oxabl_debug::Encoding::Utf8);
    config.frame_bytes_max = 1024;
    let mut long = vec![b'x'; 3000];
    long.push(0);
    let (mut rig, _) = Rig::started_config(
        vec![
            expect("cont"),
            expect("break B;1;E;/work/dbg1.p;36; ;"),
            send(&[ENTER]),
            Step::Pieces(vec![long]),
            send(&[&listing("dbg1.p", 44151, 0, &[(36, 5)])]),
        ],
        config,
    );
    must(rig.client.resume(Resume::Continue));
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    assert!(matches!(rig.client.poll(LONG), Err(SessionError::Frame(_))));
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_stop_whose_listing_does_not_parse_ends_the_session() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        send(&[ENTER, "MSG_INFO;something new\n"]),
    ]);
    must(rig.client.resume(Resume::Continue));
    assert!(matches!(rig.client.poll(LONG), Err(SessionError::Parse(_))));
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}
