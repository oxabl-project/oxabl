//! The stack, with the include file and line of a stop inside an include.

use std::time::Duration;

use oxabl_debug::{BreakpointRequest, Event, Resume, State, StatusKind};

use crate::fake_avm::{expect, send};
use crate::rig::{ENTER, Rig, listing, must, stopped_status};

// The rows of an observed stop at line 2 of an include that `dbg1.p` takes on source line 43:
// the wrapper below, the program above. Field 4 stays the parent, 7 and 8 name the include.
const STACK_IN_INCLUDE: &str = "STACK-IDE;\nN;5;*LOCAL*;N;/work/wrap.p;/work/wrap.p;*NO_LABEL*;/work/wrap.p;5;\nY;45;*LOCAL*;N;/work/dbg1.p;/work/dbg1.p;*NO_LABEL*;/work/inc1.i;2;\n\n";

#[test]
fn a_stop_in_an_include_reads_its_file_and_line_from_the_last_two_fields() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/inc1.i;2; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[])]),
        expect("cont"),
        send(&[
            &stopped_status(45, "dbg1.p"),
            ENTER,
            &listing("inc1.i", 14829, 2, &[(2, 1)]),
        ]),
        // Once to read the listing of the include, once for the caller.
        expect("show stack-ide"),
        send(&[STACK_IN_INCLUDE]),
        expect("show stack-ide"),
        send(&[STACK_IN_INCLUDE]),
    ]);
    must(rig.client.set_breakpoints(&[BreakpointRequest {
        path: "/work/inc1.i".to_owned(),
        line: 2,
    }]));
    must(rig.client.resume(Resume::Continue));
    let Event::Stopped(stop) = must(rig.client.wait_stop(Duration::from_secs(5))) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.file, "/work/inc1.i");
    // The status line is the expanded one.
    assert!(matches!(
        stop.status.map(|s| s.kind),
        Some(StatusKind::Stopped { line: 45, .. })
    ));

    let frames = must(rig.client.stack());
    assert_eq!(frames.len(), 2);
    let (caller, current) = (&frames[0], &frames[1]);
    assert!(!caller.current);
    assert_eq!(caller.source(), ("/work/wrap.p", 5));
    assert!(current.current);
    assert_eq!(current.unit, "/work/dbg1.p");
    assert_eq!(current.expanded_line, 45);
    assert_eq!(current.source(), ("/work/inc1.i", 2));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_empty_stack_is_an_empty_list() {
    let (mut rig, _) = Rig::started(vec![
        expect("show stack-ide"),
        send(&["MSG_STATUS;\nProcedure call stack is empty. (3066)\n"]),
    ]);
    assert!(must(rig.client.stack()).is_empty());
    assert_eq!(rig.client.state(), State::Stopped);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_interrupt_stop_has_its_status_after_the_listing_and_a_step_has_none() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("interrupt"),
        // `MSG_ENTER`, the listing, then the status.
        send(&[
            ENTER,
            &listing("dbg1.p", 44151, 5, &[]),
            "MSG_STATUS;\nInterrupted at 5 in dbg1.p. (20599)\n",
        ]),
        expect("show stack-ide"),
        send(&[STACK_IN_INCLUDE]),
        expect("next"),
        // A step sends no status.
        send(&[ENTER, &listing("dbg1.p", 44151, 7, &[])]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.interrupt());
    let Event::Stopped(stop) = must(rig.client.wait_stop(Duration::from_secs(5))) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.stopped_line, 5);
    assert_eq!(stop.status, None);

    // The status that follows the listing is read by the next question and does not break it.
    assert_eq!(must(rig.client.stack()).len(), 2);

    must(rig.client.resume(Resume::Next));
    let Event::Stopped(stop) = must(rig.client.wait_stop(Duration::from_secs(5))) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.stopped_line, 7);
    assert_eq!(stop.status, None);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_status_of_an_interrupt_that_comes_late_does_not_join_the_next_stop() {
    let (mut rig, _) = Rig::started(vec![
        expect("cont"),
        expect("interrupt"),
        send(&[ENTER, &listing("dbg1.p", 44151, 5, &[])]),
        expect("next"),
        // The status of the interrupt arrives after the client has asked for the next step.
        send(&[
            "MSG_STATUS;\nInterrupted at 5 in dbg1.p. (20599)\n",
            ENTER,
            &listing("dbg1.p", 44151, 7, &[]),
        ]),
    ]);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.interrupt());
    must(rig.client.wait_stop(Duration::from_secs(5)));
    must(rig.client.resume(Resume::Next));
    let Event::Stopped(stop) = must(rig.client.wait_stop(Duration::from_secs(5))) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.stopped_line, 7);
    assert_eq!(stop.status, None);
    assert_eq!(rig.finish(), Ok(()));
}
