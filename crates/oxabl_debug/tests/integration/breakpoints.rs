//! What the client makes of the AVM's replies to `break`: its own ids, a line that moves, a
//! breakpoint it could not place, and a breakpoint in a file that is not the current one.

use std::time::Duration;

use oxabl_debug::{BreakpointRequest, BreakpointStatus, Event, Resume};

use crate::fake_avm::{expect, send};
use crate::rig::{ENTER, Rig, W, listing, must, stopped_status};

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
fn a_line_that_is_not_executable_comes_back_moved_with_the_avm_id() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;10; ;B;2;E;/work/dbg1.p;36; ;"),
        // The AVM moved line 10 to 23 and numbered the breakpoints itself.
        send(&[&listing("dbg1.p", 44151, 0, &[(23, 4), (36, 5)])]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("dbg1.p", 10), request("dbg1.p", 36)]),
    );
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Moved { id: 4, line: 23 },
            BreakpointStatus::Verified { id: 5 },
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_breakpoint_in_an_include_is_pending_until_the_stop_in_it_refuses_one() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;B;2;E;/work/inc1.i;1; ;B;3;E;/work/inc1.i;2; ;"),
        // The reply lists the current file only.
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 1)])]),
        expect("cont"),
        // The stop in the include: line 2 is set, the comment on line 1 is `-11`.
        send(&[
            &stopped_status(46, "dbg1.p"),
            ENTER,
            &listing("inc1.i", 14829, 2, &[(2, 3), (-11, 2)]),
        ]),
    ]);
    must(rig.client.set_breakpoints(&[
        request("dbg1.p", 36),
        request("inc1.i", 1),
        request("inc1.i", 2),
    ]));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Pending,
            BreakpointStatus::Pending,
        ]
    );

    must(rig.client.resume(Resume::Continue));
    let Event::Stopped(stop) = must(rig.client.wait_stop(Duration::from_secs(5))) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.file, "/work/inc1.i");
    assert_eq!(stop.listing.stopped_line, 2);
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Refused,
            BreakpointStatus::Verified { id: 3 },
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_reply_with_no_breakpoint_for_its_file_refuses_the_ones_asked_in_it() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[])]),
    ]);
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Refused]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_file_the_reply_does_not_describe_stays_pending() {
    // The AVM drops a file it does not know and gives no sign, and a class that is not loaded yet
    // looks the same: only a stop in the file can tell.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/nonexist.p;3; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[])]),
    ]);
    must(rig.client.set_breakpoints(&[request("nonexist.p", 3)]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Pending]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_path_relative_to_propath_matches_the_absolute_path_of_the_listing() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;dbg1.p;36; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 1)])]),
    ]);
    must(rig.client.set_breakpoints(&[BreakpointRequest {
        path: "dbg1.p".to_owned(),
        line: 36,
    }]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 1 }]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_empty_set_clears_the_breakpoints() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 1)])]),
        expect("break;"),
        send(&[&listing("dbg1.p", 44151, 0, &[])]),
    ]);
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    assert_eq!(rig.client.breakpoints().len(), 1);
    must(rig.client.set_breakpoints(&[]));
    assert!(rig.client.breakpoints().is_empty());
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_stop_in_rcode_lists_no_breakpoint_and_does_not_take_one_back() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;44; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(44, 1)])]),
        expect("cont"),
        send(&[
            &stopped_status(48, "dbg1.r"),
            ENTER,
            &listing("dbg1.p", 52911, 44, &[]),
        ]),
    ]);
    must(rig.client.set_breakpoints(&[request("dbg1.p", 44)]));
    must(rig.client.resume(Resume::Continue));
    must(rig.client.wait_stop(Duration::from_secs(5)));
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 1 }]);
    assert_eq!(rig.finish(), Ok(()));
}
