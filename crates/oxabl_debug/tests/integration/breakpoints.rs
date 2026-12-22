//! What the client makes of the AVM's replies to `break`: its own ids, a line that moves, a
//! breakpoint it could not place, and a breakpoint in a file that is not the current one.

use std::time::Duration;

use oxabl_debug::{BreakpointRequest, BreakpointStatus, Event, Resume, SessionError};

use crate::fake_avm::{expect, send};
use crate::rig::{
    ENTER, Rig, W, listing, listing_titled, must, procedure_stack, stack_of, stopped_status,
};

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
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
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
fn a_stop_in_rcode_names_the_debug_list_file_and_leaves_the_source_breakpoint_pending() {
    // D0 section 6: the listing of a stop in r-code names the debug-list file, not the source,
    // and counts no breakpoint. The breakpoint hits, but nothing in the listing says so.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;44; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(44, 1)])]),
        expect("cont"),
        send(&[
            &stopped_status(48, "dbg1.r"),
            ENTER,
            "MSG_LISTING;/work/rc/dbg1.dbg;dbg1.r (LOCAL);/work/rc/dbg1.dbg;52911;0;44",
        ]),
        expect("break B;1;E;/work/dbg1.p;44; ;"),
        // The reply names the debug-list file too.
        send(&["MSG_LISTING;/work/rc/dbg1.dbg;dbg1.r (LOCAL);/work/rc/dbg1.dbg;52911;0;44"]),
    ]);
    must(rig.client.set_breakpoints(&[request("dbg1.p", 44)]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 1 }]);
    must(rig.client.resume(Resume::Continue));
    let Event::Stopped(stop) = must(rig.client.wait_stop(Duration::from_secs(5))) else {
        panic!("the program ended");
    };
    assert_eq!(stop.listing.file, "/work/rc/dbg1.dbg");
    assert_eq!(stop.listing.stopped_line, 44);
    // A stop never takes a breakpoint back.
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 1 }]);

    // Set again while stopped in r-code: no listing of the source file ever comes.
    must(rig.client.set_breakpoints(&[request("dbg1.p", 44)]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Pending]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn moved_breakpoints_are_paired_by_the_avm_id_and_not_by_line_order() {
    // D0 4.3: requests 1, 33 and 65 came back as 23, 32 and 28, numbered in request order.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;1; ;B;2;E;/work/dbg1.p;33; ;B;3;E;/work/dbg1.p;65; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(23, 4), (32, 5), (28, 6)])]),
    ]);
    must(rig.client.set_breakpoints(&[
        request("dbg1.p", 1),
        request("dbg1.p", 33),
        request("dbg1.p", 65),
    ]));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Moved { id: 4, line: 23 },
            BreakpointStatus::Moved { id: 5, line: 32 },
            BreakpointStatus::Moved { id: 6, line: 28 },
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_refused_entry_is_paired_by_id_with_the_request_that_it_stands_for() {
    // The listing of the include: the requests 2, 1 and 9 got the ids 1, 2 and 3. Line 2 is set,
    // the comment on line 1 is `-11`, and line 9 moved to line 4: in an include a move is not
    // taken, because the AVM moves a line of an include to a line of the unit as well.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/inc1.i;2; ;B;2;E;/work/inc1.i;1; ;B;3;E;/work/inc1.i;9; ;"),
        send(&[&listing("inc1.i", 14829, 0, &[(2, 1), (-11, 2), (4, 3)])]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
    ]);
    must(rig.client.set_breakpoints(&[
        request("inc1.i", 2),
        request("inc1.i", 1),
        request("inc1.i", 9),
    ]));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Refused,
            BreakpointStatus::Unclear,
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_moved_line_of_an_include_is_never_taken_for_a_line_of_the_include() {
    // The AVM moved the comment on line 4 to line 6, which is a line of the unit that expands
    // the include. The include has 20 lines, so line 6 looks like one of its lines.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/inc1.i;2; ;B;2;E;/work/inc1.i;4; ;"),
        send(&[&listing("inc1.i", 14829, 0, &[(2, 1), (6, 2)])]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("inc1.i", 2), request("inc1.i", 4)]),
    );
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Unclear
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn one_id_listed_with_two_lines_is_one_breakpoint_that_no_line_places() {
    // Real AVM, an include that two places expand: the second request got the id 2 on the lines
    // 3 and 2, and the third got the id 3 on 8 and 6. Pairing the repeats with the two unplaced
    // requests would show the third as moved to line 3.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;2; ;B;2;E;/work/dbg1.p;1; ;B;3;E;/work/dbg1.p;4; ;"),
        send(&[&listing(
            "dbg1.p",
            44151,
            0,
            &[(2, 1), (3, 2), (2, 2), (8, 3), (6, 3)],
        )]),
    ]);
    must(rig.client.set_breakpoints(&[
        request("dbg1.p", 2),
        request("dbg1.p", 1),
        request("dbg1.p", 4),
    ]));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Unclear,
            BreakpointStatus::Unclear,
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn entries_that_do_not_match_the_requests_one_for_one_place_none_of_the_moved_ones() {
    // Real AVM: four requests (1, 2, 4, 8) got three ids on the lines 1, 3 and 9. One request
    // was dropped with no sign, and pairing by order would give line 9 to the request for 4.
    let (mut rig, _) = Rig::started(vec![
        expect(
            "break B;1;E;/work/dbg1.p;1; ;B;2;E;/work/dbg1.p;2; ;B;3;E;/work/dbg1.p;4; ;B;4;E;/work/dbg1.p;8; ;",
        ),
        send(&[&listing("dbg1.p", 44151, 0, &[(1, 1), (3, 2), (9, 3)])]),
    ]);
    must(rig.client.set_breakpoints(&[
        request("dbg1.p", 1),
        request("dbg1.p", 2),
        request("dbg1.p", 4),
        request("dbg1.p", 8),
    ]));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Unclear,
            BreakpointStatus::Unclear,
            BreakpointStatus::Unclear,
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_entry_that_one_breakpoint_took_is_not_given_to_another_at_the_next_stop() {
    // The listing of each later stop in an include repeats its entries. The request that has no
    // entry must stay pending and not take the entry of the first one (the real AVM showed it as
    // moved to line 1).
    let listing_of_include = listing("inc1.i", 14829, 1, &[(1, 2)]);
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;B;2;E;/work/inc1.i;1; ;B;3;E;/work/inc1.i;8; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 1)])]),
        expect("cont"),
        send(&[&stopped_status(46, "dbg1.p"), ENTER, &listing_of_include]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
        expect("cont"),
        send(&[&stopped_status(48, "dbg1.p"), ENTER, &listing_of_include]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
    ]);
    must(rig.client.set_breakpoints(&[
        request("dbg1.p", 36),
        request("inc1.i", 1),
        request("inc1.i", 8),
    ]));
    must(rig.client.resume(Resume::Continue));
    must(rig.client.wait_stop(Duration::from_secs(5)));
    let after_first = statuses(&rig);
    must(rig.client.resume(Resume::Continue));
    must(rig.client.wait_stop(Duration::from_secs(5)));
    assert_eq!(
        after_first,
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Verified { id: 2 },
            BreakpointStatus::Pending,
        ]
    );
    assert_eq!(statuses(&rig), after_first);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_failed_request_leaves_every_breakpoint_pending_and_not_the_old_table() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 1)])]),
        expect("break B;1;E;/work/dbg1.p;44; ;"),
        send(&["MSG_ERROR;\nsomething went wrong (9999)\n"]),
        expect("break B;1;E;/work/dbg1.p;36; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 2)])]),
    ]);
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 1 }]);
    assert!(matches!(
        rig.client.set_breakpoints(&[request("dbg1.p", 44)]),
        Err(SessionError::Avm { .. })
    ));
    // The AVM may hold the new set: the table shows the new request, not the old one.
    assert_eq!(rig.client.breakpoints().len(), 1);
    assert_eq!(rig.client.breakpoints()[0].requested_line, 44);
    assert_eq!(statuses(&rig), [BreakpointStatus::Pending]);
    // The error was the answer: no reply is still due, so the next request does not wait for it.
    must(rig.client.set_breakpoints(&[request("dbg1.p", 36)]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 2 }]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn two_requests_that_end_on_one_line_take_the_ids_in_the_order_of_the_request() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;1; ;B;2;E;/work/dbg1.p;23; ;"),
        // Both ended on line 23. The AVM numbers in the order of the request, but lists the later
        // entry first.
        send(&[&listing("dbg1.p", 44151, 0, &[(23, 8), (23, 7)])]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("dbg1.p", 1), request("dbg1.p", 23)]),
    );
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Moved { id: 7, line: 23 },
            BreakpointStatus::Verified { id: 8 },
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_include_that_the_avm_lists_twice_does_not_give_a_dropped_line_to_the_repeat() {
    // The AVM lists the breakpoint of an include once for each place that matches, with the same
    // id and line. Line 4 got an entry of its own, moved to a line that the include has not.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/dbg1.p;36; ;B;2;E;/work/inc1.i;2; ;B;3;E;/work/inc1.i;40; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[(36, 1)])]),
        expect("cont"),
        send(&[
            &stopped_status(46, "dbg1.p"),
            ENTER,
            &listing("inc1.i", 14829, 3, &[(2, 2), (2, 2), (-11, 3)]),
        ]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
    ]);
    must(rig.client.set_breakpoints(&[
        request("dbg1.p", 36),
        request("inc1.i", 2),
        request("inc1.i", 40),
    ]));
    must(rig.client.resume(Resume::Continue));
    must(rig.client.wait_stop(Duration::from_secs(5)));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Verified { id: 2 },
            BreakpointStatus::Refused,
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_repeated_entry_that_is_not_the_line_of_a_request_is_not_taken_for_the_unplaced_one() {
    // The same listing with no entry for the second request: the repeat of line 2 is dropped, so
    // the second request has no entry and stays pending, and is not moved to line 2.
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/inc1.i;2; ;B;2;E;/work/inc1.i;40; ;"),
        send(&[&listing("dbg1.p", 44151, 0, &[])]),
        expect("cont"),
        send(&[
            &stopped_status(46, "dbg1.p"),
            ENTER,
            &listing("inc1.i", 14829, 2, &[(2, 1), (2, 1)]),
        ]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("inc1.i", 2), request("inc1.i", 40)]),
    );
    must(rig.client.resume(Resume::Continue));
    must(rig.client.wait_stop(Duration::from_secs(5)));
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Pending
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_windows_path_matches_with_either_separator_and_no_case() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;C:\\Work\\A.p;5; ;"),
        send(&[&listing("c:/work/a.p", 1, 0, &[(5, 1)])]),
    ]);
    must(rig.client.set_breakpoints(&[BreakpointRequest {
        path: "C:\\Work\\A.p".to_owned(),
        line: 5,
    }]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Verified { id: 1 }]);
    assert_eq!(rig.finish(), Ok(()));
}

/// The listing of a stop in a class names the type, not the file (real AVM: `Mv (LOCAL)`). A
/// comment line of the class moved to the next statement, as in a procedure.
#[test]
fn a_moved_line_of_a_class_is_moved_and_not_unclear_because_its_title_is_a_type_name() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/Mv.cls;4; ;B;2;E;/work/Mv.cls;7; ;"),
        send(&[&listing_titled("Mv.cls", "Mv", 21178, 0, &[(6, 1), (7, 2)])]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("Mv.cls", 4), request("Mv.cls", 7)]),
    );
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Moved { id: 1, line: 6 },
            BreakpointStatus::Verified { id: 2 }
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_class_in_a_package_is_the_unit_of_its_listing_when_the_title_is_its_qualified_name() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/app/Mv.cls;4; ;"),
        send(&[&listing_titled("app/Mv.cls", "app.Mv", 21178, 0, &[(6, 1)])]),
    ]);
    must(rig.client.set_breakpoints(&[request("app/Mv.cls", 4)]));
    assert_eq!(statuses(&rig), [BreakpointStatus::Moved { id: 1, line: 6 }]);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_class_title_of_another_class_is_not_the_unit_of_the_file() {
    // A listing of Mv.cls under the title of another type, or a type name with a path in it:
    // not understood, so nothing in it is trusted.
    for title in ["Other", "app.Mv", "x/Mv"] {
        let mut steps = vec![
            expect("break B;1;E;/work/Mv.cls;4; ;B;2;E;/work/Mv.cls;7; ;"),
            send(&[&listing_titled(
                "Mv.cls",
                title,
                21178,
                0,
                &[(6, 1), (7, 2)],
            )]),
        ];
        // A title with no dot and no folder cannot name a procedure, so no stack is asked for.
        if title != "Other" {
            steps.push(expect("show stack-ide"));
            steps.push(send(&[&stack_of(&[("/work/Mv.cls", "Mv", "Peek")])]));
        }
        let (mut rig, _) = Rig::started(steps);
        must(
            rig.client
                .set_breakpoints(&[request("Mv.cls", 4), request("Mv.cls", 7)]),
        );
        assert_eq!(
            statuses(&rig),
            [BreakpointStatus::Unclear, BreakpointStatus::Unclear],
            "{title}"
        );
        assert_eq!(rig.finish(), Ok(()));
    }
}

/// Real AVM: an include that a class method expands, 10 lines, requests for the lines 2 and 6
/// (a comment). The entries were the lines 5 and 6, which are lines of the class, and the program
/// never stopped at line 6 of the include. Taking the entry of line 6 as the request for line 6
/// shows a breakpoint as set on a comment.
#[test]
fn an_include_of_a_class_gives_no_line_that_a_request_may_take() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/ci10.i;2; ;B;2;E;/work/ci10.i;6; ;"),
        send(&[&listing_titled(
            "ci10.i",
            "CI10",
            61231,
            0,
            &[(5, 1), (6, 2)],
        )]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("ci10.i", 2), request("ci10.i", 6)]),
    );
    assert_eq!(
        statuses(&rig),
        [BreakpointStatus::Unclear, BreakpointStatus::Unclear]
    );
    assert_eq!(rig.finish(), Ok(()));
}

/// Real AVM: a request after the last statement of an include is listed past the end of the
/// include (6 for a 4-line include expanded once), whatever line was asked for, so no entry of it
/// is a line that the include has.
#[test]
fn a_line_after_the_last_statement_of_an_include_is_listed_past_its_end() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/inc1.i;2; ;B;2;E;/work/inc1.i;4; ;"),
        send(&[&listing("inc1.i", 12451, 0, &[(2, 1), (6, 2)])]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("inc1.i", 2), request("inc1.i", 4)]),
    );
    assert_eq!(
        statuses(&rig),
        [
            BreakpointStatus::Verified { id: 1 },
            BreakpointStatus::Unclear
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

/// The unit, program and procedure of the rows of a stack, the selected one last.
type Rows = &'static [(&'static str, &'static str, &'static str)];

/// What the stack says of a listing whose title may be a procedure file or a type name (real
/// AVM: a class runs from a `.cls` file or a debug list with its type name as the program).
#[test]
fn an_exact_line_of_an_include_is_set_only_where_the_frame_runs_a_procedure() {
    const MAIN: &str = "*NO_LABEL*";
    let set = BreakpointStatus::Verified { id: 1 };
    let not_set = BreakpointStatus::Unclear;
    let cases: [(&str, Rows, _); 9] = [
        ("app.R", &[("/work/app/R.cls", "app.R", "Peek")], not_set),
        ("app.R", &[("app/R.cls", "app.R", "Peek")], not_set),
        (
            "app.R",
            &[
                ("./a.p", "a.p", MAIN),
                ("/work/rc/app/R.dbg", "app.R", "Peek"),
            ],
            not_set,
        ),
        ("x.t", &[("./x.t", "x.t", MAIN)], set),
        ("t1.p", &[("/work/rc/t1.dbg", "t1.p", MAIN)], set),
        (
            "t1.p",
            &[
                ("/work/rc/t1.dbg", "t1.p", MAIN),
                ("/work/rc/t1.dbg", "t1.p", "p1"),
            ],
            set,
        ),
        // The procedure ran on as persistent: nothing tells it from a class.
        ("t1.p", &[("/work/rc/t1.dbg", "t1.p", "p1")], not_set),
        (
            "/work/rc/t1.r",
            &[("/work/rc/t1.dbg", "/work/rc/t1.r", "p1")],
            set,
        ),
        // The frame runs another program than the title names.
        ("t2.p", &[("/work/t1.p", "/work/t1.p", MAIN)], not_set),
    ];
    for (title, rows, expected) in cases {
        let (mut rig, _) = Rig::started(vec![
            expect("break B;1;E;/work/inc1.i;2; ;"),
            send(&[&listing_titled("inc1.i", title, 14829, 0, &[(2, 1)])]),
            expect("show stack-ide"),
            send(&[&stack_of(rows)]),
        ]);
        must(rig.client.set_breakpoints(&[request("inc1.i", 2)]));
        assert_eq!(statuses(&rig), [expected], "{title}: {rows:?}");
        assert_eq!(rig.finish(), Ok(()));
    }
}

/// Real AVM: a comment before a nested include is listed at a line of the outer include that the
/// program does not stop at. The request for that line has no entry of its own.
#[test]
fn an_entry_of_an_include_is_not_taken_by_a_request_that_the_order_does_not_give_it_to() {
    let (mut rig, _) = Rig::started(vec![
        expect("break B;1;E;/work/inc1.i;1; ;B;2;E;/work/inc1.i;8; ;"),
        send(&[&listing("inc1.i", 60246, 4, &[(8, 1)])]),
        expect("show stack-ide"),
        send(&[&procedure_stack()]),
    ]);
    must(
        rig.client
            .set_breakpoints(&[request("inc1.i", 1), request("inc1.i", 8)]),
    );
    assert_eq!(
        statuses(&rig),
        [BreakpointStatus::Unclear, BreakpointStatus::Unclear]
    );
    assert_eq!(rig.finish(), Ok(()));
}
