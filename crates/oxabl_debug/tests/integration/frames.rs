//! Selecting a frame of the stack: `up` and `down` answer with the listing of the file of the new
//! frame, so the client sends exactly the moves that reach the frame, takes each answer, and reads
//! the stack to check them.

use oxabl_debug::SessionError;

use crate::fake_avm::{expect, send};
use crate::rig::{Rig, listing};

// The rows of a stack of three: the wrapper, a main block and a procedure. Only the `Y` moves.
fn stack(selected_from_newest: usize) -> String {
    let flags: Vec<&str> = (0..3)
        .rev()
        .map(|from_newest| {
            if from_newest == selected_from_newest {
                "Y"
            } else {
                "N"
            }
        })
        .collect();
    format!(
        "STACK-IDE;\n{};5;*LOCAL*;N;/work/wrap.p;/work/wrap.p;*NO_LABEL*;/work/wrap.p;5;\n\
         {};42;*LOCAL*;N;/work/a.p;/work/a.p;*NO_LABEL*;/work/a.p;42;\n\
         {};24;*LOCAL*;Y;/work/a.p;/work/a.p;sub1;/work/a.p;24;\n\n",
        flags[0], flags[1], flags[2]
    )
}

#[test]
fn the_caller_is_one_up_and_the_stack_confirms_it() {
    let (mut rig, _) = Rig::started(vec![
        expect("show stack-ide"),
        send(&[&stack(0)]),
        expect("up"),
        send(&[&listing("a.p", 100, 42, &[(24, 1)])]),
        expect("show stack-ide"),
        send(&[&stack(1)]),
    ]);
    rig.client.select_frame(1).expect("the frame is selected");
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn two_frames_up_are_two_moves_and_one_down_goes_back() {
    let (mut rig, _) = Rig::started(vec![
        expect("show stack-ide"),
        send(&[&stack(0)]),
        expect("up"),
        send(&[&listing("a.p", 100, 42, &[])]),
        expect("up"),
        send(&[&listing("wrap.p", 101, 5, &[])]),
        expect("show stack-ide"),
        send(&[&stack(2)]),
        expect("show stack-ide"),
        send(&[&stack(2)]),
        expect("down"),
        send(&[&listing("a.p", 100, 42, &[])]),
        expect("show stack-ide"),
        send(&[&stack(1)]),
    ]);
    rig.client.select_frame(2).expect("two up");
    rig.client.select_frame(1).expect("one down");
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_frame_that_is_selected_costs_one_question_and_no_move() {
    let (mut rig, _) = Rig::started(vec![expect("show stack-ide"), send(&[&stack(0)])]);
    rig.client.select_frame(0).expect("nothing to move");
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_frame_that_the_stack_does_not_have_sends_no_move() {
    let (mut rig, _) = Rig::started(vec![expect("show stack-ide"), send(&[&stack(0)])]);
    match rig.client.select_frame(3) {
        Err(SessionError::NoSuchFrame { index: 3, depth: 3 }) => {}
        other => panic!("expected NoSuchFrame, got {other:?}"),
    }
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_move_that_does_not_reach_the_frame_is_an_error() {
    let (mut rig, _) = Rig::started(vec![
        expect("show stack-ide"),
        send(&[&stack(0)]),
        expect("up"),
        send(&[&listing("a.p", 100, 42, &[])]),
        expect("show stack-ide"),
        send(&[&stack(0)]),
    ]);
    match rig.client.select_frame(1) {
        Err(SessionError::Unexpected(_)) => {}
        other => panic!("expected Unexpected, got {other:?}"),
    }
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_refused_move_keeps_the_session_in_step() {
    // The stack says that a caller exists, and the AVM refuses the move: the client reads the
    // status as the answer, looks at the stack again, and reports the failure.
    let (mut rig, _) = Rig::started(vec![
        expect("show stack-ide"),
        send(&[&stack(0)]),
        expect("up"),
        send(&["MSG_STATUS;\nAlready at the top call level. (3070)\n"]),
        expect("show stack-ide"),
        send(&[&stack(0)]),
        expect("show stack-ide"),
        send(&[&stack(0)]),
    ]);
    match rig.client.select_frame(1) {
        Err(SessionError::Unexpected(_)) => {}
        other => panic!("expected Unexpected, got {other:?}"),
    }
    // The session is still usable: the next question gets its own answer.
    assert_eq!(rig.client.stack().expect("a stack").len(), 3);
    assert_eq!(rig.finish(), Ok(()));
}
