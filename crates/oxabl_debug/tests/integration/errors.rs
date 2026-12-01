//! Errors are values: an error frame, a frame nobody knows, a frame with a wrong shape, a frame
//! that is too long. None of them panics.

use std::time::Duration;

use oxabl_debug::{Encoding, FrameError, ParseReason, SessionError, State};

use crate::fake_avm::{Step, expect, send};
use crate::rig::{Rig, config, must};

#[test]
fn an_error_frame_is_an_avm_error_with_its_message_number() {
    let (mut rig, _) = Rig::started(vec![
        expect("GET-FIELDS ordNum"),
        send(&["MSG_FIELDS_ERR;ordNum is an invalid buffer reference\n"]),
        expect("GET-CLASS-INFO nosuch"),
        send(&["MSG_CLASSINFO_ERR;nosuch is an invalid object reference\n"]),
        expect("GET-ARRAY iCount"),
        send(&["MSG_ARRAY_ERR;iCount is not an array, is not in scope, or is ambiguous;\n"]),
        expect("list variables"),
        send(&["MSG_ERROR;\nInvalid debugger command: bogus command (2986)\n"]),
        expect("list parameters"),
        // An error that comes with no code at all.
        send(&["Command may not begin with a number: 1 (3116)\n"]),
    ]);
    let texts = [
        rig.client.fields("ordNum").map(|_| ()),
        rig.client.class_info("nosuch", None).map(|_| ()),
        rig.client.array("iCount").map(|_| ()),
        rig.client.variables().map(|_| ()),
        rig.client.parameters().map(|_| ()),
    ];
    let shown: Vec<(String, Option<u32>)> = texts
        .into_iter()
        .map(|outcome| match outcome {
            Err(SessionError::Avm { text, number }) => (text, number),
            other => panic!("{other:?}"),
        })
        .collect();
    assert_eq!(
        shown,
        [
            ("ordNum is an invalid buffer reference".to_owned(), None),
            ("nosuch is an invalid object reference".to_owned(), None),
            (
                "iCount is not an array, is not in scope, or is ambiguous".to_owned(),
                None
            ),
            (
                "Invalid debugger command: bogus command (2986)".to_owned(),
                Some(2986)
            ),
            (
                "Command may not begin with a number: 1 (3116)".to_owned(),
                Some(3116)
            ),
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_frame_nobody_knows_is_an_error_that_holds_the_frame() {
    let (mut rig, _) = Rig::started(vec![
        expect("list variables"),
        send(&["MSG_INFO;something new\n"]),
    ]);
    match rig.client.variables() {
        Err(SessionError::Parse(error)) => {
            assert_eq!(error.reason, ParseReason::UnknownFrame);
            assert_eq!(error.frame, "MSG_INFO;something new\n");
        }
        other => panic!("{other:?}"),
    }
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_row_of_the_wrong_shape_is_an_error_that_holds_the_frame() {
    // Seven fields are needed: this row has five.
    let frame = "MSG_VARIABLES;\niCount;INTEGER;?;V;0;\n";
    let (mut rig, _) = Rig::started(vec![expect("list variables"), send(&[frame])]);
    match rig.client.variables() {
        Err(SessionError::Parse(error)) => {
            assert!(matches!(error.reason, ParseReason::Malformed { .. }));
            assert_eq!(error.frame, frame);
        }
        other => panic!("{other:?}"),
    }
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_frame_that_is_not_the_answer_is_unexpected() {
    let (mut rig, _) = Rig::started(vec![
        expect("list variables"),
        send(&["MSG_BUFFERS;\nbFile;EXPLICIT (for _File);\n"]),
    ]);
    assert!(matches!(
        rig.client.variables(),
        Err(SessionError::Unexpected(_))
    ));
    // The frames are no longer in step with the questions.
    assert_eq!(rig.client.state(), State::Closed);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_frame_over_the_limit_is_dropped_and_the_session_goes_on() {
    let mut config = config(Encoding::Utf8);
    config.frame_bytes_max = 1024;
    let mut tail = vec![b'x'; 3000];
    tail.push(0);
    let (mut rig, _) = Rig::started_config(
        vec![
            expect("list variables"),
            // The start of a frame that never fits, and then the rest of it and its NUL.
            Step::Pieces(vec![vec![b'x'; 2000], tail]),
            expect("list variables"),
            send(&["MSG_VARIABLES;\niCount;INTEGER;?;V;0;RW;102;\n"]),
        ],
        config,
    );
    match rig.client.variables() {
        Err(SessionError::Frame(FrameError::TooLong { limit_bytes })) => {
            assert_eq!(limit_bytes, 1024);
        }
        other => panic!("{other:?}"),
    }
    assert_eq!(rig.client.state(), State::Stopped);
    // The rest of the long frame is dropped and the answer after it is read.
    assert_eq!(must(rig.client.variables()).len(), 1);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_question_that_times_out_ends_the_session_so_a_late_answer_is_never_misread() {
    let mut config = config(Encoding::Utf8);
    config.reply_timeout = Duration::from_millis(100);
    let (mut rig, _) = Rig::started_config(
        vec![
            expect("show stack-ide"),
            Step::Pause(Duration::from_millis(400)),
            send(&["STACK-IDE;\nY;16;*LOCAL*;Y;Child.cls;Child;Greet;Child.cls;16;\n\n"]),
        ],
        config,
    );
    assert!(matches!(
        rig.client.stack(),
        Err(SessionError::Timeout { .. })
    ));
    assert_eq!(rig.client.state(), State::Closed);
    // Nothing is sent: the next call would read the late stack as its own answer.
    assert!(matches!(
        rig.client.variables(),
        Err(SessionError::State {
            state: State::Closed,
            ..
        })
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_error_frame_that_answers_a_watch_is_the_watch_error_and_the_session_stays_in_step() {
    let (mut rig, _) = Rig::started(vec![
        expect("watch nosuch"),
        expect("show watch"),
        // The AVM may answer a watch with an error: it comes before the list.
        send(&["MSG_ERROR;\nInvalid watch (9999)\n", "MSG_WATCHPOINTS;\n"]),
        expect("list variables"),
        send(&["MSG_VARIABLES;\niCount;INTEGER;?;V;0;RW;102;\n"]),
    ]);
    match rig.client.watch("nosuch") {
        Err(SessionError::Avm { number, .. }) => assert_eq!(number, Some(9999)),
        other => panic!("{other:?}"),
    }
    assert_eq!(must(rig.client.variables()).len(), 1);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_command_that_would_split_the_frame_is_refused_before_it_is_sent() {
    let (mut rig, _) = Rig::started(vec![]);
    assert!(matches!(
        rig.client.fields("a b"),
        Err(SessionError::Command(_))
    ));
    assert!(matches!(
        rig.client.watch("x\0cont"),
        Err(SessionError::Command(_))
    ));
    // A `;` would shift the fields of every later `MSG_WATCHPOINTS` and no watch can be removed.
    assert!(matches!(
        rig.client.watch("a;b"),
        Err(SessionError::Command(_))
    ));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_abandoned_session_sends_nothing_and_answers_every_call_with_its_state() {
    let (mut rig, _) = Rig::started(vec![]);
    rig.client.abandon();
    assert_eq!(rig.client.state(), State::Closed);
    // The script has no step for a command: a command that was sent would fail `finish`.
    assert!(matches!(
        rig.client.stack(),
        Err(SessionError::State {
            state: State::Closed,
            ..
        })
    ));
    assert!(matches!(
        rig.client.resume(oxabl_debug::Resume::Continue),
        Err(SessionError::State { .. })
    ));
    assert_eq!(rig.finish(), Ok(()));
}
