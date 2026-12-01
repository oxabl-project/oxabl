//! `assign` and `display`: the frames the AVM gave when D6b tried them, and what the client does
//! with each. The AVM answers a good `assign` with nothing, and it answers some failures with
//! nothing too, so the client ends each batch with `show stack-ide` and reads up to its answer.

use oxabl_debug::{AssignKind, Reply, SessionError, State, Value, parse_reply};

use crate::fake_avm::{expect, send};
use crate::rig::{Rig, must};

const STACK: &str = "STACK-IDE;\nY;5;*LOCAL*;N;/w/a.p;/w/a.p;*NO_LABEL*;/w/a.p;5;\n\n";

fn displayed(frame: &str) -> oxabl_debug::Displayed {
    match must(parse_reply(frame)) {
        Reply::Displayed(shown) => shown,
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_value_that_display_gives_is_a_frame_with_its_place_its_name_and_its_value() {
    let main = displayed("MSG_ERROR;\n     (/w/set2.p:23) iNum = 7\n");
    assert_eq!(main.location, "/w/set2.p:23");
    assert_eq!(main.expression, "iNum");
    assert_eq!(main.value, Value::Bare("7".to_owned()));
    let procedure = displayed("MSG_ERROR;\n     (p1 /w/set3.p:21) cTxt = \u{12}5\"xyz\"\n");
    assert_eq!(procedure.location, "p1 /w/set3.p:21");
    assert_eq!(procedure.value, Value::Text("xyz".to_owned()));
    let method = displayed("MSG_ERROR;\n     (Work Cnt:19) THIS-OBJECT:Plain = ?\n");
    assert_eq!(method.location, "Work Cnt:19");
    assert_eq!(method.expression, "THIS-OBJECT:Plain");
    assert_eq!(method.value, Value::Unknown);
}

#[test]
fn an_error_text_is_an_error_and_never_a_value() {
    for (frame, number) in [
        (
            "MSG_ERROR;\nInvalid syntax for the ASSIGN command. (4354)\n",
            4354,
        ),
        (
            "MSG_ERROR;\n** Invalid character in numeric input a. (76)\n",
            76,
        ),
        ("MSG_ERROR;\nInvalid UPDATE command.\n", 0),
        // No `MSG_ERROR;` before the text, and a blank before the stars.
        (" ** No data item matches nosuch. (2988)\n", 2988),
    ] {
        match must(parse_reply(frame)) {
            Reply::Error { number: found, .. } => {
                assert_eq!(found, (number != 0).then_some(number), "{frame}");
            }
            other => panic!("{frame}: {other:?}"),
        }
    }
}

#[test]
fn an_assign_that_the_avm_takes_is_silent() {
    let (mut rig, _) = Rig::started(vec![
        expect("assign VARIABLE iNum = 7"),
        expect("show stack-ide"),
        send(&[STACK]),
    ]);
    must(rig.client.assign(Some(AssignKind::Variable), "iNum", "7"));
    assert_eq!(rig.client.state(), State::Stopped);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn an_assign_that_the_avm_refuses_is_its_text_and_the_session_stays_in_step() {
    let (mut rig, _) = Rig::started(vec![
        expect("assign PARAMETER iLoc = 54"),
        expect("show stack-ide"),
        send(&[" ** No data item matches iLoc. (2988)\n", STACK]),
        expect("assign VARIABLE iNum = 99999999999"),
        expect("show stack-ide"),
        send(&[
            "MSG_ERROR;\nValue 99999999999 too large to fit in INTEGER. (15747)\n",
            STACK,
        ]),
        expect("list variables"),
        send(&["MSG_VARIABLES;\niNum;INTEGER;?;V;0;RW;1;\n"]),
    ]);
    match rig.client.assign(Some(AssignKind::Parameter), "iLoc", "54") {
        Err(SessionError::Avm { number, text }) => {
            assert_eq!(number, Some(2988));
            assert!(text.contains("No data item matches iLoc"), "{text}");
        }
        other => panic!("{other:?}"),
    }
    match rig
        .client
        .assign(Some(AssignKind::Variable), "iNum", "99999999999")
    {
        Err(SessionError::Avm { number, .. }) => assert_eq!(number, Some(15747)),
        other => panic!("{other:?}"),
    }
    assert_eq!(must(rig.client.variables()).len(), 1);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn displays_gathers_the_values_and_reads_up_to_the_stack_when_one_gets_no_answer() {
    let (mut rig, _) = Rig::started(vec![
        expect("display hQ:TYPE"),
        expect("display hQ:IS-OPEN"),
        // The AVM answers this one with nothing at all (a property that holds a handle).
        expect("display oH:hProp:TYPE"),
        expect("display hQ:GET-NEXT"),
        expect("show stack-ide"),
        send(&[
            "MSG_ERROR;\n     (/w/a.p:5) hQ:TYPE = \u{12}7\"QUERY\"\n",
            "MSG_ERROR;\n     (/w/a.p:5) hQ:IS-OPEN = yes\n",
            "MSG_ERROR;\nThis expression is not a valid widget reference\n",
            STACK,
        ]),
    ]);
    let names: Vec<String> = ["hQ:TYPE", "hQ:IS-OPEN", "oH:hProp:TYPE", "hQ:GET-NEXT"]
        .map(str::to_owned)
        .into();
    let answers = must(rig.client.displays(&names));
    assert_eq!(
        answers.value_of("HQ:type").map(|row| &row.value),
        Some(&Value::Text("QUERY".to_owned()))
    );
    assert!(answers.value_of("hQ:IS-OPEN").is_some());
    assert!(answers.value_of("oH:hProp:TYPE").is_none());
    assert_eq!(answers.errors.len(), 1);
    assert_eq!(rig.client.state(), State::Stopped);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn too_many_names_are_refused_before_any_is_sent() {
    let (mut rig, _) = Rig::started(vec![]);
    let names: Vec<String> = (0..=oxabl_debug::DISPLAYS_MAX)
        .map(|at| format!("v{at}"))
        .collect();
    assert!(matches!(
        rig.client.displays(&names),
        Err(SessionError::Command(_))
    ));
    assert!(matches!(
        rig.client.assign(None, "a b", "1"),
        Err(SessionError::Command(_))
    ));
    assert_eq!(rig.finish(), Ok(()));
}
