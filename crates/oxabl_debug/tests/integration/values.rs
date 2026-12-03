//! Values: a string that holds `;`, a long one that the AVM cuts with line feeds, and the
//! session's code page.

use oxabl_debug::{
    Access, Encoding, INDETERMINATE_EXTENT, MemberKind, ParameterMode, ParseReason, SessionError,
    Value, Visibility,
};

use crate::fake_avm::{Step, expect, frames, send};
use crate::rig::{Rig, must};

/// A string value as the AVM prints a long one: the length counts the two quotes and no inserted
/// line feed, and a line feed follows each 400 characters of the text.
fn long_value(text: &str) -> String {
    let characters: Vec<char> = text.chars().collect();
    let mut wire = String::from("\"");
    for (index, piece) in characters.chunks(400).enumerate() {
        if index > 0 {
            wire.push('\n');
        }
        wire.extend(piece);
    }
    wire.push('"');
    format!("\u{12}{}{wire}", characters.len() + 2)
}

#[test]
fn variables_keep_a_value_that_holds_a_semicolon_or_a_long_text() {
    // The `;` is the 400th character, so the line feed that the AVM adds follows it: a reader
    // that splits on `;` and line feeds ends the row there.
    let long_text = format!("{};{}", "a".repeat(399), "b".repeat(600));
    let frame = format!(
        "MSG_VARIABLES;\n\
         iCount;INTEGER;?;V;0;RW;102;\n\
         cSemi;CHARACTER;?;V;0;RW;\u{12}11\"a;b~nc~rd\";\n\
         cLong;CHARACTER;?;V;0;RW;{};\n\
         aInt;INTEGER;?;V;3;R;[3];\n\
         aDyn;INTEGER;?;V;-32767;R;[2];\n\
         oKid;Progress.Lang.Object;Child;V;0;R;1003  (Class Child);\n\
         cUnset;CHARACTER;?;V;0;RW;?;\n\
         cLast;CHARACTER;?;P;0;RW;\u{12}5\"end\";\n",
        long_value(&long_text)
    );
    let (mut rig, _) = Rig::started(vec![expect("list variables"), send(&[&frame])]);
    let rows = must(rig.client.variables());
    let values: Vec<(&str, &Value)> = rows.iter().map(|r| (r.name.as_str(), &r.value)).collect();
    assert_eq!(values.len(), 8, "{values:?}");
    assert_eq!(rows[0].value, Value::Bare("102".to_owned()));
    assert_eq!(rows[1].value, Value::Text("a;b\nc\rd".to_owned()));
    assert_eq!(rows[2].value, Value::Text(long_text));
    assert_eq!(rows[3].extent, 3);
    assert_eq!(rows[3].access, Access::ReadOnly);
    assert_eq!(rows[4].extent, INDETERMINATE_EXTENT);
    assert_eq!(rows[5].type_name, "Progress.Lang.Object");
    assert_eq!(rows[5].class.as_deref(), Some("Child"));
    assert_eq!(rows[5].value, Value::Bare("1003  (Class Child)".to_owned()));
    assert_eq!(rows[6].value, Value::Unknown);
    assert_eq!(rows[7].kind, MemberKind::Property);
    assert_eq!(rows[7].value, Value::Text("end".to_owned()));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn array_items_keep_a_value_with_a_semicolon() {
    let (mut rig, _) = Rig::started(vec![
        expect("GET-ARRAY aStr"),
        send(&["MSG_ARRAY;aStr;\n1;W;\u{12}6\"t;wo\";\n2;W;\u{12}3\"x\";\n3;W;?;\n"]),
    ]);
    let items = must(rig.client.array("aStr"));
    let shown: Vec<(u32, Value)> = items.into_iter().map(|i| (i.index, i.value)).collect();
    assert_eq!(
        shown,
        [
            (1, Value::Text("t;wo".to_owned())),
            (2, Value::Text("x".to_owned())),
            (3, Value::Unknown),
        ]
    );
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_length_counts_characters_in_a_utf8_session() {
    // The text `é€` is 4 characters with its quotes and 7 bytes.
    let (mut rig, _) = Rig::started_with(
        vec![
            expect("GET-ARRAY a"),
            send(&["MSG_ARRAY;a;\n1;W;\u{12}4\"é€\";\n"]),
        ],
        Encoding::Utf8,
    );
    let items = must(rig.client.array("a"));
    assert_eq!(items[0].value, Value::Text("é€".to_owned()));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_latin1_session_reads_one_byte_as_one_character() {
    let mut frame = b"MSG_ARRAY;a;\n1;W;\x123\"".to_vec();
    frame.push(0xE9);
    frame.extend_from_slice(b"\";\n\0");
    let (mut rig, _) = Rig::started_with(
        vec![expect("GET-ARRAY a"), Step::Send(frame.clone())],
        Encoding::Latin1,
    );
    let items = must(rig.client.array("a"));
    assert_eq!(items[0].value, Value::Text("é".to_owned()));
    assert_eq!(rig.finish(), Ok(()));

    // The same byte is not UTF-8: the frame is an error that shows the frame.
    let (mut rig, _) = Rig::started_with(
        vec![expect("GET-ARRAY a"), Step::Send(frame)],
        Encoding::Utf8,
    );
    match rig.client.array("a") {
        Err(SessionError::Parse(error)) => {
            assert!(matches!(error.reason, ParseReason::Undecodable(_)));
            assert!(error.frame.starts_with("MSG_ARRAY;a;"));
        }
        other => panic!("{other:?}"),
    }
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn parameters_buffers_fields_class_info_and_watches() {
    let (mut rig, _) = Rig::started(vec![
        expect("list parameters"),
        send(&[
            "MSG_PARAMETERS;\nINPUT;ipName;CHARACTER;0;RW;\u{12}5\"abc\";\nOUTPUT;opNum;INTEGER;0;RW;0;\nINPUT-OUTPUT;ioTxt;CHARACTER;0;RW;\u{12}3\"r\";\n",
        ]),
        expect("list buffers"),
        send(&[
            "MSG_BUFFERS;\nbFile;EXPLICIT (for _File);\nttX;IMPLICIT TEMP-TABLE ;\n_File;IMPLICIT ;\n",
        ]),
        expect("GET-FIELDS ttOrder"),
        send(&[
            "MSG_FIELDS;ttOrder;\nordNum;INTEGER;RW;2;\nordName;CHARACTER;RW;\u{12}6\"beta\";\nordAmt;DECIMAL;R;** Unavailable **;\n",
        ]),
        expect("GET-CLASS-INFO oKid DEPTH 1"),
        send(&[
            "MSG_CLASSINFO;1;oKid;Base;Y;Progress.Lang.Object;P;BaseName;CHARACTER;1;RW;\u{12}9\"kidname\";V;dRate;DECIMAL;2;RW;2.5;V;iSecret;INTEGER;4;RW;7;\n",
        ]),
        expect("watch iCount + 1"),
        expect("show watch"),
        send(&[
            "MSG_WATCHPOINTS;\n1;iCount;INTEGER;0;RW;202;\n2;iCount + 1;UNKNOWN;0;R;** Unavailable **;\n",
        ]),
    ]);
    let parameters = must(rig.client.parameters());
    assert_eq!(parameters[0].mode, ParameterMode::Input);
    assert_eq!(parameters[0].value, Value::Text("abc".to_owned()));
    assert_eq!(parameters[1].mode, ParameterMode::Output);
    assert_eq!(parameters[2].mode, ParameterMode::InputOutput);

    let buffers = must(rig.client.buffers());
    assert_eq!(buffers[1].kind, "IMPLICIT TEMP-TABLE ");

    let fields = must(rig.client.fields("ttOrder"));
    assert_eq!(fields.len(), 3);
    assert_eq!(fields[1].value, Value::Text("beta".to_owned()));
    assert_eq!(fields[2].access, Access::ReadOnly);

    let info = must(rig.client.class_info("oKid", Some(1)));
    assert_eq!(info.class, "Base");
    assert_eq!(info.base.as_deref(), Some("Progress.Lang.Object"));
    let visibilities: Vec<Visibility> = info.members.iter().map(|m| m.visibility).collect();
    assert_eq!(
        visibilities,
        [
            Visibility::Public,
            Visibility::Protected,
            Visibility::Private
        ]
    );
    assert_eq!(info.members[0].kind, MemberKind::Property);

    let watches = must(rig.client.watch("iCount + 1"));
    assert_eq!(watches.len(), 2);
    assert_eq!(watches[1].expression, "iCount + 1");
    assert_eq!(watches[1].type_name, "UNKNOWN");
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_frame_helper_ends_each_text_with_a_nul() {
    // The fake and the client share nothing: this guards the helper the tests rely on.
    assert_eq!(frames(&["a", "bc"]), b"a\0bc\0");
}

#[test]
fn a_line_feed_after_the_closing_quote_does_not_break_the_row() {
    // The AVM puts its line feed after the 400th character, which here is the last one: the
    // line feed lands between the closing quote and the `;`.
    let text = "a".repeat(400);
    let frame = format!(
        "MSG_VARIABLES;\ncLong;CHARACTER;?;V;0;RW;\u{12}402\"{text}\"\n;\niNext;INTEGER;?;V;0;RW;1;\n"
    );
    let (mut rig, _) = Rig::started(vec![expect("list variables"), send(&[&frame])]);
    let rows = must(rig.client.variables());
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[0].value, Value::Text(text));
    assert_eq!(rows[1].value, Value::Bare("1".to_owned()));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_line_feed_right_after_the_length_digits_is_an_error_that_names_it() {
    // The AVM may cut inside the digits, so the length cannot be trusted.
    let frame = "MSG_VARIABLES;\ncText;CHARACTER;?;V;0;RW;\u{12}1\n1\"a;b~nc~rd\";\n";
    let (mut rig, _) = Rig::started(vec![expect("list variables"), send(&[frame])]);
    match rig.client.variables() {
        Err(SessionError::Parse(error)) => match error.reason {
            ParseReason::Malformed { detail, .. } => {
                assert!(detail.contains("length digits"), "{detail}");
            }
            other => panic!("{other:?}"),
        },
        other => panic!("{other:?}"),
    }
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn the_watch_list_can_be_read_again() {
    let (mut rig, _) = Rig::started(vec![
        expect("show watch"),
        send(&["MSG_WATCHPOINTS;\n1;iCount;INTEGER;0;RW;202;\n"]),
    ]);
    let watches = must(rig.client.watchpoints());
    assert_eq!(watches.len(), 1);
    assert_eq!(watches[0].expression, "iCount");
    assert_eq!(rig.finish(), Ok(()));
}

// The AVM breaks a row into lines of at most 400 bytes, counted from the start of the row in the
// code page of the session, and counts again after each break (observed on 12.8.9: a 410-letter
// value of two-byte characters was cut after 187 and after 387 letters, a row of ASCII after 372
// letters of the value).
fn wrapped_at_400_bytes(row: &str) -> String {
    let mut out = String::new();
    let mut line_bytes = 0;
    for character in row.chars() {
        if line_bytes + character.len_utf8() > 400 {
            out.push('\n');
            line_bytes = 0;
        }
        out.push(character);
        line_bytes += character.len_utf8();
    }
    out
}

#[test]
fn a_row_that_the_avm_wraps_every_400_bytes_reads_back_whole() {
    let text = format!("{}€{}", "é".repeat(399), "ü".repeat(10));
    let counted = format!("\u{12}{}\"{text}\"", text.chars().count() + 2);
    let row = format!("cU;CHARACTER;?;V;0;RW;{counted};");
    let wire = wrapped_at_400_bytes(&row);
    assert!(wire.contains('\n'), "the test row must be wrapped");
    let frame = format!("MSG_VARIABLES;\n{wire}\ncZ;CHARACTER;?;V;0;RW;\u{12}5\"end\";\n");
    let (mut rig, _) = Rig::started(vec![expect("list variables"), send(&[&frame])]);
    let rows = must(rig.client.variables());
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[0].value, Value::Text(text));
    assert_eq!(rows[1].value, Value::Text("end".to_owned()));
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_tilde_and_a_quote_in_a_value_are_not_escaped_by_the_avm() {
    // Observed: the text `x`, a line feed, `y~z"q"` came as `x~ny~z"q"`.
    let (mut rig, _) = Rig::started(vec![
        expect("list variables"),
        send(&["MSG_VARIABLES;\ncNl;CHARACTER;?;V;0;RW;\u{12}11\"x~ny~z\"q\"\";\n"]),
    ]);
    let rows = must(rig.client.variables());
    assert_eq!(rows[0].value, Value::Text("x\ny~z\"q\"".to_owned()));
    assert_eq!(rig.finish(), Ok(()));
}
