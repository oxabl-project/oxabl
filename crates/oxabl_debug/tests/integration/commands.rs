//! The bytes the client writes.

use oxabl_debug::{BreakpointRequest, Command, CommandError, Encoding, PropSetting};

use crate::rig::must;

fn bytes(command: &Command) -> Vec<u8> {
    must(command.to_bytes(Encoding::Utf8))
}

#[test]
fn commands_are_the_observed_text_and_a_nul() {
    let cases: Vec<(Command, &str)> = vec![
        (
            Command::SetProp(vec![PropSetting::Ide(true)]),
            "SETPROP IDE 1",
        ),
        (
            Command::SetProp(vec![
                PropSetting::RelPath(false),
                PropSetting::GenListing(true),
            ]),
            "SETPROP RELPATH 0 GENLISTING 1",
        ),
        (Command::Continue, "cont"),
        (Command::Next, "next"),
        (Command::Step, "step"),
        (Command::StepOut, "step-out"),
        (Command::Interrupt, "interrupt"),
        (Command::Stop, "stop"),
        (Command::ShowStackIde, "show stack-ide"),
        (Command::ShowWatch, "show watch"),
        (Command::ListVariables, "list variables"),
        (Command::ListParameters, "list parameters"),
        (Command::ListTempTables, "list temp-tables"),
        (Command::ListBuffers, "list buffers"),
        (Command::ListDatasets, "list datasets"),
        (
            Command::GetFields {
                buffer: "ttOrder".to_owned(),
            },
            "GET-FIELDS ttOrder",
        ),
        (
            Command::GetClassInfo {
                expression: "oKid".to_owned(),
                depth: None,
            },
            "GET-CLASS-INFO oKid",
        ),
        (
            Command::GetClassInfo {
                expression: "oKid".to_owned(),
                depth: Some(2),
            },
            "GET-CLASS-INFO oKid DEPTH 2",
        ),
        (
            Command::GetArray {
                name: "aInt".to_owned(),
            },
            "GET-ARRAY aInt",
        ),
        (
            Command::Watch {
                expression: "iCount + 1".to_owned(),
            },
            "watch iCount + 1",
        ),
    ];
    for (command, text) in cases {
        let mut expected = text.as_bytes().to_vec();
        expected.push(0);
        assert_eq!(bytes(&command), expected, "{command:?}");
    }
}

#[test]
fn break_sends_the_whole_set_with_the_trailing_blank_and_semicolon() {
    let set = Command::Break(vec![
        BreakpointRequest {
            path: "/work/dbg1.p".to_owned(),
            line: 36,
        },
        BreakpointRequest {
            path: "/work/inc1.i".to_owned(),
            line: 2,
        },
    ]);
    assert_eq!(
        bytes(&set),
        b"break B;1;E;/work/dbg1.p;36; ;B;2;E;/work/inc1.i;2; ;\0"
    );
    assert_eq!(bytes(&Command::Break(vec![])), b"break;\0");
}

#[test]
fn an_argument_that_would_make_the_avm_read_another_command_is_refused() {
    let path = |path: &str| {
        Command::Break(vec![BreakpointRequest {
            path: path.to_owned(),
            line: 1,
        }])
        .text()
    };
    for bad in ["a;b.p", "a\0b.p", "a\nb.p", "a\rb.p", ""] {
        assert!(
            matches!(path(bad), Err(CommandError::InvalidArgument { .. })),
            "{bad:?}"
        );
    }
    let name = |buffer: &str| {
        Command::GetFields {
            buffer: buffer.to_owned(),
        }
        .text()
    };
    for bad in ["a b", "a\tb", "", "a;b", "a\0"] {
        assert!(name(bad).is_err(), "{bad:?}");
    }
    assert!(Command::SetProp(vec![]).text().is_err());
    assert!(
        Command::Watch {
            expression: "a\nb".to_owned()
        }
        .text()
        .is_err()
    );
}

#[test]
fn a_character_the_code_page_lacks_is_an_error() {
    let command = Command::Watch {
        expression: "cText = \"€\"".to_owned(),
    };
    assert!(matches!(
        command.to_bytes(Encoding::Latin1),
        Err(CommandError::Encode(_))
    ));
    assert!(command.to_bytes(Encoding::Utf8).is_ok());
}
