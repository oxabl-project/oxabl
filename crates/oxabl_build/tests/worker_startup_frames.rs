//! The `HELLO` that names a startup program and the `STARTUP` replies.

use oxabl_build::worker::codec::Codec;
use oxabl_build::worker::frame::{Frame, Reply, Request};
use oxabl_build::worker::startup::StartupSpec;

const SHA: &str = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";

fn hello(startup: Option<&StartupSpec>) -> String {
    let request = Request::Hello {
        token: "tok",
        startup,
    };
    let lines = request.lines(&Codec::utf8()).expect("a HELLO encodes");
    assert_eq!(lines.len(), 1);
    String::from_utf8(lines[0].clone()).unwrap()
}

fn reply(line: &str) -> Result<Reply, String> {
    Reply::from_frame(Frame::parse(line.as_bytes())?)
}

#[test]
fn a_hello_without_a_startup_program_has_two_fields() {
    assert_eq!(hello(None), "OXW1\tHELLO\t1\ttok\n");
}

#[test]
fn a_hello_carries_the_path_the_private_directory_and_then_each_propath_entry() {
    let spec = StartupSpec {
        path: "src/startup.p".into(),
        dir: "/w/.oxabl/build/startup".into(),
        host_dir: "/h/.oxabl/build/startup".into(),
        propath: vec!["src/inc".into(), "$DLC/tty".into()],
    };

    assert_eq!(
        hello(Some(&spec)),
        "OXW1\tHELLO\t1\ttok\tsrc/startup.p\t/w/.oxabl/build/startup\tsrc/inc\t$DLC/tty\n"
    );
}

#[test]
fn a_startup_begin_gives_the_size_and_the_digest_of_the_bytes_that_run() {
    assert_eq!(
        reply(&format!("OXW1\tSTARTUP\tbegin\t0\t{SHA}")),
        Ok(Reply::StartupBegin {
            size: "0".into(),
            sha256: SHA.into()
        })
    );
}

#[test]
fn a_startup_failure_names_the_code_page_of_its_text() {
    assert_eq!(
        reply("OXW1\tSTARTUP\tfailed\tISO8859-1\tcaf%E9"),
        Ok(Reply::StartupFailed {
            codepage: "ISO8859-1".into(),
            text: b"caf\xE9".to_vec()
        })
    );
}

#[test]
fn a_startup_line_of_another_shape_is_a_protocol_error() {
    for line in [
        "OXW1\tSTARTUP\tbegin\t/a/b.p",
        "OXW1\tSTARTUP\tfailed\ttext",
        "OXW1\tSTARTUP\tbegin\t1\t2\t3",
        "OXW1\tSTARTUP\tended\t1\t2",
        "OXW1\tSTARTUP",
    ] {
        assert!(reply(line).is_err(), "{line}");
    }
}
