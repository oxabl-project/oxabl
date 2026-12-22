//! The `SCRATCH`, `DUMPDF` and `LOADDF` requests and their replies on the wire.

use oxabl_build::worker::codec::Codec;
use oxabl_build::worker::frame::{Frame, Reply, Request};

fn line(request: &Request<'_>) -> String {
    let lines = request.lines(&Codec::utf8()).expect("the request encodes");
    assert_eq!(lines.len(), 1);
    String::from_utf8(lines[0].clone()).unwrap()
}

fn reply(text: &str) -> Result<Reply, String> {
    Reply::from_frame(Frame::parse(text.as_bytes())?)
}

#[test]
fn the_requests_are_one_line_each_with_encoded_fields() {
    assert_eq!(
        line(&Request::Scratch {
            id: 5,
            pairs: &[
                ("ledger".into(), "/w/.oxabl/build/scratch/ab/db0".into()),
                ("stock".into(), "/w/.oxabl/build/scratch/ab/db 1".into()),
            ]
        }),
        "OXW1\tSCRATCH\t5\tledger\t/w/.oxabl/build/scratch/ab/db0\tstock\t\
         /w/.oxabl/build/scratch/ab/db 1\n"
    );
    assert_eq!(
        line(&Request::DumpDf {
            req: 7,
            ldb: "ledger",
            file: "./.oxabl/build/schema/r 1/a b.df"
        }),
        "OXW1\tDUMPDF\t7\tledger\t./.oxabl/build/schema/r 1/a b.df\n"
    );
    assert_eq!(
        line(&Request::LoadDf {
            req: 8,
            ldb: "db",
            file: "/w/s/100%.df"
        }),
        "OXW1\tLOADDF\t8\tdb\t/w/s/100%25.df\n"
    );
}

#[test]
fn a_replies_fields_decode_and_a_text_keeps_its_line_breaks() {
    assert_eq!(
        reply("OXW1\tDUMPED\t7\tledger\t1234").unwrap(),
        Reply::Dumped {
            req: "7".into(),
            ldb: b"ledger".to_vec(),
            bytes: "1234".into()
        }
    );
    assert_eq!(
        reply("OXW1\tLOADERR\t8\tline 1%0Aline 2%0A").unwrap(),
        Reply::LoadErr {
            req: "8".into(),
            text: b"line 1\nline 2\n".to_vec()
        }
    );
    assert_eq!(
        reply("OXW1\tFAILED\t8\tnot a scratch worker").unwrap(),
        Reply::Failed {
            req: "8".into(),
            text: b"not a scratch worker".to_vec()
        }
    );
    assert_eq!(
        reply("OXW1\tLOADED\t8").unwrap(),
        Reply::Loaded { req: "8".into() }
    );
}

#[test]
fn a_reply_with_the_wrong_number_of_fields_is_a_protocol_error() {
    for text in [
        "OXW1\tDUMPED\t7\tledger",
        "OXW1\tDUMPED\t7\tledger\t1\tx",
        "OXW1\tFAILED\t8",
        "OXW1\tLOADED",
        "OXW1\tLOADED\t8\tx",
        "OXW1\tLOADERR\t8",
    ] {
        let error = reply(text).expect_err(text);
        assert!(error.contains("fields"), "{text}: {error}");
    }
}

#[test]
fn a_path_that_the_code_page_cannot_carry_is_refused_before_it_is_sent() {
    let latin1 = Codec::for_name("ISO8859-1").unwrap();
    let request = Request::DumpDf {
        req: 1,
        ldb: "ledger",
        file: "/w/Ünï.df",
    };
    let error = request
        .lines(&latin1)
        .expect_err("not ASCII in a code page that is not UTF-8");
    assert!(error.contains("path-encoding"), "{error}");
}
