//! What a file of the input gives: its parse state, its program and the types
//! that its names resolve to.

use std::io;
use std::path::Path;
use std::sync::Arc;

use oxabl_apimodel::ParseState;
use oxabl_workspace::{EncryptedSource, FileSystem};

use super::*;

/// A file system whose every file is encrypted.
struct Encrypted;

impl FileSystem for Encrypted {
    fn read(&self, _: &Path) -> Result<Arc<str>, io::Error> {
        Err(EncryptedSource.into())
    }

    fn exists(&self, _: &Path) -> bool {
        true
    }
}

#[test]
fn an_encrypted_file_is_named_as_encrypted() {
    let model = model_from(&Encrypted, &[root_path("src/a.p")], 1);
    assert_eq!(model.units[0].parse, ParseState::Encrypted);
    assert!(model.programs.is_empty());
}

#[test]
fn an_include_says_whether_it_parses_alone() {
    let model = model(&[
        ("src/bad.i", "DEFINE VARIABLE AS.\n"),
        ("src/good.i", "DEFINE VARIABLE x AS INTEGER.\n"),
    ]);
    let states: Vec<_> = model
        .units
        .iter()
        .map(|u| (u.path.as_str(), u.parse))
        .collect();
    assert_eq!(
        states,
        [
            ("src/bad.i", ParseState::Errors),
            ("src/good.i", ParseState::Parsed),
        ]
    );
}

#[test]
fn only_a_procedure_file_without_a_class_is_a_program() {
    let model = model(&[
        ("src/Empty.cls", "/* Nothing here yet. */\n"),
        ("src/Odd.p", "CLASS Odd:\nEND CLASS.\n"),
        ("src/a.p", "MESSAGE 1.\n"),
    ]);
    let programs: Vec<_> = model.programs.iter().map(|p| p.unit.as_str()).collect();
    assert_eq!(programs, ["src/a.p"]);
}

#[test]
fn a_supertype_is_resolved_in_a_file_that_has_no_link() {
    let model = model(&[
        ("src/acme/Base.cls", "CLASS acme.Base:\nEND CLASS.\n"),
        (
            "src/acme/IRun.cls",
            "INTERFACE acme.IRun:\nEND INTERFACE.\n",
        ),
        (
            "src/acme/Sub.cls",
            "USING acme.Base.\nCLASS acme.Sub INHERITS Base:\nEND CLASS.\n",
        ),
        (
            "src/acme/Run.cls",
            "USING acme.IRun.\nCLASS acme.Run IMPLEMENTS IRun:\nEND CLASS.\n",
        ),
    ]);
    let inherited = &type_named(&model, "acme.Sub").inherits[0];
    assert_eq!(inherited.resolved.as_deref(), Some("acme.Base"));
    let implemented = &type_named(&model, "acme.Run").implements[0];
    assert_eq!(implemented.resolved.as_deref(), Some("acme.IRun"));
}

#[test]
fn either_form_of_a_link_is_resolved_alone() {
    for comment in ["/** See [Other]. */", "/** See {@link Other}. */"] {
        let text = format!("USING acme.Other.\n{comment}\nCLASS acme.A:\nEND CLASS.\n");
        let model = model(&[
            ("src/acme/A.cls", &text),
            ("src/acme/Other.cls", "CLASS acme.Other:\nEND CLASS.\n"),
        ]);
        let doc = type_named(&model, "acme.A").doc.as_ref().expect("a doc");
        let types: Vec<_> = doc.links.iter().map(|l| l.ty.as_deref()).collect();
        assert_eq!(types, [Some("acme.Other")], "{comment}");
    }
}
