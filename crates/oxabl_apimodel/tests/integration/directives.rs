//! A preprocessor directive parts a comment from the declaration below it.

use super::*;

fn doc_of_x(text: &str) -> Option<String> {
    let text = format!("CLASS acme.A:\n{text}DEFINE VARIABLE x AS INTEGER.\nEND CLASS.\n");
    let model = model(&[("src/acme/A.cls", &text)]);
    let doc = member(type_named(&model, "acme.A"), "x").doc.as_ref();
    doc.and_then(|d| d.body.clone())
}

#[test]
fn every_directive_parts_a_comment_whether_the_file_has_a_reference_or_not() {
    assert_eq!(doc_of_x("/// Doc.\n"), Some("Doc.".to_string()));
    for directive in [
        "&MESSAGE \"built\"",
        "&UNDEFINE x",
        "&ANALYZE-SUSPEND _UIB-CODE-BLOCK",
        "&ANALYZE-RESUME",
        "&SCOPED-DEFINE a 1",
        "&GLOBAL-DEFINE a 1",
        "&IF TRUE &THEN\n&ENDIF",
    ] {
        for before in ["", "&GLOBAL-DEFINE z\n"] {
            let text = format!("{before}/// Doc.\n{directive}\n");
            assert_eq!(doc_of_x(&text), None, "{text}");
        }
    }
}

#[test]
fn a_directive_parts_a_comment_whatever_the_comment_ends_with() {
    for end in ["data/*", "the \"name\"", "the 'name'"] {
        let text = format!("/// Reads {end}\n&IF TRUE &THEN\n&ENDIF\n");
        assert_eq!(doc_of_x(&text), None, "{text}");
    }
}
