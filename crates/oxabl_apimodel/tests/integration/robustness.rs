//! No damaged source makes the model stop. A panic in the reading of one file
//! is caught, so the parse state of its unit is what shows it.

use oxabl_apimodel::ParseState;

use crate::model_with_schema;

const DF: &str = "\
ADD TABLE \"Widget\"

ADD FIELD \"wid\" OF \"Widget\" AS integer
  ORDER 10

ADD FIELD \"tag\" OF \"Widget\" AS character
  FORMAT \"x(8)\"
  EXTENT 2
  ORDER 20

ADD INDEX \"pk\" ON \"Widget\"
  PRIMARY
  INDEX-FIELD \"wid\" ASCENDING
";

const CLASS: &str = r#"/*----
  Purpose: keeps {@link acme.Other} and é
----*/
USING acme.* FROM PROPATH.
&SCOPED-DEFINE kind CHARACTER
/** A holder. @see Held#Put */
@Service(name = "held", scope = session).
CLASS acme.Held<T> INHERITS Base IMPLEMENTS IHeld SERIALIZABLE:
  DEFINE TEMP-TABLE ttRow NO-UNDO SERIALIZE-NAME "row" /* rows */
    FIELD a AS {&kind} FORMAT "x(3)" LABEL "A" INITIAL ["x", "y"] EXTENT 2
    FIELD b LIKE Widget.tag
    INDEX byA IS PRIMARY UNIQUE a DESCENDING.
  DEFINE TEMP-TABLE ttSub LIKE ttRow USE-INDEX byA.
  DEFINE DATASET dsRows FOR ttRow, ttSub
    DATA-RELATION r FOR ttRow, ttSub RELATION-FIELDS (a, a) NESTED.
  DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO // how many
    GET. PRIVATE SET.
  DEFINE PUBLIC EVENT Changed SIGNATURE VOID (INPUT n AS INTEGER).
  DEFINE VARIABLE v LIKE ttRow.a NO-UNDO.
  CONSTRUCTOR PUBLIC Held(INPUT TABLE ttRow):
  END CONSTRUCTOR.
  /// Puts one. @param who the name
  METHOD PUBLIC {&kind} EXTENT Put(INPUT who AS CHARACTER, BUFFER b FOR ttRow):
    DEFINE VARIABLE x AS INTEGER NO-UNDO.
  END METHOD.
  &IF OPSYS = "UNIX" &THEN
  {acme/part.i &name=Extra}
  &ENDIF
END CLASS.
"#;

const ENUM: &str = r#"/** Colours. */
@Doc(since = "1").
ENUM acme.Color FLAGS:
  DEFINE ENUM Red = -1 /* warm */
              Green
              Blue = 4
              Both = Red,Blue.
END ENUM.
"#;

const PROCEDURE: &str = r#"/* Purpose: moves rows. */
{acme/part.i &name=Main}
DEFINE NEW GLOBAL SHARED VARIABLE g AS INTEGER NO-UNDO.
DEFINE SHARED STREAM s.
DEFINE TEMP-TABLE tt NO-UNDO LIKE Widget.
DEFINE INPUT PARAMETER p AS CHARACTER NO-UNDO. /* the name */
DEFINE OUTPUT PARAMETER TABLE FOR tt.
FUNCTION f RETURNS INTEGER (INPUT n AS INTEGER) FORWARD.
FUNCTION m RETURNS INTEGER (n AS INTEGER) MAP TO f IN h.
PROCEDURE ext EXTERNAL "lib" CDECL:
  DEFINE INPUT PARAMETER n AS LONG.
END PROCEDURE.
@Note.
PROCEDURE work PRIVATE:
  /* Purpose: works */
  DEFINE INPUT PARAMETER a LIKE Widget.wid NO-UNDO.
END PROCEDURE.
FUNCTION f RETURNS INTEGER:
  RETURN 1.
END FUNCTION.
"#;

const PART: &str = r#"/* Arguments: {&name} */
&IF DEFINED(kind) = 0 &THEN
&SCOPED-DEFINE kind CHARACTER
&ENDIF
METHOD PUBLIC {&kind} {&name}{1}(): END METHOD.
"#;

/// `source` cut before each of its characters, and without each of its tokens.
fn damaged(source: &str) -> Vec<String> {
    let cuts = source
        .char_indices()
        .map(|(at, _)| source[..at].to_string());
    let tokens = oxabl_lexer::tokenize(source);
    let without = tokens
        .iter()
        .filter(|t| t.end > t.start)
        .map(|t| [&source[..t.start as usize], &source[t.end as usize..]].concat());
    cuts.chain(without).collect()
}

/// The model of `files` has a unit for each, and none of them failed.
fn assert_none_failed(mut files: Vec<(String, String)>) {
    files.push(("src/acme/part.i".to_string(), PART.to_string()));
    let borrowed: Vec<(&str, &str)> = files
        .iter()
        .map(|(path, text)| (path.as_str(), text.as_str()))
        .collect();
    let model = model_with_schema(&borrowed, DF);
    assert_eq!(model.units.len(), files.len());
    let failed: Vec<&str> = model
        .units
        .iter()
        .filter(|u| u.parse == ParseState::Failed)
        .filter_map(|u| borrowed.iter().find(|(path, _)| *path == u.path))
        .map(|(_, text)| *text)
        .collect();
    let first = failed.iter().min_by_key(|text| text.len());
    assert!(
        failed.is_empty(),
        "{} sources stopped the model, the shortest:\n{}",
        failed.len(),
        first.map_or("", |text| text)
    );
}

fn variants(source: &str, extension: &str) -> Vec<(String, String)> {
    damaged(source)
        .into_iter()
        .enumerate()
        .map(|(at, text)| (format!("src/cut/{at}.{extension}"), text))
        .collect()
}

#[test]
fn a_damaged_class_does_not_stop_the_model() {
    assert_none_failed(variants(CLASS, "cls"));
}

#[test]
fn a_damaged_enum_does_not_stop_the_model() {
    assert_none_failed(variants(ENUM, "cls"));
}

#[test]
fn a_damaged_procedure_does_not_stop_the_model() {
    assert_none_failed(variants(PROCEDURE, "p"));
}

#[test]
fn a_damaged_include_does_not_stop_the_model() {
    let mut files = Vec::new();
    for (at, text) in damaged(PART).into_iter().enumerate() {
        files.push((format!("src/cut/{at}.i"), text));
        let includer = format!("CLASS cut.U{at}:\n  {{cut/{at}.i &name=Part}}\nEND CLASS.\n");
        files.push((format!("src/cut/U{at}.cls"), includer));
    }
    assert_none_failed(files);
}
