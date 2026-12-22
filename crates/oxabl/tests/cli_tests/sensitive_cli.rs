//! The `security` rules about classified fields, through `oxabl check`. All
//! input is synthetic.

use std::fs;
use std::process::Command;

use tempfile::TempDir;

const SCHEMA: &str = r#"ADD TABLE "person"
  AREA "Schema Area"

ADD FIELD "email" OF "person" AS character
  POSITION 2
  ORDER 10

ADD FIELD "ssn" OF "person" AS character
  POSITION 3
  ORDER 20

ADD FIELD "password" OF "person" AS character
  POSITION 4
  ORDER 30

ADD FIELD "city" OF "person" AS character
  POSITION 5
  ORDER 40

.
"#;

const CLASSES: &str =
    "pii = [\"person.email\", \"person.ssn\"]\ncredential = [\"person.password\"]\n";

const HEAD: &str = "FIND FIRST person NO-LOCK.\n";

fn workspace(classes: &str, files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"p\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n\
             [workspace.schema]\nfiles = [\"schema.df\"]\n\n[workspace.schema.classes]\n\
             {classes}\n[workspace.lint]\nenable = [\"security\"]\n"
        ),
    )
    .unwrap();
    fs::write(root.join("schema.df"), SCHEMA).unwrap();
    for (name, text) in files {
        fs::write(root.join(name), text).unwrap();
    }
    dir
}

/// `path:line message` of each finding with `code`, sorted by file and line.
fn check(dir: &TempDir, code: &str) -> Vec<String> {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--no-format", "--json", "."])
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let report: serde_json::Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("{e}\n{stdout}\n{}", String::from_utf8_lossy(&output.stderr)));
    assert!(
        report["failures"].as_array().is_none_or(|f| f.is_empty()),
        "{stdout}"
    );
    let mut found: Vec<(String, u64, String)> = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == code)
        .map(|d| {
            let path = d["path"].as_str().unwrap().replace('\\', "/");
            (
                path.trim_start_matches("./").to_string(),
                d["start"]["line"].as_u64().unwrap(),
                d["message"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    found.sort();
    found
        .into_iter()
        .map(|(path, line, message)| format!("{path}:{line} {message}"))
        .collect()
}

/// The findings of `code` in one program that reads a `person` record first.
fn program(code: &str, body: &str) -> Vec<String> {
    let text = format!("{HEAD}{body}");
    check(&workspace(CLASSES, &[("a.p", &text)]), code)
}

const LOGGED: &str = "ABLSEC020";

#[test]
fn each_sink_names_the_classified_field_that_it_writes() {
    let found = program(
        LOGGED,
        "MESSAGE \"mail \" + person.email VIEW-AS ALERT-BOX.\n\
         PUT UNFORMATTED person.city FORMAT \"x(3)\" person.ssn SKIP.\n\
         EXPORT person.ssn person.city.\n\
         EXPORT person.\n\
         DEFINE STREAM s.\n\
         DISPLAY STREAM s person.password.\n\
         OUTPUT TO \"x.txt\".\n\
         FOR EACH person NO-LOCK:\n\
           DISPLAY person.email person.city.\n\
         END.\n\
         OUTPUT CLOSE.\n\
         LOG-MANAGER:WRITE-MESSAGE(SUBSTITUTE(\"&1\", person.ssn), \"X\").\n",
    );
    assert_eq!(
        found,
        [
            "a.p:2 This `MESSAGE` writes the classified field `person.email` (pii)",
            "a.p:3 This `PUT` writes the classified field `person.ssn` (pii)",
            "a.p:4 This `EXPORT` writes the classified field `person.ssn` (pii)",
            "a.p:5 This `EXPORT` writes the classified fields `person.email` (pii), \
             `person.password` (credential), `person.ssn` (pii)",
            "a.p:7 This `DISPLAY STREAM` writes the classified field `person.password` \
             (credential)",
            "a.p:10 This `DISPLAY` after `OUTPUT TO` writes the classified field \
             `person.email` (pii)",
            "a.p:13 This `LOG-MANAGER:WRITE-MESSAGE` writes the classified field \
             `person.ssn` (pii)",
        ]
    );
}

#[test]
fn what_does_not_leave_the_program_is_not_reported() {
    let found = program(
        LOGGED,
        "DISPLAY person.ssn person.\n\
         MESSAGE person.city LENGTH(person.ssn) person.ssn = \"\" AVAILABLE(person).\n\
         MESSAGE mask(person.ssn) INDEX(person.email, \"@\").\n\
         MESSAGE IF person.ssn = \"\" THEN \"none\" ELSE \"set\".\n\
         EXPORT person EXCEPT email ssn password.\n\
         PUT SCREEN ROW 1 person.ssn.\n\
         logger:WRITE-MESSAGE(person.ssn).\n\
         OUTPUT TO \"x.txt\".\n\
         OUTPUT CLOSE.\n\
         DISPLAY person.email.\n\
         OUTPUT TO TERMINAL.\n\
         DISPLAY person.email.\n\
         OUTPUT TO \"x.txt\".\n\
         RUN other.p.\n\
         DISPLAY person.email.\n\
         FUNCTION mask RETURNS CHARACTER (INPUT c AS CHARACTER):\n\
           RETURN \"***\".\n\
         END FUNCTION.\n",
    );
    assert_eq!(found, [] as [&str; 0]);
}

#[test]
fn a_variable_brings_a_field_only_when_every_path_gives_it_one() {
    let found = program(
        LOGGED,
        "DEFINE VARIABLE always AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE both AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE one AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE gone AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE filled AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE chained AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE read-over AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE typed AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE maybe AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE part AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE raised AS CHARACTER NO-UNDO.\n\
         always = TRIM(person.ssn).\n\
         IF person.city = \"\" THEN both = person.ssn. ELSE both = person.email.\n\
         IF person.city = \"\" THEN one = person.ssn.\n\
         gone = person.ssn.\n\
         gone = \"\".\n\
         filled = person.ssn.\n\
         RUN other.p (OUTPUT filled).\n\
         chained = \"ssn \" + always.\n\
         MESSAGE always.\n\
         MESSAGE both.\n\
         MESSAGE one.\n\
         MESSAGE gone.\n\
         MESSAGE filled.\n\
         MESSAGE chained.\n\
         read-over = person.ssn.\n\
         IMPORT read-over.\n\
         MESSAGE read-over.\n\
         typed = person.ssn.\n\
         MESSAGE \"new\" UPDATE typed.\n\
         MESSAGE typed.\n\
         ASSIGN maybe = person.ssn WHEN person.city = \"\".\n\
         MESSAGE maybe.\n\
         part = person.ssn.\n\
         ENTRY(1, part) = \"\".\n\
         MESSAGE part.\n\
         DO ON ERROR UNDO, LEAVE:\n\
           raised = person.ssn.\n\
         END.\n\
         MESSAGE raised.\n",
    );
    assert_eq!(
        found,
        [
            "a.p:21 This `MESSAGE` writes the classified field `person.ssn` (pii, held by \
             `always`)",
            "a.p:22 This `MESSAGE` writes the classified field `person.ssn` (pii, held by \
             `both`)",
            "a.p:26 This `MESSAGE` writes the classified field `person.ssn` (pii, held by \
             `chained`)",
        ]
    );
}

#[test]
fn a_variable_that_the_routine_does_not_own_alone_is_not_followed() {
    let found = program(
        LOGGED,
        "DEFINE VARIABLE elsewhere AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE undone AS CHARACTER.\n\
         DEFINE SHARED VARIABLE shared-one AS CHARACTER NO-UNDO.\n\
         elsewhere = person.ssn.\n\
         undone = person.ssn.\n\
         shared-one = person.ssn.\n\
         MESSAGE elsewhere undone shared-one.\n\
         PROCEDURE change:\n\
           elsewhere = \"\".\n\
         END PROCEDURE.\n\
         PROCEDURE own:\n\
           DEFINE VARIABLE local-one AS CHARACTER NO-UNDO.\n\
           FIND FIRST person NO-LOCK.\n\
           local-one = person.ssn.\n\
           MESSAGE local-one.\n\
         END PROCEDURE.\n",
    );
    assert_eq!(
        found,
        [
            "a.p:16 This `MESSAGE` writes the classified field `person.ssn` (pii, held by \
          `local-one`)"
        ]
    );
}

#[test]
fn a_temp_table_like_the_table_holds_its_classes() {
    let found = program(
        LOGGED,
        "DEFINE TEMP-TABLE tt LIKE person.\n\
         DEFINE TEMP-TABLE tu FIELD contact LIKE person.email FIELD city AS CHARACTER.\n\
         DEFINE TEMP-TABLE tv LIKE tt.\n\
         DEFINE TEMP-TABLE plain FIELD email AS CHARACTER.\n\
         FIND FIRST tt.\n\
         FIND FIRST tu.\n\
         FIND FIRST tv.\n\
         FIND FIRST plain.\n\
         MESSAGE tt.ssn.\n\
         MESSAGE tu.contact tu.city.\n\
         MESSAGE tv.email.\n\
         MESSAGE plain.email.\n\
         EXPORT tu.\n",
    );
    assert_eq!(
        found,
        [
            "a.p:10 This `MESSAGE` writes the classified field `tt.ssn` (pii)",
            "a.p:11 This `MESSAGE` writes the classified field `tu.contact` (pii)",
            "a.p:12 This `MESSAGE` writes the classified field `tv.email` (pii)",
            "a.p:14 This `EXPORT` writes the classified field `tu.contact` (pii)",
        ]
    );
}

#[test]
fn a_sink_in_an_include_is_reported_once_in_the_include() {
    let dir = workspace(
        CLASSES,
        &[
            ("show.i", "MESSAGE person.ssn.\n"),
            ("a.p", "FIND FIRST person NO-LOCK.\n{show.i}\n"),
            ("b.p", "FIND FIRST person NO-LOCK.\n{show.i}\n"),
        ],
    );
    assert_eq!(
        check(&dir, LOGGED),
        ["show.i:1 This `MESSAGE` writes the classified field `person.ssn` (pii)"]
    );
}

#[test]
fn without_classes_nothing_is_reported() {
    let text = format!("{HEAD}MESSAGE person.ssn.\n");
    let dir = workspace("", &[("a.p", &text)]);
    assert_eq!(check(&dir, LOGGED), [] as [&str; 0]);
}

const SERIALIZED: &str = "ABLSEC021";

const ALL: &str = "`person.email` (pii), `person.password` (credential), `person.ssn` (pii)";

#[test]
fn each_holder_of_a_classified_field_is_named_when_it_is_serialized() {
    let found = program(
        SERIALIZED,
        "DEFINE TEMP-TABLE tt LIKE person.\n\
         DEFINE TEMP-TABLE tu FIELD contact LIKE person.email FIELD gone LIKE person.ssn SERIALIZE-HIDDEN.\n\
         DEFINE BUFFER other FOR person.\n\
         DEFINE DATASET ds FOR tu.\n\
         DEFINE VARIABLE lok AS LOGICAL NO-UNDO.\n\
         BUFFER person:SERIALIZE-ROW(\"JSON\", \"file\", \"a\").\n\
         BUFFER other:WRITE-JSON(\"file\", \"a\").\n\
         TEMP-TABLE tt:WRITE-JSON(\"file\", \"a\").\n\
         lok = TEMP-TABLE tu:WRITE-XML(\"file\", \"a\").\n\
         DATASET ds:WRITE-JSON(\"file\", \"a\").\n\
         IF NOT TEMP-TABLE tu:DEFAULT-BUFFER-HANDLE:SERIALIZE-ROW(\"JSON\", \"file\", \"a\") THEN\n\
           MESSAGE \"no\".\n",
    );
    let whole = |line, method: &str, holder: &str, name: &str| {
        let fields = ALL.replace("person.", &format!("{name}."));
        format!(
            "a.p:{line} `{method}` writes {holder} `{name}` with the classified fields {fields}"
        )
    };
    let contact = |line, method: &str, holder: &str| {
        format!(
            "a.p:{line} `{method}` writes {holder} with the classified field `tu.contact` (pii)"
        )
    };
    assert_eq!(
        found,
        [
            whole(7, "SERIALIZE-ROW", "buffer", "person"),
            format!("a.p:8 `WRITE-JSON` writes buffer `other` with the classified fields {ALL}"),
            whole(9, "WRITE-JSON", "temp-table", "tt"),
            contact(10, "WRITE-XML", "temp-table `tu`"),
            contact(11, "WRITE-JSON", "dataset `ds`"),
            contact(12, "SERIALIZE-ROW", "temp-table `tu`"),
        ]
    );
}

#[test]
fn a_handle_variable_brings_the_data_that_every_path_gives_it() {
    let found = program(
        SERIALIZED,
        "DEFINE TEMP-TABLE tu FIELD contact LIKE person.email.\n\
         DEFINE TEMP-TABLE plain FIELD a AS CHARACTER.\n\
         DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE copy AS HANDLE NO-UNDO.\n\
         h = TEMP-TABLE tu:HANDLE.\n\
         h:WRITE-JSON(\"file\", \"a\").\n\
         copy = h.\n\
         copy:DEFAULT-BUFFER-HANDLE:SERIALIZE-ROW(\"JSON\", \"file\", \"a\").\n\
         IF person.city = \"\" THEN h = TEMP-TABLE plain:HANDLE.\n\
         h:WRITE-JSON(\"file\", \"a\").\n\
         RUN other.p (OUTPUT copy).\n\
         copy:WRITE-JSON(\"file\", \"a\").\n",
    );
    let held = |line, method: &str, variable: &str| {
        format!(
            "a.p:{line} `{method}` writes temp-table `tu`, held by `{variable}`, with the \
             classified field `tu.contact` (pii)"
        )
    };
    assert_eq!(
        found,
        [held(7, "WRITE-JSON", "h"), held(9, "SERIALIZE-ROW", "copy"),]
    );
}

#[test]
fn hidden_fields_and_records_without_classified_fields_are_not_reported() {
    let found = program(
        SERIALIZED,
        "DEFINE TEMP-TABLE tt FIELD contact LIKE person.email SERIALIZE-HIDDEN\n\
           FIELD secret LIKE person.ssn XML-NODE-TYPE \"HIDDEN\"\n\
           FIELD city LIKE person.city.\n\
         DEFINE TEMP-TABLE tv LIKE tt.\n\
         DEFINE TEMP-TABLE whole SERIALIZE-HIDDEN LIKE person.\n\
         DEFINE TEMP-TABLE plain FIELD email AS CHARACTER.\n\
         DEFINE DATASET ds FOR plain.\n\
         DEFINE VARIABLE o AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
         TEMP-TABLE tt:WRITE-JSON(\"file\", \"a\").\n\
         TEMP-TABLE tv:WRITE-JSON(\"file\", \"a\").\n\
         TEMP-TABLE whole:WRITE-JSON(\"file\", \"a\").\n\
         TEMP-TABLE plain:WRITE-JSON(\"file\", \"a\").\n\
         DATASET ds:WRITE-XML(\"file\", \"a\").\n\
         TEMP-TABLE unknown:WRITE-JSON(\"file\", \"a\").\n\
         o:WRITE-JSON(\"file\", \"a\").\n",
    );
    assert_eq!(found, [] as [&str; 0]);
}

#[test]
fn a_file_that_hides_a_field_through_a_handle_is_not_judged() {
    let found = program(
        SERIALIZED,
        "DEFINE TEMP-TABLE tt LIKE person.\n\
         BUFFER tt:BUFFER-FIELD(\"ssn\"):SERIALIZE-HIDDEN = TRUE.\n\
         TEMP-TABLE tt:WRITE-JSON(\"file\", \"a\").\n",
    );
    assert_eq!(found, [] as [&str; 0]);
}
