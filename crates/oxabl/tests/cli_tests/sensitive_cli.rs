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

ADD TABLE "account"
  AREA "Schema Area"

ADD FIELD "name" OF "account" AS character
  POSITION 2
  ORDER 10

ADD FIELD "pwd" OF "account" AS character
  POSITION 3
  ORDER 20

ADD FIELD "pin" OF "account" AS integer
  POSITION 4
  ORDER 30

ADD FIELD "oldpwd" OF "account" AS character
  POSITION 5
  ORDER 40

ADD FIELD "apikey" OF "account" AS character
  POSITION 6
  ORDER 50
  FIELD-TRIGGER "ASSIGN" NO-OVERRIDE PROCEDURE "trig/apikey.p" CRC "?"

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
fn a_stream_that_the_routine_sends_to_the_terminal_is_not_a_sink() {
    let found = program(
        LOGGED,
        "DEFINE STREAM s.\n\
         DEFINE STREAM other.\n\
         OUTPUT TO TERMINAL.\n\
         OUTPUT STREAM s TO TERMINAL.\n\
         PUT person.ssn.\n\
         EXPORT person.ssn.\n\
         PUT STREAM s person.ssn.\n\
         EXPORT STREAM s person.ssn.\n\
         DISPLAY STREAM s person.ssn.\n\
         DISPLAY STREAM other person.ssn.\n\
         RUN away.p.\n\
         PUT person.ssn.\n\
         EXPORT STREAM s person.ssn.\n\
         OUTPUT TO TERMINAL.\n\
         OUTPUT STREAM s TO TERMINAL.\n\
         PUBLISH \"changed\".\n\
         PUT STREAM s person.ssn.\n\
         OUTPUT TO TERMINAL.\n\
         OUTPUT CLOSE.\n\
         EXPORT person.ssn.\n\
         IF person.city = \"\" THEN OUTPUT TO TERMINAL. ELSE OUTPUT TO VALUE(\"f\").\n\
         PUT person.ssn.\n\
         DISPLAY person.ssn.\n\
         OUTPUT TO TERMINAL.\n\
         FOR EACH person NO-LOCK:\n\
           PUT person.ssn.\n\
         END.\n",
    );
    let lines: Vec<&str> = found.iter().map(|f| f.split_once(' ').unwrap().0).collect();
    assert_eq!(
        lines,
        ["a.p:11", "a.p:13", "a.p:14", "a.p:18", "a.p:21", "a.p:23"]
    );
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
fn a_screen_assign_ends_what_a_variable_holds() {
    let found = program(
        LOGGED,
        "DEFINE VARIABLE typed AS CHARACTER NO-UNDO.\n\
         typed = person.ssn.\n\
         ASSIGN typed.\n\
         MESSAGE typed.\n",
    );
    assert_eq!(found, [] as [&str; 0]);
}

#[test]
fn each_routine_that_declares_a_name_has_its_own_variable() {
    let found = program(
        LOGGED,
        "PROCEDURE one:\n\
           DEFINE VARIABLE held AS CHARACTER NO-UNDO.\n\
           held = person.ssn.\n\
           MESSAGE held.\n\
         END PROCEDURE.\n\
         PROCEDURE two:\n\
           DEFINE VARIABLE held AS CHARACTER NO-UNDO.\n\
           MESSAGE held.\n\
         END PROCEDURE.\n",
    );
    assert_eq!(
        found,
        ["a.p:5 This `MESSAGE` writes the classified field `person.ssn` (pii, held by `held`)"]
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

/// The AVM refuses such a file, so the rules do not guess which one is meant.
#[test]
fn a_temp_table_name_with_two_definitions_holds_no_class() {
    let body = "PROCEDURE one:\n\
                  DEFINE TEMP-TABLE tt FIELD ssn AS CHARACTER.\n\
                  DEFINE TEMP-TABLE same LIKE person.\n\
                END PROCEDURE.\n\
                PROCEDURE two:\n\
                  DEFINE TEMP-TABLE tt LIKE person.\n\
                  DEFINE TEMP-TABLE same LIKE person.\n\
                  FIND FIRST tt.\n\
                  MESSAGE tt.ssn.\n\
                  EXPORT tt.\n\
                  TEMP-TABLE tt:WRITE-JSON(\"file\", \"a\").\n\
                  FIND FIRST same.\n\
                  MESSAGE same.ssn.\n\
                  TEMP-TABLE same:WRITE-JSON(\"file\", \"a\").\n\
                END PROCEDURE.\n";
    assert_eq!(
        program(LOGGED, body),
        ["a.p:14 This `MESSAGE` writes the classified field `same.ssn` (pii)"]
    );
    assert_eq!(
        program(SERIALIZED, body),
        [format!(
            "a.p:15 `WRITE-JSON` writes temp-table `same` with the classified fields {}",
            ALL.replace("person.", "same.")
        )]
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

const STORED: &str = "ABLSEC022";

const CREDENTIALS: &str = "credential = [\"account.pwd\", \"account.pin\", \"account.oldpwd\", \"account.apikey\"]\n\
     pii = [\"account.name\"]\n";

/// The findings about one program that holds an `account` record.
fn storing(body: &str) -> Vec<String> {
    let text = format!("FIND FIRST account EXCLUSIVE-LOCK.\n{body}");
    check(&workspace(CREDENTIALS, &[("a.p", &text)]), STORED)
}

/// `line: what the field gets` of each finding.
fn stored(found: &[String]) -> Vec<String> {
    found
        .iter()
        .map(|f| {
            let (at, message) = f.split_once(' ').unwrap();
            let line = at.split_once(':').unwrap().1;
            let message = message.replace("The credential field ", "");
            let message = message.replace(" with no digest or encryption function", "");
            format!("{line}: {}", message.trim_end_matches(','))
        })
        .collect()
}

#[test]
fn a_credential_stored_from_a_known_source_is_reported() {
    let found = storing(
        "DEFINE INPUT PARAMETER pPwd AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE w AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         account.pwd = \"changeme\".\n\
         account.pin = 1234.\n\
         ASSIGN account.pwd = TRIM(pPwd) account.oldpwd = account.name.\n\
         account.pwd = INPUT c.\n\
         account.pwd = w:SCREEN-VALUE.\n\
         account.pwd = \"x-\" + HEX-ENCODE(pPwd).\n\
         c = w:SCREEN-VALUE.\n\
         account.pwd = CAPS(c).\n\
         UPDATE account.pwd.\n\
         SET account.name account.pwd.\n\
         UPDATE account.\n\
         UPDATE c.\n\
         account.pwd = c.\n\
         PROMPT-FOR c.\n\
         ASSIGN c.\n\
         account.pwd = c.\n\
         ASSIGN account.pwd.\n",
    );
    assert_eq!(
        stored(&found),
        [
            "5: `account.pwd` gets a literal",
            "6: `account.pin` gets a literal",
            "7: `account.oldpwd` gets another field",
            "7: `account.pwd` gets `pPwd`, which holds a parameter",
            "8: `account.pwd` gets a value from the screen",
            "9: `account.pwd` gets a value from the screen",
            "10: `account.pwd` gets `pPwd`, which holds a parameter",
            "12: `account.pwd` gets `c`, which holds a value from the screen",
            "13: `account.pwd` gets a value from the screen",
            "14: `account.pwd` gets a value from the screen",
            "15: `account.oldpwd` gets a value from the screen",
            "15: `account.pin` gets a value from the screen",
            "15: `account.pwd` gets a value from the screen",
            "17: `account.pwd` gets `c`, which holds a value from the screen",
            "20: `account.pwd` gets `c`, which holds a value from the screen",
            "21: `account.pwd` gets a value from the screen",
        ]
    );
}

#[test]
fn a_credential_from_an_input_frame_value_is_a_screen_value() {
    let found = storing(
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         account.pwd = INPUT FRAME f c.\n\
         account.pwd = INPUT BROWSE b c.\n\
         account.pwd = TRIM(INPUT FRAME {&FRAME-NAME} c).\n\
         account.pwd = CAPS(INPUT c).\n\
         account.oldpwd = INPUT FRAME f account.name.\n\
         account.pwd = INPUT FRAME f c + ENCODE(c).\n",
    );
    assert_eq!(
        stored(&found),
        [
            "3: `account.pwd` gets a value from the screen",
            "4: `account.pwd` gets a value from the screen",
            "5: `account.pwd` gets a value from the screen",
            "6: `account.pwd` gets a value from the screen",
            "7: `account.oldpwd` gets a value from the screen",
        ]
    );
}

#[test]
fn a_parameter_of_a_function_a_method_and_a_buffer_copy_clause_are_sources() {
    let procedure = "PROCEDURE save:\n\
                     DEFINE INPUT-OUTPUT PARAMETER pPwd AS CHARACTER.\n\
                     FIND FIRST account EXCLUSIVE-LOCK.\n\
                     account.pwd = pPwd.\n\
                     END PROCEDURE.\n\
                     FUNCTION keep RETURNS LOGICAL (INPUT pNew AS CHARACTER):\n\
                     FIND FIRST account EXCLUSIVE-LOCK.\n\
                     account.pwd = pNew.\n\
                     RETURN TRUE.\n\
                     END FUNCTION.\n\
                     DEFINE TEMP-TABLE ttIn FIELD name AS CHARACTER.\n\
                     BUFFER-COPY ttIn TO account ASSIGN account.pwd = \"start\".\n";
    let class = "CLASS Keeper:\n\
                 METHOD PUBLIC VOID Keep(INPUT pNew AS CHARACTER):\n\
                 FIND FIRST account EXCLUSIVE-LOCK.\n\
                 account.pwd = pNew.\n\
                 END METHOD.\n\
                 METHOD PUBLIC VOID Change(INPUT pNew AS CHARACTER):\n\
                 FIND FIRST account EXCLUSIVE-LOCK.\n\
                 account.oldpwd = pNew.\n\
                 END METHOD.\n\
                 END CLASS.\n";
    let dir = workspace(CREDENTIALS, &[("a.p", procedure), ("Keeper.cls", class)]);
    assert_eq!(
        check(&dir, STORED)
            .iter()
            .map(|f| f.split_once(' ').unwrap().0)
            .collect::<Vec<_>>(),
        ["Keeper.cls:4", "Keeper.cls:8", "a.p:4", "a.p:8", "a.p:12"]
    );
}

/// The parameters that a member declares between its parentheses are read as
/// the ones of a `DEFINE PARAMETER` statement are.
#[test]
fn a_parameter_in_the_signature_of_a_member_is_declared_as_in_a_procedure() {
    let class = "CLASS Keeper:\n\
                 DEFINE TEMP-TABLE ttIn FIELD a AS CHARACTER.\n\
                 DEFINE TEMP-TABLE ttMade FIELD a AS CHARACTER.\n\
                 DEFINE PUBLIC PROPERTY Secret AS CHARACTER NO-UNDO\n\
                 GET.\n\
                 SET (INPUT pv AS CHARACTER):\n\
                 FIND FIRST account EXCLUSIVE-LOCK.\n\
                 account.pwd = pv.\n\
                 END SET.\n\
                 CONSTRUCTOR PUBLIC Keeper(INPUT TABLE ttMade):\n\
                 FIND FIRST ttMade.\n\
                 FIND FIRST account EXCLUSIVE-LOCK.\n\
                 account.pwd = ttMade.a.\n\
                 END CONSTRUCTOR.\n\
                 METHOD PUBLIC VOID Load(INPUT TABLE ttIn):\n\
                 FIND FIRST ttIn.\n\
                 FIND FIRST account EXCLUSIVE-LOCK.\n\
                 account.pwd = ttIn.a.\n\
                 END METHOD.\n\
                 METHOD PRIVATE VOID Dump(BUFFER bAccount FOR account):\n\
                 BUFFER bAccount:WRITE-JSON(\"file\", \"a\").\n\
                 END METHOD.\n\
                 END CLASS.\n";
    let dir = workspace(CREDENTIALS, &[("Keeper.cls", class)]);
    let places = |code| {
        check(&dir, code)
            .iter()
            .map(|f| f.split_once(' ').unwrap().0.to_string())
            .collect::<Vec<_>>()
    };
    assert_eq!(
        places(STORED),
        ["Keeper.cls:8", "Keeper.cls:13", "Keeper.cls:18"]
    );
    assert_eq!(places(SERIALIZED), ["Keeper.cls:21"]);
}

#[test]
fn a_digest_an_unjudged_call_and_an_unknown_value_are_not_reported() {
    let found = storing(
        "DEFINE INPUT PARAMETER pPwd AS CHARACTER NO-UNDO.\n\
         DEFINE INPUT PARAMETER pNew AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE cUndo AS CHARACTER.\n\
         account.pwd = ENCODE(pPwd).\n\
         account.pwd = HEX-ENCODE(MESSAGE-DIGEST(\"SHA-512\", pPwd)).\n\
         account.pwd = BASE64-ENCODE(ENCRYPT(pPwd)).\n\
         account.pwd = \"v1$\" + hash(pPwd).\n\
         account.pwd = SUBSTITUTE(\"&1\", ENCODE(pPwd)).\n\
         account.pwd = IF pPwd = \"\" THEN \"\" ELSE ENCODE(pPwd).\n\
         account.pwd = \"\".\n\
         account.pwd = ?.\n\
         account.pin = 0.\n\
         account.pin = 0.0.\n\
         account.oldpwd = account.pwd.\n\
         c = pPwd.\n\
         IF pNew <> \"\" THEN c = ENCODE(c).\n\
         account.pwd = c.\n\
         RUN hash.p (OUTPUT c).\n\
         account.pwd = c.\n\
         pNew = ENCODE(pNew).\n\
         account.pwd = pNew.\n\
         c = \"plain\".\n\
         ASSIGN c = ENCODE(c) account.pwd = c.\n\
         cUndo = \"plain\".\n\
         account.pwd = cUndo.\n\
         account.apikey = \"abc\".\n\
         UPDATE account.name.\n\
         UPDATE account EXCEPT pwd pin oldpwd apikey.\n\
         account.name = \"plain\".\n\
         DEFINE OUTPUT PARAMETER pOut AS CHARACTER NO-UNDO.\n\
         account.pwd = pOut.\n\
         FUNCTION hash RETURNS CHARACTER (INPUT p AS CHARACTER):\n\
           RETURN ENCODE(p).\n\
         END FUNCTION.\n",
    );
    assert_eq!(found, [] as [&str; 0]);
}

#[test]
fn a_credential_copied_to_another_credential_is_not_reported() {
    let found = storing("account.oldpwd = account.pwd.\n");
    assert_eq!(found, [] as [&str; 0]);
}

#[test]
fn a_copy_is_reported_only_from_a_field_with_another_class() {
    let classes = "credential = [\"account.pwd\", \"account.oldpwd\"]\npii = [\"account.name\"]\n";
    let text = "FIND FIRST account EXCLUSIVE-LOCK.\n\
                DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
                account.pwd = account.name.\n\
                account.pwd = account.apikey.\n\
                account.pwd = account.oldpwd.\n\
                c = account.apikey.\n\
                account.pwd = c.\n\
                c = account.name.\n\
                account.pwd = c.\n";
    let found = check(&workspace(classes, &[("a.p", text)]), STORED);
    assert_eq!(
        stored(&found),
        [
            "3: `account.pwd` gets another field",
            "9: `account.pwd` gets `c`, which holds another field",
        ]
    );
}

#[test]
fn a_statement_that_names_a_credential_twice_is_reported_once() {
    let found = storing(
        "UPDATE account.pwd VALIDATE(account.pwd <> \"\", \"no\").\n\
         SET account.pwd account.\n",
    );
    assert_eq!(
        stored(&found),
        [
            "2: `account.pwd` gets a value from the screen",
            "3: `account.oldpwd` gets a value from the screen",
            "3: `account.pin` gets a value from the screen",
            "3: `account.pwd` gets a value from the screen",
        ]
    );
}

#[test]
fn a_field_is_a_source_only_when_the_file_gives_it_nothing_unknown() {
    let found = storing(
        "DEFINE INPUT PARAMETER pPwd AS CHARACTER NO-UNDO.\n\
         DEFINE TEMP-TABLE ttNew FIELD a AS CHARACTER FIELD b AS CHARACTER \
           FIELD d AS CHARACTER.\n\
         CREATE ttNew.\n\
         ttNew.a = pPwd.\n\
         ttNew.b = ENCODE(pPwd).\n\
         account.name = ENCODE(pPwd).\n\
         account.pwd = ttNew.a.\n\
         account.pwd = ttNew.b.\n\
         account.pwd = ttNew.d.\n\
         account.pwd = account.name.\n\
         ttNew.a = \"abc\".\n\
         DEFINE TEMP-TABLE ttGot FIELD a AS CHARACTER.\n\
         DEFINE TEMP-TABLE ttCopied FIELD a AS CHARACTER.\n\
         RUN fill.p (OUTPUT TABLE ttGot).\n\
         BUFFER-COPY account TO ttCopied.\n\
         ttGot.a = \"abc\".\n\
         ttCopied.a = \"abc\".\n\
         account.pwd = ttGot.a.\n\
         account.pwd = ttCopied.a.\n",
    );
    assert_eq!(stored(&found), ["8: `account.pwd` gets another field"]);
}

#[test]
fn an_input_temp_table_is_a_source_and_a_temp_table_stores_nothing() {
    let found = storing(
        "DEFINE TEMP-TABLE ttIn FIELD a AS CHARACTER.\n\
         DEFINE TEMP-TABLE ttOut FIELD a AS CHARACTER.\n\
         DEFINE TEMP-TABLE ttCopy LIKE account.\n\
         DEFINE INPUT PARAMETER TABLE FOR ttIn.\n\
         FIND FIRST ttIn.\n\
         CREATE ttCopy.\n\
         ttCopy.pwd = \"abc\".\n\
         account.pwd = ttIn.a.\n\
         FIND FIRST ttOut.\n\
         account.pwd = ttOut.a.\n",
    );
    assert_eq!(stored(&found), ["9: `account.pwd` gets a parameter"]);
}

/// A table and a variable can have one name, and an include that is checked
/// alone does not have the declaration of the variable.
#[test]
fn an_assignment_to_a_name_of_a_table_stores_no_record() {
    let set = "ASSIGN account = \"x\"\n  print-q.account = \"\".\naccount = \"y\".\n";
    let copy = "ASSIGN\n  {1}.f = {2}.f\n  {1}.account = {2}.account.\nSET {1}.account.\n";
    let temp = "DEFINE TEMP-TABLE a NO-UNDO FIELD f AS CHARACTER FIELD account AS CHARACTER.\n\
                DEFINE TEMP-TABLE b NO-UNDO LIKE a.\n{copy.i a b}\n";
    let dir = workspace(
        CREDENTIALS,
        &[
            ("set.i", set),
            ("copy.i", copy),
            ("a.p", temp),
            ("b.p", "ASSIGN account.\n"),
        ],
    );
    let found = check(&dir, STORED);
    let files: Vec<&str> = found.iter().map(|f| f.split_once(' ').unwrap().0).collect();
    assert_eq!(files, ["b.p:1"; 3], "{found:?}");
}

/// The first word of each finding: its path and line.
fn places(found: &[String]) -> Vec<&str> {
    found.iter().map(|f| f.split_once(' ').unwrap().0).collect()
}

#[test]
fn text_that_did_not_arrive_ends_what_a_variable_holds() {
    let found = program(
        LOGGED,
        "DEFINE VARIABLE a AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE b AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE d AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE e AS CHARACTER NO-UNDO.\n\
         a = person.email.\n\
         MESSAGE a.\n\
         {mask.i a}.\n\
         MESSAGE a.\n\
         b = person.email {tail.i}.\n\
         MESSAGE b.\n\
         IF person.city = \"\" THEN DO:\n\
           c = person.email.\n\
           {mask.i c}.\n\
         END.\n\
         MESSAGE c.\n\
         d = person.email.\n\
         IF person.city = \"\" THEN RETURN.\n\
         {&UNSET}\n\
         MESSAGE d.\n\
         MESSAGE person.ssn.\n\
         e = person.email.\n\
         MESSAGE e.\n\
         IF person.city = \"\" THEN DO:\n\
           e = person.email.\n\
           {mask.i e}\n\
         END.\n\
         ELSE e = person.email.\n\
         MESSAGE e.\n",
    );
    assert_eq!(places(&found), ["a.p:8", "a.p:22", "a.p:24"]);
}

#[test]
fn text_that_did_not_arrive_ends_what_is_known_of_a_stream() {
    let found = program(
        LOGGED,
        "OUTPUT TO \"x.txt\".\n\
         {reopen.i}.\n\
         DISPLAY person.ssn.\n\
         OUTPUT TO TERMINAL.\n\
         {reopen.i}.\n\
         PUT person.ssn.\n",
    );
    assert_eq!(places(&found), ["a.p:7"]);
}

#[test]
fn a_handle_is_not_known_after_text_that_did_not_arrive() {
    let body = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
                h = BUFFER person:HANDLE.\n\
                h:WRITE-JSON(\"file\", \"a\").\n";
    assert_eq!(places(&program(SERIALIZED, body)), ["a.p:4"]);
    // What did not arrive could hide the field through a handle.
    let with = format!("{body}BUFFER person:WRITE-JSON(\"file\", \"a\").\n{{hide.i}}.\n");
    assert_eq!(program(SERIALIZED, &with), [] as [&str; 0]);
}

#[test]
fn a_temp_table_is_no_source_when_text_did_not_arrive() {
    let body = "DEFINE INPUT PARAMETER pPwd AS CHARACTER NO-UNDO.\n\
                DEFINE TEMP-TABLE ttNew FIELD a AS CHARACTER.\n\
                CREATE ttNew.\n\
                ttNew.a = \"abc\".\n\
                account.pwd = ttNew.a.\n\
                account.pwd = pPwd.\n";
    assert_eq!(places(&storing(body)), ["a.p:6", "a.p:7"]);
    // The include could have put a digest in the temp-table.
    let lost = format!("{body}{{hash.i}}.\n");
    assert_eq!(places(&storing(&lost)), ["a.p:7"]);
    let before = body.replace(
        "account.pwd = pPwd.",
        "{hash.i pPwd}.\naccount.pwd = pPwd.\naccount.pwd = \"abc\".",
    );
    assert_eq!(places(&storing(&before)), ["a.p:9"]);
}

#[test]
fn a_file_whose_parse_recovered_is_not_judged() {
    const BROKEN: &str = "x = ( .\n";
    let logged = format!("MESSAGE person.ssn.\n{BROKEN}");
    let serialized = format!("BUFFER person:WRITE-JSON(\"file\", \"a\").\n{BROKEN}");
    let stored = format!("account.pwd = \"abc\".\n{BROKEN}");
    assert_eq!(program(LOGGED, &logged), [] as [&str; 0]);
    assert_eq!(program(SERIALIZED, &serialized), [] as [&str; 0]);
    assert_eq!(storing(&stored), [] as [&str; 0]);
}
