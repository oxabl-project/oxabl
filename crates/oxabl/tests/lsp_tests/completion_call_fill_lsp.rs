//! The call fill through the real `oxabl lsp`: an item of a procedure, a
//! function, a program, a method or a constructor writes the call with one
//! snippet placeholder for each parameter, as signature help reads the callee
//! (`docs/design/call-fill.md`).
//!
//! All fixtures are synthetic ABL.

use crate::common::wait;
use crate::session;

use crate::completion;

use completion::{
    Answer, CLASS, Case, FUNCTION, Files, List, METHOD, Ws, capabilities, label, new_text,
};
use serde_json::{Value, json};
use session::file_uri;

/// `InsertTextFormat.Snippet`.
const SNIPPET_FORMAT: u64 = 2;
const HINTS: &str = "editor.action.triggerParameterHints";
const FILL: &str = "oxabl.fillCall";
const FILE_KIND: u64 = 17;

const DO_WORK: &str = "PROCEDURE DoWork:\n    \
    DEFINE INPUT PARAMETER piCount AS INTEGER NO-UNDO.\n    \
    DEFINE OUTPUT PARAMETER pcName AS CHARACTER NO-UNDO.\n    \
    DEFINE INPUT-OUTPUT PARAMETER plOk AS LOGICAL NO-UNDO.\n\
    END PROCEDURE.\n";

const FUNCTIONS: &str = "FUNCTION Twice RETURNS INTEGER (INPUT piValue AS INTEGER, OUTPUT pcNote AS CHARACTER):\n    \
    RETURN piValue * 2.\n\
    END FUNCTION.\n\
    FUNCTION Stamp RETURNS CHARACTER ():\n    \
    RETURN \"now\".\n\
    END FUNCTION.\n\
    DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n";

/// The program `prog.p`, with two parameters, and `blind.p`, whose
/// parameters start with an include.
fn programs(files: Files) -> Files {
    files
        .file(
            "prog.p",
            "DEFINE INPUT PARAMETER pcIn AS CHARACTER NO-UNDO.\n\
             DEFINE OUTPUT PARAMETER piOut AS INTEGER NO-UNDO.\n\
             piOut = LENGTH(pcIn).\n",
        )
        .file(
            "blind.p",
            "{params.i}\nDEFINE INPUT PARAMETER pcIn AS CHARACTER NO-UNDO.\n",
        )
        .file(
            "params.i",
            "DEFINE INPUT PARAMETER piFirst AS INTEGER NO-UNDO.\n",
        )
}

/// The item `label` of `kind`, with its inserted text, its format and its
/// command.
#[track_caller]
fn fill(list: &List, kind: u64, label: &str) -> (String, Option<u64>, Option<String>) {
    let item = list.item(kind, label);
    (
        new_text(item).to_string(),
        item["insertTextFormat"].as_u64(),
        item["command"]["command"].as_str().map(str::to_string),
    )
}

#[track_caller]
fn assert_fill(list: &List, kind: u64, label: &str, text: &str, command: Option<&str>) {
    let (got, format, got_command) = fill(list, kind, label);
    assert_eq!(got, text, "the text of `{label}` in {}", list.summary());
    assert_eq!(format, Some(SNIPPET_FORMAT), "`{label}` is a snippet");
    assert_eq!(got_command.as_deref(), command, "the command of `{label}`");
}

/// The item writes its name only: no snippet, no command.
#[track_caller]
fn assert_name_only(list: &List, kind: u64, label: &str) {
    let (got, format, command) = fill(list, kind, label);
    assert_eq!(
        got,
        label,
        "`{label}` writes its name only in {}",
        list.summary()
    );
    assert_ne!(format, Some(SNIPPET_FORMAT), "`{label}` is no snippet");
    assert_eq!(command, None, "`{label}` has no command");
}

fn options(call_arguments: &str) -> Value {
    json!({"completion": {"callArguments": call_arguments, "fillCommand": true}})
}

#[test]
fn run_of_an_internal_procedure_writes_each_parameter_with_its_mode() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("main.p", &format!("{DO_WORK}RUN Do|"));
    assert_fill(
        answer.list(),
        FUNCTION,
        "DoWork",
        "DoWork (${1:piCount}, OUTPUT ${2:pcName}, INPUT-OUTPUT ${3:plOk}).$0",
        Some(HINTS),
    );
}

#[test]
fn the_modes_follow_the_keyword_case_of_the_project() {
    let mut ws = Files::config_n(Case::Lower).start();
    let answer = ws.complete("main.p", &format!("{DO_WORK}run Do|"));
    assert_fill(
        answer.list(),
        FUNCTION,
        "DoWork",
        "DoWork (${1:piCount}, output ${2:pcName}, input-output ${3:plOk}).$0",
        Some(HINTS),
    );
}

#[test]
fn a_table_a_buffer_and_a_dataset_get_their_keyword() {
    let mut ws = Files::config_n(Case::Upper).start();
    let text = "DEFINE TEMP-TABLE ttOrder NO-UNDO FIELD iNum AS INTEGER.\n\
                DEFINE DATASET dsOrder FOR ttOrder.\n\
                PROCEDURE Ship:\n    \
                DEFINE OUTPUT PARAMETER TABLE FOR ttOrder.\n    \
                DEFINE PARAMETER BUFFER bOrder FOR ttOrder.\n    \
                DEFINE INPUT PARAMETER DATASET FOR dsOrder.\n    \
                DEFINE INPUT PARAMETER phTable AS HANDLE NO-UNDO.\n\
                END PROCEDURE.\n\
                RUN Sh|";
    let answer = ws.complete("main.p", text);
    assert_fill(
        answer.list(),
        FUNCTION,
        "Ship",
        "Ship (OUTPUT TABLE ${1:ttOrder}, BUFFER ${2:bOrder}, DATASET ${3:dsOrder}, ${4:phTable}).$0",
        Some(HINTS),
    );
    // The keywords follow the keyword case of the project too.
    let mut ws = Files::config_n(Case::Lower).start();
    let answer = ws.complete("main.p", text);
    assert_fill(
        answer.list(),
        FUNCTION,
        "Ship",
        "Ship (output table ${1:ttOrder}, buffer ${2:bOrder}, dataset ${3:dsOrder}, ${4:phTable}).$0",
        Some(HINTS),
    );
}

#[test]
fn a_run_in_the_middle_of_a_line_gets_no_period() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        "main.p",
        &format!("{DO_WORK}IF TRUE THEN RUN Do| NO-ERROR.\n"),
    );
    assert_fill(
        answer.list(),
        FUNCTION,
        "DoWork",
        "DoWork (${1:piCount}, OUTPUT ${2:pcName}, INPUT-OUTPUT ${3:plOk})$0",
        Some(HINTS),
    );
}

#[test]
fn a_call_that_has_its_parentheses_gets_no_fill() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("main.p", &format!("{DO_WORK}RUN Do| (1, OUTPUT c, l).\n"));
    assert_name_only(answer.list(), FUNCTION, "DoWork");
}

#[test]
fn a_user_function_writes_its_arguments_in_parentheses() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("main.p", &format!("{FUNCTIONS}iTotal = Tw|"));
    assert_fill(
        answer.list(),
        FUNCTION,
        "Twice",
        "Twice(${1:piValue}, OUTPUT ${2:pcNote})$0",
        Some(HINTS),
    );
    let answer = ws.complete("other.p", &format!("{FUNCTIONS}iTotal = St|"));
    assert_fill(answer.list(), FUNCTION, "Stamp", "Stamp()$0", None);
}

#[test]
fn a_built_in_function_fills_the_arguments_its_syntax_needs() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("main.p", &format!("{FUNCTIONS}iTotal = ENT|"));
    // The delimiter is in brackets in the syntax: it is left out.
    assert_fill(
        answer.list(),
        FUNCTION,
        "ENTRY",
        "ENTRY(${1:element}, ${2:list})$0",
        Some(HINTS),
    );
}

#[test]
fn a_callee_with_several_declarations_gets_its_parentheses_and_signature_help() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("main.p", &format!("{FUNCTIONS}iTotal = DAT|"));
    // `DATE` has two syntaxes: the arguments pick one.
    assert_fill(answer.list(), FUNCTION, "DATE", "DATE($0)", Some(HINTS));
}

#[test]
fn a_class_gets_the_fill_of_a_reserved_built_in_function_only() {
    let mut ws = Files::config_n(Case::Upper).start();
    let class = |typed: &str| {
        format!(
            "CLASS Own:\n    METHOD PUBLIC VOID Probe():\n        DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n        iTotal = {typed}\n    END METHOD.\nEND CLASS.\n"
        )
    };
    // A parent class may have a method named `ABSOLUTE`; no routine can have
    // the reserved name `CHR`.
    let answer = ws.complete("Own.cls", &class("ABS|"));
    assert_name_only(answer.list(), FUNCTION, "ABSOLUTE");
    let answer = ws.complete("Own.cls", &class("CH|"));
    assert_fill(
        answer.list(),
        FUNCTION,
        "CHR",
        "CHR(${1:expression})$0",
        Some(HINTS),
    );
}

#[test]
fn a_built_in_function_that_signature_help_does_not_know_gets_no_fill() {
    let mut ws = Files::config_n(Case::Upper).start();
    // `TODAY` is not in the table of syntaxes.
    let answer = ws.complete("main.p", &format!("{FUNCTIONS}iTotal = TOD|"));
    assert_name_only(answer.list(), FUNCTION, "TODAY");
}

#[test]
fn the_setting_gives_the_parentheses_or_the_name_only() {
    let mut ws =
        Files::config_n(Case::Upper).start_with_options(capabilities(), options("parentheses"));
    let answer = ws.complete("main.p", &format!("{DO_WORK}RUN Do|"));
    assert_fill(
        answer.list(),
        FUNCTION,
        "DoWork",
        "DoWork ($0).",
        Some(HINTS),
    );
    let answer = ws.complete("other.p", &format!("{FUNCTIONS}iTotal = Tw|"));
    assert_fill(answer.list(), FUNCTION, "Twice", "Twice($0)", Some(HINTS));

    ws.session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeConfiguration",
        "params": {"settings": {"oxabl": {"completion": {"callArguments": "none"}}}}
    }));
    let answer = ws.complete("main.p", &format!("{DO_WORK}RUN Do|"));
    assert_name_only(answer.list(), FUNCTION, "DoWork");

    ws.session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeConfiguration",
        "params": {"settings": {"oxabl": {"completion": {"callArguments": "fill"}}}}
    }));
    let answer = ws.complete("main.p", &format!("{DO_WORK}RUN Do|"));
    assert_fill(
        answer.list(),
        FUNCTION,
        "DoWork",
        "DoWork (${1:piCount}, OUTPUT ${2:pcName}, INPUT-OUTPUT ${3:plOk}).$0",
        Some(HINTS),
    );
}

#[test]
fn a_client_without_snippets_gets_the_name_only() {
    // The client has the command, so only the missing snippet support stops
    // the fill and the command.
    let mut ws = Files::config_n(Case::Upper).start_with_options(
        completion::capabilities_with_snippets(false),
        options("fill"),
    );
    let answer = ws.complete("main.p", &format!("{DO_WORK}RUN Do|"));
    assert_name_only(answer.list(), FUNCTION, "DoWork");
}

/// Insert `name` at `cursor` of `rel` as the client does when it accepts an
/// item, as version 2, and ask for the fill at the end of the name.
#[track_caller]
fn ask_fill(ws: &mut Ws, rel: &str, cursor: completion::Cursor, name: &str, version: i32) -> Value {
    ws.change(
        rel,
        2,
        (cursor.line, cursor.character),
        (cursor.line, cursor.character),
        name,
    );
    let response = ws.session.request(
        "oxabl/callArguments",
        json!({
            "textDocument": {"uri": file_uri(&ws.path(rel)), "version": version},
            "position": {"line": cursor.line, "character": cursor.character + name.len() as u32}
        }),
    );
    assert!(response.get("error").is_none(), "{response}");
    response["result"].clone()
}

#[test]
fn a_program_is_filled_after_the_insert_through_the_command() {
    let mut ws =
        programs(Files::config_a(Case::Upper)).start_with_options(capabilities(), options("fill"));
    let cursor = ws.open_marked("main.p", "RUN |");
    let answer = ws.complete_at("main.p", cursor, None);
    let list = answer.list();
    // The base cannot give the parameters of a program: the item asks later.
    let (text, _, command) = fill(list, FILE_KIND, "prog.p");
    assert_eq!(text, "prog.p");
    assert_eq!(command.as_deref(), Some(FILL));
    let result = ask_fill(&mut ws, "main.p", cursor, "prog.p", 2);
    assert_eq!(
        result,
        json!({"snippet": " (${1:pcIn}, OUTPUT ${2:piOut}).$0", "parameterHints": true}),
    );
}

#[test]
fn a_program_with_a_parameter_include_gets_one_placeholder_for_the_include() {
    let mut ws =
        programs(Files::config_a(Case::Upper)).start_with_options(capabilities(), options("fill"));
    let cursor = ws.open_marked("main.p", "RUN |");
    let result = ask_fill(&mut ws, "main.p", cursor, "blind.p", 2);
    assert_eq!(
        result,
        json!({"snippet": " (${1:{params.i\\}}, ${2:pcIn}).$0", "parameterHints": true}),
    );
}

#[test]
fn a_fill_asked_for_an_older_text_answers_nothing() {
    let mut ws =
        programs(Files::config_a(Case::Upper)).start_with_options(capabilities(), options("fill"));
    let cursor = ws.open_marked("main.p", "RUN |");
    // The request names version 1; the server holds version 2.
    let result = ask_fill(&mut ws, "main.p", cursor, "prog.p", 1);
    assert_eq!(result, Value::Null);
}

#[test]
fn a_client_without_the_command_gets_no_command() {
    let mut ws = programs(Files::config_a(Case::Upper)).start();
    let answer = ws.complete("main.p", "RUN |");
    let (text, _, command) = fill(answer.list(), FILE_KIND, "prog.p");
    assert_eq!(text, "prog.p");
    assert_eq!(command, None);
}

#[test]
fn an_edit_of_the_declaration_never_gives_the_old_parameters() {
    let mut ws = Files::config_n(Case::Upper).start_with_options(capabilities(), options("fill"));
    let one = "PROCEDURE Grow:\n    DEFINE INPUT PARAMETER piOld AS INTEGER NO-UNDO.\nEND PROCEDURE.\nRUN Gr|";
    let answer = ws.complete("main.p", one);
    assert_fill(
        answer.list(),
        FUNCTION,
        "Grow",
        "Grow (${1:piOld}).$0",
        Some(HINTS),
    );
    // Rename the parameter: the base the next request reads may be the old one.
    ws.change("main.p", 2, (1, 27), (1, 32), "piNew");
    let (_, cursor) = completion::split_cursor(one);
    let answer = ws.complete_at("main.p", cursor, None);
    let (got, _, command) = fill(answer.list(), FUNCTION, "Grow");
    assert!(
        got == "Grow (${1:piNew}).$0" || (got == "Grow" && command.as_deref() == Some(FILL)),
        "the old parameters must not be written: {got} {command:?}"
    );
}

// Methods and constructors.

const OWN_HEAD: &str = "CLASS Own:
    METHOD PUBLIC VOID DoWork(INPUT piCount AS INTEGER, OUTPUT pcName AS CHARACTER, INPUT-OUTPUT plOk AS LOGICAL):
    END METHOD.
    METHOD PUBLIC VOID Greet():
    END METHOD.
    METHOD PUBLIC VOID Greet(INPUT pcName AS CHARACTER):
    END METHOD.
    METHOD PUBLIC VOID Reset():
    END METHOD.
    METHOD PUBLIC STATIC INTEGER Count(INPUT pcKind AS CHARACTER):
        RETURN 0.
    END METHOD.
    METHOD PUBLIC VOID Probe():
";

/// The class `Own` with `body` in a method of it.
fn own(body: &str) -> String {
    format!("{OWN_HEAD}        {body}\n    END METHOD.\nEND CLASS.\n")
}

const CALC: &str = "CLASS app.Calc:
    METHOD PUBLIC INTEGER Add(INPUT piLeft AS INTEGER, OUTPUT pcNote AS CHARACTER):
        RETURN 0.
    END METHOD.
    METHOD PUBLIC VOID Clear():
    END METHOD.
    METHOD PUBLIC VOID Greet():
    END METHOD.
    METHOD PUBLIC VOID Greet(INPUT pcName AS CHARACTER):
    END METHOD.
    METHOD PUBLIC STATIC INTEGER Parse(INPUT pcText AS CHARACTER):
        RETURN 0.
    END METHOD.
    METHOD PUBLIC VOID SetData({mparams.i}, INPUT pcDoc AS CHARACTER):
    END METHOD.
END CLASS.
";

const WIDGET: &str = "CLASS app.Widget:
    CONSTRUCTOR PUBLIC Widget(INPUT pcName AS CHARACTER, OUTPUT piSize AS INTEGER):
    END CONSTRUCTOR.
END CLASS.
";

const PAIR: &str = "CLASS app.Pair:
    CONSTRUCTOR PUBLIC Pair():
    END CONSTRUCTOR.
    CONSTRUCTOR PUBLIC Pair(INPUT pcLeft AS CHARACTER):
    END CONSTRUCTOR.
END CLASS.
";

const PLAIN: &str = "CLASS app.Plain:
    METHOD PUBLIC VOID Touch():
    END METHOD.
END CLASS.
";

const QUIET: &str = "CLASS app.Quiet:
    CONSTRUCTOR PUBLIC Quiet():
    END CONSTRUCTOR.
END CLASS.
";

const GATE: &str = "CLASS app.Gate:
    CONSTRUCTOR PUBLIC Gate({mparams.i}, INPUT pcName AS CHARACTER):
    END CONSTRUCTOR.
END CLASS.
";

fn classes(case: Case) -> Files {
    Files::config_a(case)
        .file("lib/app/Calc.cls", CALC)
        .file("lib/app/Widget.cls", WIDGET)
        .file("lib/app/Pair.cls", PAIR)
        .file("lib/app/Plain.cls", PLAIN)
        .file("lib/app/Quiet.cls", QUIET)
        .file("lib/app/Gate.cls", GATE)
        .file(
            "mparams.i",
            "INPUT piFirst AS INTEGER, INPUT pcSecond AS CHARACTER",
        )
        .file(
            "params.i",
            "DEFINE INPUT PARAMETER piFirst AS INTEGER NO-UNDO.\n",
        )
}

/// Ask at the `|` of `marked` in `file` until the list holds an item named
/// `wanted`: the member and class lists come from worker threads. The cursor
/// is where the document stays open for [`ask_fill`].
#[track_caller]
fn until(ws: &mut Ws, file: &str, marked: &str, wanted: &str) -> (completion::Cursor, Answer) {
    let cursor = ws.open_marked(file, marked);
    // The last answer goes back also when `wanted` never comes, for the caller to show.
    let mut last = None;
    wait::poll(|| {
        let answer = ws.complete_at(file, cursor, None);
        let found = match &answer {
            Answer::List(list) => list.items.iter().any(|item| label(item) == wanted),
            Answer::Null => false,
        };
        last = Some(answer);
        found
    });
    (cursor, last.expect("the wait asks at least once"))
}

#[test]
fn a_method_of_this_object_writes_each_parameter_with_its_mode() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("Own.cls", &own("THIS-OBJECT:Do|"));
    assert_fill(
        answer.list(),
        METHOD,
        "DoWork",
        "DoWork(${1:piCount}, OUTPUT ${2:pcName}, INPUT-OUTPUT ${3:plOk})$0",
        Some(HINTS),
    );
}

#[test]
fn a_method_with_no_parameters_writes_empty_parentheses() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("Own.cls", &own("THIS-OBJECT:Res|"));
    assert_fill(answer.list(), METHOD, "Reset", "Reset()$0", None);
}

#[test]
fn an_overloaded_method_writes_its_parentheses_and_signature_help() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("Own.cls", &own("THIS-OBJECT:Gre|"));
    assert_fill(answer.list(), METHOD, "Greet", "Greet($0)", Some(HINTS));
}

#[test]
fn a_method_is_filled_in_the_class_body_at_a_statement_start_and_in_an_expression() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("Own.cls", &own("Do|"));
    assert_fill(
        answer.list(),
        METHOD,
        "DoWork",
        "DoWork(${1:piCount}, OUTPUT ${2:pcName}, INPUT-OUTPUT ${3:plOk})$0",
        Some(HINTS),
    );
    let answer = ws.complete(
        "Own2.cls",
        &own("DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n        iTotal = Cou|"),
    );
    assert_fill(
        answer.list(),
        METHOD,
        "Count",
        "Count(${1:pcKind})$0",
        Some(HINTS),
    );
}

#[test]
fn a_static_method_after_a_type_name_is_filled() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    // A static method of the class of the file: the base holds it.
    let answer = ws.complete("Own.cls", &own("Own:Cou|"));
    assert_fill(
        answer.list(),
        METHOD,
        "Count",
        "Count(${1:pcKind})$0",
        Some(HINTS),
    );
    // A static method of another class file: the command.
    let (cursor, answer) = until(&mut ws, "main.p", "app.Calc:Pa|", "Parse");
    let (text, _, command) = fill(answer.list(), METHOD, "Parse");
    assert_eq!(text, "Parse");
    assert_eq!(command.as_deref(), Some(FILL));
    let result = ask_fill(&mut ws, "main.p", cursor, "rse", 2);
    assert_eq!(
        result,
        json!({"snippet": "(${1:pcText})$0", "parameterHints": true}),
    );
}

#[test]
fn a_method_of_another_class_file_is_filled_through_the_command() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    let head = "DEFINE VARIABLE oCalc AS app.Calc NO-UNDO.\n";
    for (at, (typed, name, rest, snippet, hints)) in [
        (
            "Ad",
            "Add",
            "d",
            "(${1:piLeft}, OUTPUT ${2:pcNote})$0",
            true,
        ),
        ("Cl", "Clear", "ear", "()$0", false),
        ("Gr", "Greet", "eet", "($0)", true),
    ]
    .into_iter()
    .enumerate()
    {
        let file = format!("main{at}.p");
        let marked = format!("{head}oCalc:{typed}|");
        let (cursor, answer) = until(&mut ws, &file, &marked, name);
        // The base holds no declaration of the class file: the item asks later.
        let (text, format, command) = fill(answer.list(), METHOD, name);
        assert_eq!(text, name);
        assert_ne!(format, Some(SNIPPET_FORMAT), "`{name}` is no snippet");
        assert_eq!(command.as_deref(), Some(FILL), "the command of `{name}`");
        let result = ask_fill(&mut ws, &file, cursor, rest, 2);
        assert_eq!(
            result,
            json!({"snippet": snippet, "parameterHints": hints}),
            "{name}"
        );
    }
}

#[test]
fn a_method_of_another_class_file_gets_no_command_from_a_client_without_it() {
    let mut ws = classes(Case::Upper).start();
    let marked = "DEFINE VARIABLE oCalc AS app.Calc NO-UNDO.\noCalc:Ad|";
    let (_, answer) = until(&mut ws, "main.p", marked, "Add");
    assert_name_only(answer.list(), METHOD, "Add");
}

#[test]
fn a_method_fill_follows_the_keyword_case_and_the_setting() {
    let mut ws = Files::config_n(Case::Lower).start();
    let answer = ws.complete("Own.cls", &own("THIS-OBJECT:Do|"));
    assert_fill(
        answer.list(),
        METHOD,
        "DoWork",
        "DoWork(${1:piCount}, output ${2:pcName}, input-output ${3:plOk})$0",
        Some(HINTS),
    );
    let mut ws =
        Files::config_n(Case::Upper).start_with_options(capabilities(), options("parentheses"));
    let answer = ws.complete("Own.cls", &own("THIS-OBJECT:Do|"));
    assert_fill(answer.list(), METHOD, "DoWork", "DoWork($0)", Some(HINTS));
    let mut ws = Files::config_n(Case::Upper).start_with_options(capabilities(), options("none"));
    let answer = ws.complete("Own.cls", &own("THIS-OBJECT:Do|"));
    assert_name_only(answer.list(), METHOD, "DoWork");
}

#[test]
fn a_method_call_that_has_its_parentheses_gets_no_fill() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete("Own.cls", &own("THIS-OBJECT:Do| (1, c, l)."));
    assert_name_only(answer.list(), METHOD, "DoWork");
}

#[test]
fn a_constructor_after_new_is_filled_through_the_command() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    for (at, (typed, name, rest, snippet, hints)) in [
        // One constructor: its parameters.
        (
            "app.Wi",
            "app.Widget",
            "dget",
            "(${1:pcName}, OUTPUT ${2:piSize})$0",
            true,
        ),
        // Several: the parentheses, and signature help picks.
        ("app.Pa", "app.Pair", "ir", "($0)", true),
        // None, or a default one: the empty parentheses.
        ("app.Pl", "app.Plain", "ain", "()$0", false),
        ("app.Qu", "app.Quiet", "iet", "()$0", false),
    ]
    .into_iter()
    .enumerate()
    {
        let file = format!("main{at}.p");
        let marked =
            format!("DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no = NEW {typed}|");
        let (cursor, answer) = until(&mut ws, &file, &marked, name);
        let (text, format, command) = fill(answer.list(), CLASS, name);
        assert_eq!(text, name);
        assert_ne!(format, Some(SNIPPET_FORMAT), "`{name}` is no snippet");
        assert_eq!(command.as_deref(), Some(FILL), "the command of `{name}`");
        let result = ask_fill(&mut ws, &file, cursor, rest, 2);
        assert_eq!(
            result,
            json!({"snippet": snippet, "parameterHints": hints}),
            "{name}"
        );
    }
}

#[test]
fn a_class_after_as_or_inherits_gets_no_constructor_fill() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    let (_, answer) = until(
        &mut ws,
        "main.p",
        "DEFINE VARIABLE o AS app.Wi| NO-UNDO.\n",
        "app.Widget",
    );
    assert_name_only(answer.list(), CLASS, "app.Widget");
}

#[test]
fn a_parameter_include_is_one_placeholder_in_a_unit_procedure() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    let answer = ws.complete(
        "main.p",
        "PROCEDURE Ship:\n    {params.i}\n    DEFINE INPUT PARAMETER pcTail AS CHARACTER NO-UNDO.\nEND PROCEDURE.\nRUN Sh|",
    );
    assert_fill(
        answer.list(),
        FUNCTION,
        "Ship",
        "Ship (${1:{params.i\\}}, ${2:pcTail}).$0",
        Some(HINTS),
    );
}

#[test]
fn a_parameter_include_is_one_placeholder_in_a_method_of_the_unit_and_of_a_class_file() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    let own_class = "CLASS Own:\n    METHOD PUBLIC VOID SetData({mparams.i}, INPUT pcDoc AS CHARACTER):\n    END METHOD.\n    METHOD PUBLIC VOID Probe():\n        THIS-OBJECT:Set|\n    END METHOD.\nEND CLASS.\n";
    let answer = ws.complete("Own.cls", own_class);
    assert_fill(
        answer.list(),
        METHOD,
        "SetData",
        "SetData(${1:{mparams.i\\}}, ${2:pcDoc})$0",
        Some(HINTS),
    );
    // A method of a class file, through the command.
    let marked = "DEFINE VARIABLE oCalc AS app.Calc NO-UNDO.\noCalc:SetD|";
    let (cursor, answer) = until(&mut ws, "main.p", marked, "SetData");
    assert_eq!(
        fill(answer.list(), METHOD, "SetData").2.as_deref(),
        Some(FILL)
    );
    let result = ask_fill(&mut ws, "main.p", cursor, "ata", 2);
    assert_eq!(
        result,
        json!({"snippet": "(${1:{mparams.i\\}}, ${2:pcDoc})$0", "parameterHints": true}),
    );
}

#[test]
fn a_constructor_with_a_parameter_include_gets_one_placeholder_for_it() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    let marked = "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no = NEW app.Ga|";
    let (cursor, answer) = until(&mut ws, "main.p", marked, "app.Gate");
    assert_eq!(
        fill(answer.list(), CLASS, "app.Gate").2.as_deref(),
        Some(FILL)
    );
    let result = ask_fill(&mut ws, "main.p", cursor, "te", 2);
    assert_eq!(
        result,
        json!({"snippet": "(${1:{mparams.i\\}}, ${2:pcName})$0", "parameterHints": true}),
    );
}

#[test]
fn a_method_that_overloads_an_inherited_one_is_filled_from_all_the_overloads() {
    let mut ws = classes(Case::Upper).start_with_options(capabilities(), options("fill"));
    // `Greet(INPUT piTimes)` here and the two `Greet` of `app.Calc`: one
    // declaration in the unit must not read as the only one.
    let child = "CLASS Child INHERITS app.Calc:\n    METHOD PUBLIC VOID Greet(INPUT piTimes AS INTEGER):\n    END METHOD.\n    METHOD PUBLIC VOID Probe():\n        THIS-OBJECT:Gre|\n    END METHOD.\nEND CLASS.\n";
    let (cursor, answer) = until(&mut ws, "Child.cls", child, "Greet");
    let (text, _, command) = fill(answer.list(), METHOD, "Greet");
    assert_eq!(text, "Greet");
    assert_eq!(command.as_deref(), Some(FILL));
    let result = ask_fill(&mut ws, "Child.cls", cursor, "et", 2);
    assert_eq!(result, json!({"snippet": "($0)", "parameterHints": true}));
}

#[test]
fn an_edit_of_a_method_never_gives_the_old_parameters() {
    let mut ws = Files::config_n(Case::Upper).start_with_options(capabilities(), options("fill"));
    let marked = own("THIS-OBJECT:Do|");
    let answer = ws.complete("Own.cls", &marked);
    assert_fill(
        answer.list(),
        METHOD,
        "DoWork",
        "DoWork(${1:piCount}, OUTPUT ${2:pcName}, INPUT-OUTPUT ${3:plOk})$0",
        Some(HINTS),
    );
    // Rename the first parameter: the base the next request reads may be the
    // old one.
    ws.change("Own.cls", 2, (1, 36), (1, 43), "piNumber");
    let (_, cursor) = completion::split_cursor(&marked);
    let answer = ws.complete_at("Own.cls", cursor, None);
    let (got, _, command) = fill(answer.list(), METHOD, "DoWork");
    assert!(
        got == "DoWork(${1:piNumber}, OUTPUT ${2:pcName}, INPUT-OUTPUT ${3:plOk})$0"
            || (got == "DoWork" && command.as_deref() == Some(FILL)),
        "the old parameters must not be written: {got} {command:?}"
    );
}
