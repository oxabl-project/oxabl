//! What an argument of a method or constructor call does to its variable, through `oxabl check`:
//! the mode that the call states, else the mode of the declaration that the call reaches. See
//! `docs/design/class-members.md`, "What a call does to its arguments".
//!
//! `LINT0005` (`block-var-used-outside`) says "never assigned there" for a variable that a block
//! defines and writes and that the code after the block only reads. It shows whether an argument
//! counts as a write. `LINT0006` shows that a variable written only by a call is not a dead store.

use crate::common::builtin_classes_ws::{CONFIG, Workspace, check};

const MODES: &str = "\
CLASS app.Modes:
    CONSTRUCTOR PUBLIC Modes():
    END CONSTRUCTOR.
    CONSTRUCTOR PUBLIC Modes(OUTPUT piMade AS INTEGER):
        piMade = 1.
    END CONSTRUCTOR.
    METHOD PUBLIC VOID Give(OUTPUT piOut AS INTEGER):
        piOut = 1.
    END METHOD.
    METHOD PUBLIC VOID Both(INPUT-OUTPUT piBoth AS INTEGER):
        piBoth = piBoth + 1.
    END METHOD.
    METHOD PUBLIC VOID Take(INPUT piIn AS INTEGER):
        MESSAGE piIn.
    END METHOD.
    METHOD PUBLIC VOID Pick(INPUT pcIn AS CHARACTER):
        MESSAGE pcIn.
    END METHOD.
    METHOD PUBLIC VOID Pick(OUTPUT piPicked AS INTEGER):
        piPicked = 1.
    END METHOD.
END CLASS.
";

/// Each name in `names` is a variable that a block of its own defines and writes.
fn block_variables(names: &[(&str, &str)]) -> String {
    names
        .iter()
        .map(|(name, ty)| {
            format!(
                "IF SESSION:BATCH-MODE THEN DO:\n    DEFINE VARIABLE {name} AS {ty} NO-UNDO.\n    {name} = {name}.\nEND.\n"
            )
        })
        .collect()
}

/// A program that reads each of `names` after the calls, which are the only other use.
fn program(declarations: &str, names: &[(&str, &str)], calls: &str) -> String {
    let reads: String = names
        .iter()
        .map(|(name, _)| format!("MESSAGE {name}.\n"))
        .collect();
    format!("{declarations}{}{calls}{reads}", block_variables(names))
}

/// The variables that `code` names in `file`, sorted.
fn named(ws: &Workspace, file: &str, code: &str) -> Vec<String> {
    let mut names: Vec<String> = check(ws, file)
        .findings(code)
        .into_iter()
        .map(|(_, _, span)| span)
        .collect();
    names.sort();
    names
}

fn workspace() -> Workspace {
    let ws = Workspace::new(Some(CONFIG));
    ws.write("app/Modes.cls", MODES);
    ws
}

const DECLARATIONS: &str = "\
DEFINE VARIABLE oModes AS app.Modes NO-UNDO.
DEFINE VARIABLE oOther AS app.Modes NO-UNDO.
DEFINE VARIABLE oStream AS Progress.IO.InputStream NO-UNDO.
DEFINE VARIABLE oError AS Progress.Lang.AppError NO-UNDO.
DEFINE VARIABLE hQuery AS HANDLE NO-UNDO.
FUNCTION f RETURNS LOGICAL (OUTPUT piFun AS INTEGER):
    piFun = 1.
    RETURN TRUE.
END FUNCTION.
oModes = NEW app.Modes().
";

#[test]
fn a_stated_output_or_input_output_argument_is_a_write() {
    let ws = workspace();
    let names = [
        ("iGiven", "INTEGER"),
        ("iBoth", "INTEGER"),
        ("iMade", "INTEGER"),
        ("iFun", "INTEGER"),
        ("iDynamic", "INTEGER"),
        ("cStream", "CHARACTER"),
        ("iControl", "INTEGER"),
    ];
    let calls = "\
oModes:Give(OUTPUT iGiven).
oModes:Both(INPUT-OUTPUT iBoth).
oOther = NEW app.Modes(OUTPUT iMade).
f(OUTPUT iFun).
DYNAMIC-FUNCTION(\"f\", OUTPUT iDynamic).
oStream:Read(\"name\", OUTPUT cStream).
oModes:Take(INPUT iControl).
";
    ws.write("stated.p", &program(DECLARATIONS, &names, calls));
    assert_eq!(named(&ws, "stated.p", "LINT0005"), ["iControl"]);
}

#[test]
fn an_argument_with_no_stated_mode_takes_the_declared_one() {
    let ws = workspace();
    let names = [
        ("iGiven", "INTEGER"),
        ("iBoth", "INTEGER"),
        ("iTaken", "INTEGER"),
        ("cInput", "CHARACTER"),
        ("cStream", "CHARACTER"),
        ("iMessage", "INTEGER"),
        // A system method takes no `OUTPUT` argument (compiler error 12898), and a dynamic
        // call passes an argument as `INPUT` when the call states no mode.
        ("cQuery", "CHARACTER"),
        ("cWait", "CHARACTER"),
        ("iDynamic", "INTEGER"),
    ];
    let calls = "\
oModes:Give(iGiven).
oModes:Both(iBoth).
oModes:Take(iTaken).
oStream:Read(cInput, cStream).
MESSAGE oError:GetMessage(iMessage).
hQuery:QUERY-PREPARE(cQuery).
SESSION:SET-WAIT-STATE(cWait).
DYNAMIC-FUNCTION(\"f\", iDynamic).
";
    ws.write("declared.p", &program(DECLARATIONS, &names, calls));
    assert_eq!(
        named(&ws, "declared.p", "LINT0005"),
        [
            "cInput", "cQuery", "cWait", "iDynamic", "iMessage", "iTaken"
        ]
    );
}

#[test]
fn an_argument_whose_mode_is_not_sure_gets_no_finding() {
    let ws = workspace();
    let names = [
        // Overloads that differ in the mode.
        ("iMixed", "INTEGER"),
        // A class whose superclass no file declares.
        ("iUnseen", "INTEGER"),
        // Constructors of a workspace class have no recorded modes.
        ("iBuilt", "INTEGER"),
        ("iControl", "INTEGER"),
    ];
    let declarations =
        format!("{DECLARATIONS}DEFINE VARIABLE oOrphan AS app.OrphanError NO-UNDO.\n");
    let calls = "\
oModes:Pick(iMixed).
oOrphan:Anything(iUnseen).
oOther = NEW app.Modes(iBuilt).
oModes:Take(iControl).
";
    ws.write("unsure.p", &program(&declarations, &names, calls));
    assert_eq!(named(&ws, "unsure.p", "LINT0005"), ["iControl"]);
}

#[test]
fn a_call_inside_a_class_follows_the_same_rule() {
    let ws = workspace();
    let names = [
        ("iOwn", "INTEGER"),
        ("iSuper", "INTEGER"),
        ("iThis", "INTEGER"),
        ("iTaken", "INTEGER"),
        ("iInherited", "INTEGER"),
    ];
    let calls = "\
Give(iOwn).
SUPER:Give(iSuper).
THIS-OBJECT:Give(iThis).
Take(iTaken).
Unseen(iInherited).
";
    let body = program("", &names, calls);
    ws.write(
        "app/User.cls",
        &format!(
            "CLASS app.User INHERITS app.Modes:\n\
             METHOD PUBLIC VOID Run():\n{body}END METHOD.\nEND CLASS.\n"
        ),
    );
    assert_eq!(named(&ws, "app/User.cls", "LINT0005"), ["iTaken"]);
}

#[test]
fn a_variable_that_only_a_call_writes_is_not_a_dead_store() {
    let ws = workspace();
    ws.write(
        "dead.p",
        &format!(
            "{DECLARATIONS}\
             DEFINE VARIABLE iOutput AS INTEGER NO-UNDO.\n\
             DEFINE VARIABLE iDeclared AS INTEGER NO-UNDO.\n\
             DEFINE VARIABLE iElement AS INTEGER NO-UNDO EXTENT 2.\n\
             DEFINE VARIABLE iControl AS INTEGER NO-UNDO.\n\
             iControl = 1.\n\
             oModes:Give(OUTPUT iOutput).\n\
             oModes:Give(iDeclared).\n\
             oModes:Give(OUTPUT iElement[1]).\n"
        ),
    );
    assert_eq!(named(&ws, "dead.p", "LINT0006"), ["iControl"]);
}

#[test]
fn a_constructor_that_writes_back_clears_what_was_known_about_the_variable() {
    let ws = Workspace::new(Some(&format!(
        "{CONFIG}[workspace.lint]\nenable = [\"strict.nulls\"]\n"
    )));
    ws.write("app/Modes.cls", MODES);
    ws.write(
        "nulls.p",
        "DEFINE VARIABLE iMade AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE iControl AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE oModes AS app.Modes NO-UNDO.\n\
         iMade = ?.\n\
         iControl = ?.\n\
         oModes = NEW app.Modes(OUTPUT iMade).\n\
         MESSAGE iMade + 1.\n\
         MESSAGE iControl + 1.\n\
         MESSAGE oModes.\n",
    );
    assert_eq!(named(&ws, "nulls.p", "NL002"), ["iControl"]);
}
