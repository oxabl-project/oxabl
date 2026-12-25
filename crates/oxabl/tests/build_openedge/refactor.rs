//! What extract and inline variable assume of a real AVM
//! (`docs/design/refactorings.md`): a program with a value in its statement and
//! the program with that value in a variable print the same.

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, compile_workspace};
use crate::setup;

/// One value, and the statement `xResult = <around>.` that reads it.
#[derive(Clone, Copy)]
struct Row {
    name: &'static str,
    /// Definitions that the value needs.
    define: &'static str,
    /// Statements that set them.
    set: &'static str,
    /// The expression that moves.
    value: &'static str,
    /// The type of the variable that holds the value.
    held: &'static str,
    /// The type of `xResult`.
    result: &'static str,
    /// The value of the statement, with `@` for the expression that moves.
    around: &'static str,
}

const ROW: Row = Row {
    name: "",
    define: "",
    set: "",
    value: "",
    held: "INTEGER",
    result: "INTEGER",
    around: "@",
};

const ELEMENT: Row = Row {
    name: "element outside the array",
    define: "DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\nDEFINE VARIABLE i AS INTEGER NO-UNDO INITIAL 4.\n",
    value: "n[i]",
    ..ROW
};

/// A value of each kind of error.
const RAISING: [Row; 10] = [
    ELEMENT,
    Row {
        name: "MODULO with 0",
        define: "DEFINE VARIABLE z AS INTEGER NO-UNDO.\n",
        value: "7 MODULO z",
        held: "INT64",
        result: "INT64",
        ..ROW
    },
    Row {
        name: "MODULO with a negative number",
        define: "DEFINE VARIABLE z AS INTEGER NO-UNDO INITIAL -2.\n",
        value: "7 MODULO z",
        held: "INT64",
        result: "INT64",
        ..ROW
    },
    Row {
        name: "failed conversion",
        define: "DEFINE VARIABLE s AS CHARACTER NO-UNDO INITIAL \"x\".\n",
        value: "INTEGER(s)",
        ..ROW
    },
    Row {
        name: "ENTRY out of range",
        define: "DEFINE VARIABLE s AS CHARACTER NO-UNDO INITIAL \"a\".\n",
        value: "ENTRY(3, s)",
        held: "CHARACTER",
        result: "CHARACTER",
        ..ROW
    },
    Row {
        name: "field with no record",
        define: "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\n",
        set: "FIND FIRST tt NO-ERROR.\n",
        value: "tt.k",
        ..ROW
    },
    Row {
        name: "INT64 overflow",
        define: "DEFINE VARIABLE big AS INT64 NO-UNDO INITIAL 9000000000000000000.\n",
        value: "big + big",
        held: "INT64",
        result: "INT64",
        ..ROW
    },
    Row {
        name: "DECIMAL too large",
        define: "DEFINE VARIABLE d AS DECIMAL NO-UNDO INITIAL 100000000000000.0.\n",
        value: "d * d * d * d",
        held: "DECIMAL",
        result: "DECIMAL",
        ..ROW
    },
    Row {
        name: "CHARACTER too long",
        define: "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n",
        set: "c = FILL(\"x\", 20000).\n",
        value: "c + c",
        held: "CHARACTER",
        result: "CHARACTER",
        ..ROW
    },
    Row {
        name: "date out of range",
        define: "DEFINE VARIABLE dt AS DATE NO-UNDO.\nDEFINE VARIABLE big AS INT64 NO-UNDO INITIAL 9223372036854775807.\n",
        set: "dt = DATE(12, 31, 9999).\n",
        value: "dt - big",
        held: "DATE",
        result: "DATE",
        ..ROW
    },
];

/// Values that raise nothing.
const PRINTED: [Row; 13] = [
    Row {
        name: "INTEGER sum wider than INTEGER",
        define: "DEFINE VARIABLE a AS INTEGER NO-UNDO INITIAL 2000000000.\n",
        value: "a + a",
        held: "INT64",
        result: "INT64",
        ..ROW
    },
    Row {
        name: "INTEGER product",
        define: "DEFINE VARIABLE a AS INTEGER NO-UNDO INITIAL 2147483647.\n",
        value: "a * a",
        held: "INT64",
        result: "INT64",
        ..ROW
    },
    Row {
        name: "INT64 argument of a function",
        define: "DEFINE VARIABLE a AS INTEGER NO-UNDO INITIAL 4.\nFUNCTION f RETURNS INTEGER (INPUT p AS INTEGER):\n    RETURN p.\nEND FUNCTION.\n",
        value: "a + 1",
        held: "INT64",
        around: "f(@)",
        ..ROW
    },
    Row {
        name: "STRING of an INTEGER sum",
        define: "DEFINE VARIABLE a AS INTEGER NO-UNDO INITIAL 1234567.\n",
        value: "a + 1",
        held: "INT64",
        result: "CHARACTER",
        around: "STRING(@)",
        ..ROW
    },
    Row {
        name: "small DECIMAL product",
        define: "DEFINE VARIABLE a AS DECIMAL NO-UNDO INITIAL 0.000001.\n",
        value: "a * a",
        held: "DECIMAL",
        result: "LOGICAL",
        around: "@ > 0",
        ..ROW
    },
    Row {
        name: "DECIMAL product in a product",
        define: "DEFINE VARIABLE a AS DECIMAL NO-UNDO INITIAL 1.2345678901.\nDEFINE VARIABLE b AS DECIMAL NO-UNDO INITIAL 9.8765432109.\nDEFINE VARIABLE c AS DECIMAL NO-UNDO INITIAL 1234567.891.\n",
        value: "a * b",
        held: "DECIMAL",
        result: "DECIMAL",
        around: "@ * c",
        ..ROW
    },
    Row {
        name: "quotient in a product",
        value: "1 / 3",
        held: "DECIMAL",
        result: "DECIMAL",
        around: "@ * 3",
        ..ROW
    },
    Row {
        name: "STRING of a quotient",
        value: "1 / 3",
        held: "DECIMAL",
        result: "CHARACTER",
        around: "STRING(@)",
        ..ROW
    },
    Row {
        name: "literal with 11 places compared",
        value: "1.00000000001",
        held: "DECIMAL",
        result: "LOGICAL",
        around: "@ = 1",
        ..ROW
    },
    Row {
        name: "STRING of a literal with 11 places",
        value: "1.00000000001",
        held: "DECIMAL",
        result: "CHARACTER",
        around: "STRING(@)",
        ..ROW
    },
    Row {
        name: "message and no error: handle attribute",
        value: "THIS-PROCEDURE:NUM-FIELDS",
        ..ROW
    },
    Row {
        name: "message and no error: DYNAMIC-FUNCTION",
        value: "DYNAMIC-FUNCTION(\"missing\")",
        held: "CHARACTER",
        result: "CHARACTER",
        ..ROW
    },
    Row {
        name: "message and no error: SQRT",
        value: "SQRT(-1)",
        held: "DECIMAL",
        result: "DECIMAL",
        ..ROW
    },
];

/// The block around the statements `{body}`.
const CONTEXTS: [(&str, &str); 16] = [
    ("main block", "{body}"),
    ("DO", "DO:\n{body}END.\n"),
    ("counting DO", "DO j = 1 TO 2:\n{body}END.\n"),
    ("REPEAT", "REPEAT j = 1 TO 2:\n{body}END.\n"),
    (
        "FOR EACH",
        "CREATE ttRow.\nCREATE ttRow.\nFOR EACH ttRow:\n{body}END.\n",
    ),
    ("DO TRANSACTION", "DO TRANSACTION:\n{body}END.\n"),
    ("UNDO, LEAVE", "DO ON ERROR UNDO, LEAVE:\n{body}END.\n"),
    (
        "UNDO, NEXT",
        "DO j = 1 TO 2 ON ERROR UNDO, NEXT:\n{body}END.\n",
    ),
    ("UNDO, RETRY", "DO ON ERROR UNDO, RETRY:\n{body}END.\n"),
    ("procedure", "RUN p.\nPROCEDURE p:\n{body}END PROCEDURE.\n"),
    (
        "procedure run with NO-ERROR",
        "RUN p NO-ERROR.\nPROCEDURE p:\n{body}END PROCEDURE.\n",
    ),
    (
        "function",
        "FUNCTION g RETURNS LOGICAL ():\n{body}RETURN TRUE.\nEND FUNCTION.\nflag = g().\n",
    ),
    (
        "function called with NO-ERROR",
        "FUNCTION g RETURNS LOGICAL ():\n{body}RETURN TRUE.\nEND FUNCTION.\nflag = g() NO-ERROR.\n",
    ),
    (
        "trigger",
        "ON CLOSE OF THIS-PROCEDURE DO:\n{body}END.\nAPPLY \"CLOSE\" TO THIS-PROCEDURE.\n",
    ),
    (
        "CATCH",
        "RUN p.\nPROCEDURE p:\n    DO ON ERROR UNDO, THROW:\n        UNDO, THROW NEW Progress.Lang.AppError(\"x\", 1).\n    END.\n    CATCH e AS Progress.Lang.Error:\n{body}    END CATCH.\nEND PROCEDURE.\n",
    ),
    (
        "FINALLY",
        "RUN p.\nPROCEDURE p:\n    FINALLY:\n{body}    END FINALLY.\nEND PROCEDURE.\n",
    ),
];

/// Each other statement that a value can move out of: its name, what it needs,
/// its text with `@` for the value, and whether the block goes on after it. What
/// the caller of a `RETURN` does is not a claim of the design.
const STATEMENTS: [(&str, &str, &str, Option<bool>); 6] = [
    (
        "IF",
        "",
        "IF @ = 1 THEN PUT UNFORMATTED \"SAYS then\" SKIP.\nELSE PUT UNFORMATTED \"SAYS else\" SKIP.\n",
        Some(false),
    ),
    (
        "CASE",
        "",
        "CASE @:\n    WHEN 1 THEN PUT UNFORMATTED \"SAYS when\" SKIP.\n    OTHERWISE PUT UNFORMATTED \"SAYS otherwise\" SKIP.\nEND CASE.\n",
        Some(false),
    ),
    ("ASSIGN", "", "ASSIGN xResult = @.\n", Some(false)),
    (
        "argument of RUN",
        "PROCEDURE q:\n    DEFINE INPUT PARAMETER p AS INTEGER NO-UNDO.\n    PUT UNFORMATTED \"SAYS q \" p SKIP.\nEND PROCEDURE.\n",
        "RUN q (INPUT @).\n",
        Some(false),
    ),
    ("RETURN of a function", "", "RETURN @.\n", None),
    ("RETURN of a procedure", "", "RETURN STRING(@).\n", None),
];

/// Where the two `RETURN` statements are.
const RETURNING: [(&str, &str); 2] = [
    (
        "RETURN of a function",
        "FUNCTION g RETURNS INTEGER ():\n{body}END FUNCTION.\nxResult = g().\nPUT UNFORMATTED \"SAYS got \" xResult SKIP.\n",
    ),
    (
        "RETURN of a procedure",
        "PROCEDURE p:\n{body}END PROCEDURE.\nRUN p.\nPUT UNFORMATTED \"SAYS got \" RETURN-VALUE SKIP.\n",
    ),
];

/// `q` prints what it got, so the output shows a call that ran with `?`.
const Q: &str = "FUNCTION q RETURNS INTEGER (INPUT p AS INTEGER):\n    PUT UNFORMATTED \"SAYS q \" p SKIP.\n    RETURN p.\nEND FUNCTION.\n";

/// An error in the argument of a `FUNCTION`: the block goes on, so oxabl moves
/// no value that can raise out of such an argument or into it.
const IN_A_FUNCTION: [&str; 7] = [
    "q(n[i]).\n",
    "xResult = q(n[i]).\n",
    "xResult = q(n[i]) + 1.\n",
    "xResult = q(q(n[i])).\n",
    "IF q(n[i]) = 1 THEN PUT UNFORMATTED \"SAYS then\" SKIP.\nELSE PUT UNFORMATTED \"SAYS else\" SKIP.\n",
    "CASE q(n[i]):\n    WHEN 1 THEN PUT UNFORMATTED \"SAYS when\" SKIP.\n    OTHERWISE PUT UNFORMATTED \"SAYS otherwise\" SKIP.\nEND CASE.\n",
    "xResult = n[q(n[i])].\n",
];

/// Where the whole call `q(n[i])`, or a condition with it, moves out: the text
/// with `@` for it, what moves and the type of the variable.
const WHOLE_CALL: [(&str, &str, &str); 5] = [
    ("xResult = @.\n", "q(n[i])", "INTEGER"),
    ("xResult = @ + 1.\n", "q(n[i])", "INTEGER"),
    (
        "IF @ = 1 THEN PUT UNFORMATTED \"SAYS then\" SKIP.\nELSE PUT UNFORMATTED \"SAYS else\" SKIP.\n",
        "q(n[i])",
        "INTEGER",
    ),
    (
        "IF @ THEN PUT UNFORMATTED \"SAYS then\" SKIP.\nELSE PUT UNFORMATTED \"SAYS else\" SKIP.\n",
        "q(n[i]) = 1",
        "LOGICAL",
    ),
    (
        "CASE @:\n    WHEN 1 THEN PUT UNFORMATTED \"SAYS when\" SKIP.\n    OTHERWISE PUT UNFORMATTED \"SAYS otherwise\" SKIP.\nEND CASE.\n",
        "q(n[i])",
        "INTEGER",
    ),
];

/// A class with a method and a property to give an argument to.
const TAKER: &str = "CLASS Taker:\nDEFINE PUBLIC PROPERTY Kept AS INTEGER NO-UNDO GET. SET.\nMETHOD PUBLIC INTEGER m(INPUT v AS INTEGER):\nRETURN v.\nEND METHOD.\nEND CLASS.\n";

/// What the statements of `LEAVING` need.
const TAKING: &str = "DEFINE VARIABLE t AS Taker NO-UNDO.\nDEFINE VARIABLE made AS Progress.Lang.AppError NO-UNDO.\nDEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE TEMP-TABLE ttRow NO-UNDO FIELD k AS INTEGER.\nPROCEDURE p:\n    DEFINE INPUT PARAMETER v AS INTEGER NO-UNDO.\n    PUT UNFORMATTED \"SAYS p \" v SKIP.\nEND PROCEDURE.\nt = NEW Taker().\nh = BUFFER ttRow:HANDLE.\n";

/// An error in an argument that does leave the block.
const LEAVING: [&str; 8] = [
    "t:m(n[i]).\n",
    "xResult = t:m(n[i]).\n",
    "NEW Taker():m(n[i]).\n",
    "made = NEW Progress.Lang.AppError(\"x\", n[i]).\n",
    "RUN p (INPUT n[i]).\n",
    "h:FIND-FIRST(\"WHERE ttRow.k = \" + STRING(n[i])).\n",
    "xResult = LENGTH(STRING(n[i])).\n",
    "t:Kept = n[i].\n",
];

const DIRECTIVES: [&str; 2] = [
    "BLOCK-LEVEL ON ERROR UNDO, THROW.\n",
    "ROUTINE-LEVEL ON ERROR UNDO, THROW.\n",
];

/// The statements of the direct form, then of the split form.
fn forms(row: Row) -> [String; 2] {
    let direct = row.around.replace('@', row.value);
    let split = row.around.replace('@', "xValue");
    [
        format!("xResult = {direct}.\n"),
        format!("xValue = {}.\nxResult = {split}.\n", row.value),
    ]
}

fn body(statements: &str) -> String {
    format!(
        "PUT UNFORMATTED \"SAYS in\" SKIP.\n{statements}PUT UNFORMATTED \"SAYS after \" xResult SKIP.\n"
    )
}

fn definitions(row: Row) -> String {
    format!(
        "{}DEFINE VARIABLE xValue AS {} NO-UNDO.\nDEFINE VARIABLE xResult AS {} NO-UNDO.\n",
        row.define, row.held, row.result
    )
}

fn program(row: Row, directive: &str, context: &str, statements: &str) -> String {
    format!(
        "{directive}{}DEFINE VARIABLE j AS INTEGER NO-UNDO.\nDEFINE VARIABLE flag AS LOGICAL NO-UNDO.\nDEFINE TEMP-TABLE ttRow NO-UNDO FIELD k AS INTEGER.\n{}{}PUT UNFORMATTED \"SAYS end\" SKIP.\nQUIT.\n",
        definitions(row),
        row.set,
        context.replace("{body}", &body(statements)),
    )
}

fn ran(said: &[String]) -> bool {
    said.iter().any(|said| said == "in")
}

/// A program that has `define` before the statements, in the main block.
fn element_program(define: &str, context: &str, statements: &str) -> String {
    format!(
        "{}{define}{}PUT UNFORMATTED \"SAYS end\" SKIP.\nQUIT.\n",
        definitions(ELEMENT),
        context.replace("{body}", &body(statements)),
    )
}

struct Avm {
    target: Target,
    workspace: Compile,
    failures: Vec<String>,
}

impl Avm {
    fn new() -> Avm {
        let target = setup();
        let workspace = compile_workspace(&target);
        Avm {
            target,
            workspace,
            failures: Vec::new(),
        }
    }

    /// The `SAYS` texts that `source` printed.
    fn said(&self, source: &str) -> Vec<String> {
        let printed = self.workspace.run_program(&self.target, source);
        let said: Vec<String> = printed
            .lines()
            .filter_map(|line| line.split_once("SAYS "))
            .map(|(_, said)| said.to_string())
            .collect();
        if !said.iter().any(|said| said == "in") {
            eprintln!("EVIDENCE the program did not run:\n{source}\n{printed}");
        }
        said
    }

    /// Compares what the two programs print. `goes_on` says whether the
    /// statement after the value runs, where the design says so.
    fn compare(&mut self, name: &str, programs: [String; 2], goes_on: Option<bool>) {
        let [direct, split] = programs.map(|source| self.said(&source));
        eprintln!("EVIDENCE {name}: {direct:?} {split:?}");
        let after = direct.iter().any(|said| said.starts_with("after"));
        if !ran(&direct) || !ran(&split) {
            self.failures.push(format!(
                "{name}: a program did not run: direct {direct:?}, split {split:?}"
            ));
        } else if goes_on.is_some_and(|goes_on| goes_on != after) || direct != split {
            self.failures
                .push(format!("{name}: direct {direct:?}, split {split:?}"));
        }
    }

    /// The block goes on after the statement of `source`.
    fn goes_on(&mut self, name: &str, source: &str) {
        let said = self.said(source);
        eprintln!("EVIDENCE {name}: {said:?}");
        if !ran(&said) {
            self.failures
                .push(format!("{name}: the program did not run: {said:?}"));
        } else if !said.iter().any(|said| said.starts_with("after")) {
            self.failures
                .push(format!("{name}: the block did not go on: {said:?}"));
        }
    }

    fn compare_row(&mut self, row: Row, directive: &str, context: (&str, &str), goes_on: bool) {
        let name = format!("{directive}{}, {}", row.name, context.0);
        let programs = forms(row).map(|form| program(row, directive, context.1, &form));
        self.compare(&name, programs, Some(goes_on));
    }

    /// The comparison for a statement that is not `xResult = <value>.`, with an
    /// element outside its array as the value.
    fn compare_statement(&mut self, statement: (&str, &str, &str, Option<bool>)) {
        let (name, define, text, goes_on) = statement;
        let context = RETURNING
            .iter()
            .find(|(of, _)| *of == name)
            .map_or("{body}", |(_, context)| *context);
        let split = format!(
            "xValue = {}.\n{}",
            ELEMENT.value,
            text.replace('@', "xValue")
        );
        let programs = [text.replace('@', ELEMENT.value), split]
            .map(|statements| element_program(define, context, &statements));
        self.compare(name, programs, goes_on);
    }

    /// A method of the own class by its bare name, with an element outside its
    /// array as the argument.
    fn compare_own_method(&mut self) {
        let main = "DEFINE VARIABLE holder AS Own NO-UNDO.\nholder = NEW Own().\nholder:act() NO-ERROR.\nPUT UNFORMATTED \"SAYS end\" SKIP.\nQUIT.\n";
        let said = ["m(n[i]).\n", "xValue = n[i].\nm(xValue).\n"].map(|statements| {
            let class = format!(
                "CLASS Own:\n{}METHOD PUBLIC INTEGER m(INPUT v AS INTEGER):\nRETURN v.\nEND METHOD.\nMETHOD PUBLIC VOID act():\n{}END METHOD.\nEND CLASS.\n",
                definitions(ELEMENT),
                body(statements)
            );
            self.workspace.write("Own.cls", &class);
            self.said(main)
        });
        let [direct, split] = said;
        eprintln!("EVIDENCE own method: {direct:?} {split:?}");
        let after = direct.iter().any(|said| said.starts_with("after"));
        if !ran(&direct) || !ran(&split) || after || direct != split {
            self.failures
                .push(format!("own method: direct {direct:?}, split {split:?}"));
        }
    }

    /// The same comparison in a method of a class.
    fn compare_in_a_method(&mut self, row: Row) {
        let main = "DEFINE VARIABLE holder AS Holder NO-UNDO.\nholder = NEW Holder().\nholder:act() NO-ERROR.\nPUT UNFORMATTED \"SAYS end\" SKIP.\nQUIT.\n";
        let said = forms(row).map(|form| {
            let class = format!(
                "CLASS Holder:\n{}METHOD PUBLIC VOID act():\n{}{}END METHOD.\nEND CLASS.\n",
                definitions(row),
                row.set,
                body(&form)
            );
            self.workspace.write("Holder.cls", &class);
            self.said(main)
        });
        let [direct, split] = said;
        eprintln!("EVIDENCE {}, method: {direct:?} {split:?}", row.name);
        let after = direct.iter().any(|said| said.starts_with("after"));
        if !ran(&direct) || !ran(&split) {
            self.failures.push(format!(
                "{}, method: a program did not run: direct {direct:?}, split {split:?}",
                row.name
            ));
        } else if after || direct != split {
            self.failures.push(format!(
                "{}, method: direct {direct:?}, split {split:?}",
                row.name
            ));
        }
    }
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_value_that_raises_leaves_the_block_in_both_forms() {
    let mut avm = Avm::new();
    for row in RAISING {
        avm.compare_row(row, "", CONTEXTS[0], false);
    }
    for context in &CONTEXTS[1..] {
        avm.compare_row(ELEMENT, "", *context, false);
    }
    for directive in DIRECTIVES {
        for context in [CONTEXTS[1], CONTEXTS[9]] {
            avm.compare_row(ELEMENT, directive, context, false);
        }
    }
    avm.compare_in_a_method(ELEMENT);
    for statement in STATEMENTS {
        avm.compare_statement(statement);
    }
    assert!(avm.failures.is_empty(), "{}", avm.failures.join("\n"));
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn an_error_in_the_argument_of_a_function_does_not_leave_the_block() {
    let mut avm = Avm::new();
    for statement in IN_A_FUNCTION {
        for context in [CONTEXTS[0], CONTEXTS[1]] {
            let name = format!("{statement}{}", context.0);
            avm.goes_on(&name, &element_program(Q, context.1, statement));
        }
    }
    for (statement, value, held) in WHOLE_CALL {
        let direct = statement.replace('@', value);
        let split = format!("xMoved = {value}.\n{}", statement.replace('@', "xMoved"));
        let define = format!("{Q}DEFINE VARIABLE xMoved AS {held} NO-UNDO.\n");
        let programs =
            [direct, split].map(|statements| element_program(&define, "{body}", &statements));
        avm.compare(statement, programs, Some(true));
    }
    assert!(avm.failures.is_empty(), "{}", avm.failures.join("\n"));
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn an_error_in_another_argument_leaves_the_block() {
    let mut avm = Avm::new();
    avm.workspace.write("Taker.cls", TAKER);
    for statement in LEAVING {
        let split = format!(
            "xValue = {}.\n{}",
            ELEMENT.value,
            statement.replace(ELEMENT.value, "xValue")
        );
        let programs = [statement.to_string(), split]
            .map(|statements| element_program(TAKING, "{body}", &statements));
        avm.compare(statement, programs, Some(false));
    }
    avm.compare_own_method();
    assert!(avm.failures.is_empty(), "{}", avm.failures.join("\n"));
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_value_prints_the_same_in_both_forms() {
    let mut avm = Avm::new();
    for row in PRINTED {
        avm.compare_row(row, "", CONTEXTS[0], true);
    }
    assert!(avm.failures.is_empty(), "{}", avm.failures.join("\n"));
}
