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
        define: "DEFINE VARIABLE dt AS DATE NO-UNDO.\n",
        set: "dt = DATE(12, 31, 9999).\n",
        value: "dt + 100000000",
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
        "DEFINE BUTTON act LABEL \"act\".\nON CHOOSE OF act DO:\n{body}END.\nAPPLY \"CHOOSE\" TO act.\n",
    ),
    (
        "CATCH",
        "DO:\n    UNDO, THROW NEW Progress.Lang.AppError(\"x\", 1).\n    CATCH e AS Progress.Lang.Error:\n{body}    END CATCH.\nEND.\n",
    ),
    (
        "FINALLY",
        "DO:\n    FINALLY:\n{body}    END FINALLY.\nEND.\n",
    ),
];

/// Each other statement that a value can move out of: its name, what it needs,
/// its text with `@` for the value, and whether the block goes on after it. What
/// the caller of a `RETURN` does is not a claim of the design.
const STATEMENTS: [(&str, &str, &str, Option<bool>); 7] = [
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
    (
        "argument of a call statement",
        "FUNCTION q RETURNS LOGICAL (INPUT p AS INTEGER):\n    PUT UNFORMATTED \"SAYS q \" p SKIP.\n    RETURN TRUE.\nEND FUNCTION.\n",
        "q(@).\n",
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
        printed
            .lines()
            .filter_map(|line| line.split_once("SAYS "))
            .map(|(_, said)| said.to_string())
            .collect()
    }

    /// Compares what the two programs print. `goes_on` says whether the
    /// statement after the value runs, where the design says so.
    fn compare(&mut self, name: &str, programs: [String; 2], goes_on: Option<bool>) {
        let [direct, split] = programs.map(|source| self.said(&source));
        eprintln!("EVIDENCE {name}: {direct:?} {split:?}");
        let ran = direct.iter().any(|said| said == "in");
        let after = direct.iter().any(|said| said.starts_with("after"));
        if !ran || goes_on.is_some_and(|goes_on| goes_on != after) || direct != split {
            self.failures
                .push(format!("{name}: direct {direct:?}, split {split:?}"));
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
        let programs = [text.replace('@', ELEMENT.value), split].map(|statements| {
            let body = body(&statements);
            format!(
                "{}{define}{}PUT UNFORMATTED \"SAYS end\" SKIP.\nQUIT.\n",
                definitions(ELEMENT),
                context.replace("{body}", &body),
            )
        });
        self.compare(name, programs, goes_on);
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
        let ran = direct.iter().any(|said| said == "in");
        let after = direct.iter().any(|said| said.starts_with("after"));
        if !ran || after || direct != split {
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
fn a_value_prints_the_same_in_both_forms() {
    let mut avm = Avm::new();
    for row in PRINTED {
        avm.compare_row(row, "", CONTEXTS[0], true);
    }
    assert!(avm.failures.is_empty(), "{}", avm.failures.join("\n"));
}
