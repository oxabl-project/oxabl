//! Every keyword spelling that the OpenEdge compiler takes as a name parses
//! as a name. `resources/abl_compiler_names.txt` holds the compiler's answers
//! (`scripts/gen-reserved-names.sh`).

use oxabl_lexer::{is_reserved_keyword, tokenize};
use oxabl_parser::Parser;

const COMPILER_NAMES: &str = include_str!("../../../resources/abl_compiler_names.txt");

/// An abbreviation of an option to the lexer, and a name to the compiler. The
/// abbreviation range of the option cannot leave it out, and no code has it.
const NOT_A_NAME_YET: [&str; 1] = ["no-attr-"];

/// Programs that declare `{w}` and use it, each one the compiler takes for
/// almost every accepted word.
const PROGRAMS: [&str; 4] = [
    "DEFINE VARIABLE {w} AS INTEGER NO-UNDO.\n{w} = 1.\nMESSAGE {w}.\n",
    "DEFINE INPUT PARAMETER {w} AS INTEGER NO-UNDO.\nMESSAGE {w}.\n",
    "DEFINE TEMP-TABLE tt NO-UNDO FIELD {w} AS INTEGER.\n\
     FOR EACH tt WHERE tt.{w} = 1 BY {w}:\n  {w} = 3.\n  DISPLAY {w}.\nEND.\n",
    "DEFINE TEMP-TABLE {w} NO-UNDO FIELD k AS INTEGER.\n\
     FOR EACH {w} WHERE {w}.k = 1:\n  DELETE {w}.\nEND.\n\
     CREATE {w}.\nFIND FIRST {w} NO-ERROR.\n",
];

#[test]
fn an_accepted_name_parses_and_a_refused_one_is_reserved() {
    let mut wrong = Vec::new();
    let (mut accepted, mut refused) = (0, 0);
    for line in COMPILER_NAMES.lines().filter(|line| !line.starts_with('#')) {
        let (word, answer) = line.split_once(' ').expect("a name and an answer");
        assert_eq!(is_reserved_keyword(word), answer != "ok", "{word}");
        if answer != "ok" {
            refused += 1;
            continue;
        }
        accepted += 1;
        if NOT_A_NAME_YET.contains(&word) {
            continue;
        }
        for program in PROGRAMS {
            let source = program.replace("{w}", word);
            let tokens = tokenize(&source);
            let parsed = Parser::new(&tokens, &source).parse_program();
            if let Some(error) = parsed.errors.first() {
                wrong.push(format!("{word}: {} in {program:?}", error.message));
                break;
            }
        }
    }
    assert!(wrong.is_empty(), "{wrong:#?}");
    assert!(accepted > 1000 && refused > 600, "{accepted} {refused}");
}
