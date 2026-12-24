//! Every keyword spelling that the OpenEdge compiler takes as a name parses
//! as a name. `resources/abl_compiler_names.txt` holds the compiler's answers
//! for a variable name (`scripts/gen-reserved-names.sh`), and
//! `resources/abl_compiler_class_names.txt` its refusals of a class name.

use std::collections::{BTreeSet, HashMap};

use oxabl_ast::{DataType, ExpressionKind, ParameterType, StatementKind, TypeSource};
use oxabl_lexer::{is_reserved_keyword, tokenize};
use oxabl_parser::{Parser, Program};

const COMPILER_NAMES: &str = include_str!("../../../resources/abl_compiler_names.txt");
const COMPILER_CLASS_NAMES: &str = include_str!("../../../resources/abl_compiler_class_names.txt");
/// The source of the lexer's keyword table, so that a new keyword is tested.
const KEYWORD_TABLE: &str = include_str!("../../oxabl_lexer/src/kind.rs");

/// The places of a class name, with the program that the compiler was given.
const CLASS_FORMS: [(&str, &str); 10] = [
    ("cls", "CLASS {w}:\nEND CLASS.\n"),
    ("pkg", "CLASS kwp.{w}:\nEND CLASS.\n"),
    ("as", "DEFINE VARIABLE x AS {w} NO-UNDO.\n"),
    ("ac", "DEFINE VARIABLE y AS CLASS {w} NO-UNDO.\n"),
    (
        "nw",
        "DEFINE VARIABLE z AS Progress.Lang.Object NO-UNDO.\nz = NEW {w}().\n",
    ),
    (
        "fr",
        "FUNCTION f RETURNS {w} (INPUT q AS {w}):\n  RETURN q.\nEND FUNCTION.\n",
    ),
    (
        "us",
        "USING kwp.*.\nDEFINE VARIABLE x AS {w} NO-UNDO.\nx = NEW {w}().\n",
    ),
    (
        "ux",
        "USING kwp.{w}.\nDEFINE VARIABLE x AS {w} NO-UNDO.\nx = NEW {w}().\n",
    ),
    ("pr", "DEFINE INPUT PARAMETER p AS {w} NO-UNDO.\n"),
    (
        "ca",
        "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\nMESSAGE CAST(o, {w}).\n",
    ),
];

/// The refusals that oxabl reports while it parses. The others need types or
/// resolution: a primitive type assigned a `NEW` object (223), a `BLOB` or
/// `CLOB` variable or return (11409, 13007) and a class called `Progress`,
/// which a `USING` can resolve (15670).
const PARSE_REFUSALS: [u32; 4] = [247, 5638, 13037, 13848];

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

fn keywords() -> BTreeSet<&'static str> {
    let keywords: BTreeSet<&str> = KEYWORD_TABLE
        .split("(b\"")
        .skip(1)
        .filter_map(|rest| rest.split_once("\", Kind::"))
        .map(|(word, _)| word)
        // The table also holds the preprocessor directives.
        .filter(|word| word.starts_with(|c: char| c.is_ascii_lowercase()))
        .collect();
    assert!(keywords.len() >= 887, "{}", keywords.len());
    keywords
}

/// The other places that declare the name of a class, an interface or an enum.
const DECLARATIONS: [&str; 4] = [
    "CLASS {w}:\n  CONSTRUCTOR PUBLIC {w}():\n  END CONSTRUCTOR.\n  \
     DESTRUCTOR PUBLIC {w}():\n  END DESTRUCTOR.\nEND CLASS.\n",
    "INTERFACE {w}:\nEND INTERFACE.\n",
    "ENUM {w}:\n  DEFINE ENUM a.\nEND ENUM.\n",
    "ENUM shop.{w}:\n  DEFINE ENUM a.\nEND ENUM.\n",
];

#[test]
fn a_class_declares_itself_with_any_keyword_that_names_it() {
    let refused: BTreeSet<&str> = COMPILER_CLASS_NAMES
        .lines()
        .filter_map(|line| line.strip_prefix("cls "))
        .filter_map(|rest| rest.split_once(' '))
        .map(|(_, word)| word)
        .collect();
    let mut wrong = Vec::new();
    for word in keywords().difference(&refused) {
        for program in DECLARATIONS {
            let source = program.replace("{w}", word);
            let tokens = tokenize(&source);
            let parsed = Parser::new(&tokens, &source).parse_program();
            if let Some(error) = parsed.errors.first() {
                wrong.push(format!("{word}: {} in {program:?}", error.message));
                break;
            }
        }
    }
    assert!(wrong.is_empty(), "{}: {wrong:#?}", wrong.len());
}

#[test]
fn a_keyword_names_a_class_where_the_compiler_takes_it() {
    let mut keywords = keywords();
    let mut refused = HashMap::new();
    for line in COMPILER_CLASS_NAMES
        .lines()
        .filter(|line| !line.starts_with('#'))
    {
        let mut fields = line.split(' ');
        let form = fields.next().expect("a form");
        let number: u32 = fields.next().expect("a number").parse().expect("a number");
        let word = fields.next().expect("a keyword");
        assert!(keywords.contains(word), "{word} is no keyword");
        refused.insert((form, word), number);
    }
    // A primitive type: `NEW` of that name is another thing than the type.
    let primitives: BTreeSet<&str> = refused
        .iter()
        .filter(|&(&(form, _), &number)| form == "us" && matches!(number, 223 | 11409))
        .map(|(&(_, word), _)| word)
        .collect();
    keywords.extend(["zebra", "zeb-ra"]);

    let mut wrong = Vec::new();
    for &word in &keywords {
        for (form, program) in CLASS_FORMS {
            let source = program.replace("{w}", word);
            let tokens = tokenize(&source);
            let parsed = Parser::new(&tokens, &source).parse_program();
            let error = parsed.errors.first().map(|error| error.message.as_str());
            match refused.get(&(form, word)) {
                Some(number) if PARSE_REFUSALS.contains(number) => {
                    if error.is_none() {
                        wrong.push(format!("{word} {form}: no error for {number}"));
                    }
                }
                _ => match error {
                    Some(error) => wrong.push(format!("{word} {form}: {error}")),
                    None => {
                        let primitive = primitives.contains(word);
                        let names = class_names(&parsed);
                        let named = names.iter().any(|name| name.eq_ignore_ascii_case(word));
                        if !primitive && !named {
                            wrong.push(format!("{word} {form}: read as {names:?}"));
                        }
                    }
                },
            }
        }
    }
    assert!(wrong.is_empty(), "{}: {wrong:#?}", wrong.len());
}

/// The class names that `program` reads, without `kwp.`. The programs of
/// [`CLASS_FORMS`] hold their types in these places.
fn class_names(program: &Program) -> Vec<String> {
    let pools = &program.pools;
    let mut names = Vec::new();
    let mut statements: Vec<_> = program.top_level().collect();
    while let Some(statement) = statements.pop() {
        match &statement.kind {
            StatementKind::Class { name, .. } => names.push(pools.ident(*name).to_owned()),
            StatementKind::VariableDeclaration {
                type_source: TypeSource::Explicit(DataType::Class(name)),
                ..
            }
            | StatementKind::DefineParameter {
                param_type:
                    ParameterType::Variable {
                        type_source: TypeSource::Explicit(DataType::Class(name)),
                        ..
                    },
                ..
            } => names.push(name.clone()),
            StatementKind::Function {
                return_type, body, ..
            } => {
                if let DataType::Class(name) = return_type {
                    names.push(name.clone());
                }
                statements.extend(pools.stmt_iter(*body));
            }
            StatementKind::Assignment { value, .. } => {
                if let ExpressionKind::New { class_name, .. } = &pools.expr(*value).kind {
                    names.push(pools.name(*class_name).to_owned());
                }
            }
            StatementKind::Message { items, .. } => {
                for item in pools.exprs(*items) {
                    let ExpressionKind::FunctionCall { arguments, .. } = &pools.expr(*item).kind
                    else {
                        continue;
                    };
                    let operand = pools.exprs(*arguments).get(1).map(|id| pools.expr(*id));
                    if let Some(ExpressionKind::Identifier(name)) = operand.map(|e| &e.kind) {
                        names.push(pools.ident(*name).to_owned());
                    }
                }
            }
            _ => {}
        }
    }
    names
        .into_iter()
        .map(|name| name.strip_prefix("kwp.").unwrap_or(&name).to_owned())
        .collect()
}
