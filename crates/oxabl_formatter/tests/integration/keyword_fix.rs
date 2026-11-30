//! The keyword fixes (`try_keyword_fix`): the edits behind the source actions
//! and `oxabl fix`. Every fixture is synthetic.

use oxabl_formatter::{
    KeywordFixBail, KeywordFixFailure, KeywordFixRequest, KeywordFixes, apply_edits,
    try_keyword_fix,
};
use oxabl_style::{KeywordCase, StyleGuide};

const CASE: KeywordFixes = KeywordFixes {
    case: true,
    abbreviations: false,
};
const EXPAND: KeywordFixes = KeywordFixes {
    case: false,
    abbreviations: true,
};
const BOTH: KeywordFixes = KeywordFixes {
    case: true,
    abbreviations: true,
};

fn style(case: KeywordCase) -> StyleGuide {
    let mut style = StyleGuide::default_base();
    style.keyword_case = case;
    style
}

fn run(
    source: &str,
    case: KeywordCase,
    fixes: KeywordFixes,
    selection: Option<&[std::ops::Range<usize>]>,
) -> Result<Vec<oxabl_formatter::RangeEdit>, KeywordFixFailure> {
    try_keyword_fix(source, &style(case), KeywordFixRequest { fixes, selection })
}

/// `source` after the fixes, or a panic with the refusal.
#[track_caller]
fn fix(source: &str, case: KeywordCase, fixes: KeywordFixes) -> String {
    let edits =
        run(source, case, fixes, None).unwrap_or_else(|refusal| panic!("refused: {refusal}"));
    let fixed = apply_edits(source, &edits);
    // A fixed file has nothing left to fix: the second run is empty.
    let again = run(&fixed, case, fixes, None).unwrap();
    assert!(again.is_empty(), "not idempotent: {again:?}");
    fixed
}

const MIXED: &str = "\
def var n as int no-undo.
{inc.i &kind=def}
n = 1. /* def var in a comment */
message \"def var in a string\" view-as alert-box.
&SCOPED-DEFINE body def var x as int.
&IF DEFINED(opt) &THEN
def var y as int no-undo.
&ENDIF
if n eq 1 then n = 2.
";

#[test]
fn case_writes_keywords_only() {
    let expected = "\
DEF VAR n AS INT NO-UNDO.
{inc.i &kind=def}
n = 1. /* def var in a comment */
MESSAGE \"def var in a string\" VIEW-AS alert-box.
&SCOPED-DEFINE body def var x as int.
&IF DEFINED(opt) &THEN
DEF VAR y AS INT NO-UNDO.
&ENDIF
IF n EQ 1 THEN n = 2.
";
    assert_eq!(fix(MIXED, KeywordCase::Uppercase, CASE), expected);
}

#[test]
fn case_writes_lowercase_too() {
    let source = "\
DEF VAR Total AS INT NO-UNDO.
IF Total EQ 1 THEN MESSAGE \"Keep THIS\" VIEW-AS ALERT-BOX.
{Inc.I &Kind=DEF}
&SCOPED-DEFINE Body DEF VAR X AS INT.
";
    assert_eq!(
        fix(source, KeywordCase::Lowercase, CASE),
        "\
def var Total as int no-undo.
if Total eq 1 then message \"Keep THIS\" view-as ALERT-BOX.
{Inc.I &Kind=DEF}
&SCOPED-DEFINE Body DEF VAR X AS INT.
"
    );
}

#[test]
fn case_does_nothing_under_preserve() {
    let edits = run(MIXED, KeywordCase::Preserve, CASE, None).unwrap();
    assert!(edits.is_empty());
}

#[test]
fn expansion_keeps_the_case_of_each_word_under_preserve() {
    assert_eq!(
        fix(
            "def var a as int.\nDEF VAR b AS INT.\nDef Var c As Int.\n",
            KeywordCase::Preserve,
            EXPAND
        ),
        "define variable a as integer.\nDEFINE VARIABLE b AS INTEGER.\nDefine Variable c As Integer.\n"
    );
}

#[test]
fn expansion_takes_the_style_case_and_leaves_other_words() {
    assert_eq!(
        fix(
            "def var a as char no-undo.\n",
            KeywordCase::Uppercase,
            EXPAND
        ),
        "DEFINE VARIABLE a as CHARACTER no-undo.\n"
    );
    assert_eq!(
        fix(
            "DEF VAR a AS CHAR NO-UNDO.\n",
            KeywordCase::Lowercase,
            EXPAND
        ),
        "define variable a AS character NO-UNDO.\n"
    );
    assert_eq!(
        fix("def var a as char no-undo.\n", KeywordCase::Uppercase, BOTH),
        "DEFINE VARIABLE a AS CHARACTER NO-UNDO.\n"
    );
}

/// A word that abbreviates a keyword and also names something stays as written.
#[test]
fn an_abbreviation_that_names_something_is_not_expanded() {
    let source = "\
def var term as char no-undo.
def var n as int no-undo.
def temp-table tt no-undo field init as int.
term = \"x\".
n = int(term).
find first tt no-error.
if avail tt then n = tt.init.
";
    assert_eq!(
        fix(source, KeywordCase::Preserve, EXPAND),
        "\
define variable term as character no-undo.
define variable n as integer no-undo.
define temp-table tt no-undo field init as integer.
term = \"x\".
n = int(term).
find first tt no-error.
if avail tt then n = tt.init.
"
    );
}

/// The parser reads some statements, and the tail of others, without modelling
/// them. A word there may be anything, so it stays.
#[test]
fn an_abbreviation_in_text_the_parser_skipped_is_left_alone() {
    let source = "\
def var n as char no-undo.
def frame f1 n with center.
disp n with fram f1 title \"a\".
";
    assert_eq!(
        fix(source, KeywordCase::Preserve, EXPAND),
        "\
define variable n as character no-undo.
define frame f1 n with center.
display n with frame f1 title \"a\".
"
    );
}

#[test]
fn a_function_named_like_a_type_is_not_expanded() {
    let source = "def var x as dec no-undo.\nx = log(10) + dec(x).\n";
    assert_eq!(
        fix(source, KeywordCase::Preserve, EXPAND),
        "define variable x as decimal no-undo.\nx = log(10) + dec(x).\n"
    );
    // A function is a keyword, so a letter case reaches it.
    assert_eq!(
        fix(source, KeywordCase::Uppercase, CASE),
        "DEF VAR x AS DEC NO-UNDO.\nx = LOG(10) + DEC(x).\n"
    );
}

/// A word that touches a macro reference is part of a longer word.
#[test]
fn a_word_next_to_a_macro_reference_is_left_alone() {
    let source = "\
def var a{&sfx} as int no-undo.
def{&sfx} var b as int no-undo.
def var c as int no-undo. {&x}def var d as int.
";
    assert_eq!(
        fix(source, KeywordCase::Preserve, EXPAND),
        "\
define variable a{&sfx} as integer no-undo.
def{&sfx} variable b as integer no-undo.
define variable c as integer no-undo. {&x}def variable d as integer.
"
    );
}

#[test]
fn a_selection_limits_the_edits_to_the_keywords_it_touches() {
    let source = "def var a as int.\ndef var b as int.\ndef var c as int.\n";
    let second = 18..35;
    let edits = run(
        source,
        KeywordCase::Uppercase,
        BOTH,
        Some(std::slice::from_ref(&second)),
    )
    .unwrap();
    assert_eq!(
        apply_edits(source, &edits),
        "def var a as int.\nDEFINE VARIABLE b AS INTEGER.\ndef var c as int.\n"
    );
    // A range that ends in the middle of a word touches the word.
    let partial = 0..2;
    let edits = run(
        source,
        KeywordCase::Uppercase,
        CASE,
        Some(std::slice::from_ref(&partial)),
    )
    .unwrap();
    assert_eq!(
        apply_edits(source, &edits),
        "DEF var a as int.\ndef var b as int.\ndef var c as int.\n"
    );
}

#[test]
fn a_file_that_does_not_parse_is_refused() {
    let refusal = run("def var a as .\nDO:\n", KeywordCase::Uppercase, BOTH, None).unwrap_err();
    assert_eq!(
        refusal,
        KeywordFixFailure::Bail(KeywordFixBail::ParseErrors)
    );
    assert!(!refusal.is_defect());
}

/// The fix writes a keyword as the formatter does, so a file that the fix has
/// recased is a file the formatter's recasing leaves alone.
#[test]
fn the_fix_agrees_with_the_formatter_on_what_a_keyword_is() {
    let source =
        "def var n as int no-undo.\nif n eq 1 then n = 2.\nmessage \"keep\" view-as alert-box.\n";
    let style = style(KeywordCase::Uppercase);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert_eq!(
        oxabl_formatter::format(source, &program, &style).unwrap(),
        fix(source, KeywordCase::Uppercase, CASE)
    );
}

/// Both fixes under the upper case style, for the cases of a file name or a class.
#[track_caller]
fn fix_all(source: &str) -> String {
    fix(source, KeywordCase::Uppercase, BOTH)
}

/// The compiler finds a file by its spelling, so no word of an unquoted file name
/// changes: `run src/init.p` must not run `src/INITIAL.p`.
#[test]
fn no_word_of_an_unquoted_file_name_is_respelled() {
    let sources = [
        "run src/init.p.\n",
        "run lib/init.p persistent set h.\n",
        "run app/var/load.p.\n",
        "run sys/disp.r.\n",
        "run proc/term.p on server h.\n",
        "run util/def.p.\n",
        "run input/load.p (input \"x\").\n",
        "run init.p.\n",
        "input from data/input.txt.\n",
        "input from input.txt.\n",
        "output to report/output.txt.\n",
        "output to output.txt.\n",
        "input from d:\\data\\input.txt.\n",
        "input through ls def/x.\n",
        "input-output through lib/init.sh.\n",
        "compile util/def.p save.\n",
        "os-copy a/disp.txt b.txt.\n",
        "run ../init/def.p.\n",
        "run ./var.p.\n",
    ];
    for source in sources {
        let fixed = fix_all(source);
        let operand = source
            .split_whitespace()
            .find(|word| {
                word.contains('/')
                    || word.contains('\\')
                    || word.trim_end_matches('.').contains('.')
            })
            .unwrap()
            .trim_end_matches('.');
        assert!(fixed.contains(operand), "`{source}` became `{fixed}`");
        // The keywords around the name are still fixed.
        assert_ne!(fixed, source, "`{source}` was not fixed at all");
    }
}

/// A period between two names is not a file name: a keyword after `b.` is still
/// a keyword, as the formatter has always read it.
#[test]
fn a_dotted_field_is_not_a_file_name() {
    assert_eq!(
        fix_all("if b.class eq \"x\" then message \"y\".\n"),
        "IF b.CLASS EQ \"x\" THEN MESSAGE \"y\".\n"
    );
}

const USING_ACME: &str = "using acme.* from propath.\n";

/// A class is found by its file name. The compiler reads `AS Variable` and
/// `NEW Log()` as classes, and `AS VARIABLE` as the keyword.
#[test]
fn class_names_keep_their_spelling() {
    let cases = [
        ("o = cast(p, Variable).", "o = CAST(p, Variable)."),
        (
            "if type-of(o, Session) then x = 1.",
            "IF TYPE-OF(o, Session) THEN x = 1.",
        ),
        ("o = cast(p, acme.Format).", "o = CAST(p, acme.Format)."),
        ("o = Format:Instance.", "o = Format:Instance."),
        ("o = new Log().", "o = NEW Log()."),
        ("o = new acme.Log().", "o = NEW acme.Log()."),
        (
            "def var a as Log no-undo.",
            "DEFINE VARIABLE a AS Log NO-UNDO.",
        ),
        (
            "def var b as Int no-undo.",
            "DEFINE VARIABLE b AS Int NO-UNDO.",
        ),
        (
            "def var c as Char no-undo.",
            "DEFINE VARIABLE c AS Char NO-UNDO.",
        ),
        (
            "def var d as class Dec no-undo.",
            "DEFINE VARIABLE d AS CLASS Dec NO-UNDO.",
        ),
    ];
    for (line, expected) in cases {
        let source = format!("{USING_ACME}{line}\n");
        let fixed = fix_all(&source);
        assert_eq!(fixed, format!("USING acme.* FROM PROPATH.\n{expected}\n"));
    }
}

/// A built-in type stays a keyword in its keyword spellings, with a `USING`.
#[test]
fn a_built_in_type_is_still_expanded_in_its_keyword_spellings() {
    let source = format!(
        "{USING_ACME}def var a as int no-undo.\ndef var b as INT no-undo.\ndef var c as Integer no-undo.\ndef var d as log no-undo.\n"
    );
    assert_eq!(
        fix_all(&source),
        "USING acme.* FROM PROPATH.\nDEFINE VARIABLE a AS INTEGER NO-UNDO.\nDEFINE VARIABLE b AS INTEGER NO-UNDO.\nDEFINE VARIABLE c AS INTEGER NO-UNDO.\nDEFINE VARIABLE d AS LOGICAL NO-UNDO.\n"
    );
}

/// An include can bring a `USING`, so a type written as a class stays.
#[test]
fn an_include_may_bring_a_using() {
    assert_eq!(
        fix_all("{uses.i}\ndef var a as Int no-undo.\n"),
        "{uses.i}\nDEFINE VARIABLE a AS Int NO-UNDO.\n"
    );
}

/// A member after `:` is recased, and an expansion never reaches it.
#[test]
fn a_member_is_recased_and_never_expanded() {
    assert_eq!(
        fix("o:init().\nh:term = 1.\n", KeywordCase::Uppercase, BOTH),
        "o:INIT().\nh:TERM = 1.\n"
    );
    assert_eq!(
        fix("o:init().\nh:term = 1.\n", KeywordCase::Preserve, EXPAND),
        "o:init().\nh:term = 1.\n"
    );
}

/// The parser reads a field list without naming the fields of an include. An
/// abbreviation that is a legal name stays in every such position, so a change of
/// the parser that models one more form goes red here.
#[test]
fn an_abbreviation_in_a_field_list_stays_a_name() {
    let forms = [
        "update {w}.",
        "set {w}.",
        "prompt-for {w}.",
        "export {w}.",
        "import {w}.",
        "put {w}.",
        "apply \"entry\" to {w}.",
        "define frame f {w}.",
        "for each tt by {w}: end.",
        "display {w}.",
        "enable {w}.",
        "disable {w}.",
        "message {w}.",
    ];
    for word in ["init", "int", "dec", "char", "log", "var", "comp"] {
        for form in forms {
            let statement = form.replace("{w}", word);
            let source = format!("{{defs.i}}\n{statement}\n");
            let edits = run(&source, KeywordCase::Preserve, EXPAND, None)
                .unwrap_or_else(|refusal| panic!("`{statement}` refused: {refusal}"));
            let fixed = apply_edits(&source, &edits);
            assert!(
                fixed.contains(&format!(" {word}.")) || fixed.contains(&format!(" {word}:")),
                "`{statement}` became `{fixed}`"
            );
        }
    }
}
