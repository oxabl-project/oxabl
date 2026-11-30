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
