//! The operators and functions of the condition evaluator, one table of
//! conditions and their values for each family. All inputs are synthetic.

use std::cmp::Ordering;

use oxabl_workspace::PreprocessorConfig;

use super::*;

fn eval(condition: &str) -> Evaluation {
    let vars = PreprocVarTable::new();
    let config = PreprocessorConfig {
        proversion: Some("12.8".to_string()),
        ..PreprocessorConfig::default()
    };
    evaluate(
        condition,
        &Environment {
            vars: &vars,
            config: &config,
            known: None,
        },
    )
}

/// The value of a condition that the evaluator decides with no guess.
fn exact(condition: &str) -> bool {
    let evaluation = eval(condition);
    assert!(
        evaluation.gaps.is_empty(),
        "{condition}: {:?}",
        evaluation.gaps
    );
    evaluation.value
}

/// Whether the evaluator guessed at part of the condition.
fn guesses(condition: &str) -> bool {
    !eval(condition).gaps.is_empty()
}

/// The six comparison operators, each in its symbol and its keyword spelling,
/// and whether each one holds for an ordering of the left side to the right.
type Operator = (&'static str, &'static str, fn(Ordering) -> bool);
const OPERATORS: [Operator; 6] = [
    ("=", "EQ", |o| o == Ordering::Equal),
    ("<>", "NE", |o| o != Ordering::Equal),
    ("<", "LT", |o| o == Ordering::Less),
    (">", "GT", |o| o == Ordering::Greater),
    ("<=", "LE", |o| o != Ordering::Greater),
    (">=", "GE", |o| o != Ordering::Less),
];

fn check_pairs(pairs: &[(&str, &str, Ordering)]) {
    for (left, right, ordering) in pairs {
        for (symbol, keyword, holds) in OPERATORS {
            for operator in [symbol, keyword] {
                let condition = format!("{left} {operator} {right}");
                assert_eq!(exact(&condition), holds(*ordering), "{condition}");
            }
        }
    }
}

#[test]
fn integers_compare_as_numbers() {
    check_pairs(&[
        ("9", "10", Ordering::Less),
        ("10", "9", Ordering::Greater),
        ("10", "10", Ordering::Equal),
        ("-3", "2", Ordering::Less),
        ("2", "-3", Ordering::Greater),
        ("-3", "-3", Ordering::Equal),
    ]);
}

#[test]
fn decimals_compare_as_numbers() {
    check_pairs(&[
        ("9.5", "10.5", Ordering::Less),
        ("10.5", "9.5", Ordering::Greater),
        ("10.5", "10.5", Ordering::Equal),
        ("10.50", "10.5", Ordering::Equal),
        ("9", "10.5", Ordering::Less),
        ("10.5", "9", Ordering::Greater),
        ("10.0", "10", Ordering::Equal),
        ("-1.5", "1.5", Ordering::Less),
        ("1.5", "-1.5", Ordering::Greater),
        ("-1.5", "-1.5", Ordering::Equal),
        ("0.0", "-0.0", Ordering::Equal),
    ]);
}

#[test]
fn strings_compare_as_text_without_case_and_trailing_blanks() {
    check_pairs(&[
        ("\"apple\"", "\"banana\"", Ordering::Less),
        ("\"banana\"", "\"apple\"", Ordering::Greater),
        ("\"apple\"", "\"apple\"", Ordering::Equal),
        ("\"APPLE\"", "\"apple\"", Ordering::Equal),
        ("\"9\"", "\"10\"", Ordering::Greater),
    ]);
}

#[test]
fn trailing_blanks_do_not_matter_to_equality_and_make_an_order_a_guess() {
    assert!(exact("\"a \" = \"a\""));
    assert!(exact("\"a\" = \"a  \""));
    assert!(!exact("\"a \" <> \"a\""));
    assert!(guesses("\"a \" < \"a\""));
    assert!(guesses("\"a\" >= \"a \""));
}

#[test]
fn operators_need_no_blanks_around_them() {
    assert!(exact("9<10"));
    assert!(exact("9<=10"));
    assert!(exact("10>9"));
    assert!(exact("10>=10"));
    assert!(exact("9<>10"));
    assert!(exact("9=9"));
    assert!(!exact("9<>9"));
    assert!(!exact("10<9"));
    assert!(!exact("9>=10"));
}

#[test]
fn unary_minus_and_arithmetic() {
    assert!(exact("-5 < 0"));
    assert!(exact("- 5 = -5"));
    assert!(exact("-(5) = -5"));
    assert!(exact("3 - 5 = -2"));
    assert!(exact("3 -5 = -2"));
    assert!(exact("2 + 3 = 5"));
    assert!(exact("2 * 3 = 6"));
    assert!(exact("7 MODULO 3 = 1"));
    assert!(exact("8 MODULO 4 = 0"));
    assert!(exact("- - 5 = 5"));
    assert!(exact("2 + 3 * 4 = 14"));
    assert!(exact("(2 + 3) * 4 = 20"));
    assert!(exact("\"a\" + \"b\" = \"ab\""));
}

#[test]
fn arithmetic_the_evaluator_does_not_decide_is_a_guess() {
    assert!(guesses("7 MODULO 0 = 0"));
    assert!(guesses("7 / 2 = 3"));
    assert!(guesses("2.5 * 2 = 5"));
}

#[test]
fn a_condition_of_one_value_is_that_value_as_a_truth() {
    assert!(exact("TRUE"));
    assert!(exact("1"));
    assert!(!exact("0"));
    assert!(exact("-1"));
    assert!(exact("1.5"));
    assert!(!exact("0.0"));
    assert!(!exact("0.00"));
    assert!(exact("0.1"));
    assert!(!exact("?"));
    assert!(!exact(""));
    assert!(exact("\"yes\""));
    assert!(exact("\"TRUE\""));
    assert!(!exact("\"no\""));
    assert!(!exact("\"false\""));
    assert!(!exact("NOT 1"));
    assert!(exact("NOT 0"));
    assert!(exact("NOT 0.0"));
    assert!(!exact("NOT 0.5"));
    assert!(exact("NOT \"no\""));
}

#[test]
fn a_string_used_as_a_logical_is_a_guess() {
    assert!(guesses("\"maybe\""));
    assert!(eval("\"maybe\"").value);
    assert!(!eval("\"\"").value);
}

#[test]
fn maximum_and_minimum_pick_among_two_or_more_values() {
    assert!(exact("MAXIMUM(1, 2) = 2"));
    assert!(exact("MAXIMUM(2, 1, 3) = 3"));
    assert!(exact("MINIMUM(2, 1) = 1"));
    assert!(exact("MINIMUM(3, 1, 2) = 1"));
    assert!(exact("MAXIMUM(\"a\", \"B\") = \"b\""));
    assert!(exact("MINIMUM(\"a\", \"B\") = \"a\""));
    assert!(guesses("MAXIMUM(5) = 5"));
    assert!(guesses("MINIMUM(5) = 5"));
    assert!(guesses("MAXIMUM(1, \"a\") = 1"));
}

#[test]
fn substring_takes_a_start_from_one_and_a_length_from_zero() {
    assert!(exact("SUBSTRING(\"abc\", 1) = \"abc\""));
    assert!(exact("SUBSTRING(\"abc\", 2) = \"bc\""));
    assert!(exact("SUBSTRING(\"abc\", 2, 1) = \"b\""));
    assert!(exact("SUBSTRING(\"abc\", 1, 0) = \"\""));
    assert!(exact("SUBSTR(\"abc\", 3, 5) = \"c\""));
    assert!(guesses("SUBSTRING(\"abc\", 0) = \"abc\""));
    assert!(guesses("SUBSTRING(\"abc\", -1) = \"abc\""));
    assert!(guesses("SUBSTRING(\"abc\", 1, -1) = \"\""));
    assert!(guesses("SUBSTRING(\"abc\") = \"\""));
}

#[test]
fn entry_takes_a_position_from_one_and_at_most_three_arguments() {
    assert!(exact("ENTRY(1, \"a,b,c\") = \"a\""));
    assert!(exact("ENTRY(3, \"a,b,c\") = \"c\""));
    assert!(exact("ENTRY(2, \"a;b;c\", \";\") = \"b\""));
    assert!(guesses("ENTRY(0, \"a,b,c\") = \"a\""));
    assert!(guesses("ENTRY(-1, \"a,b,c\") = \"a\""));
    assert!(guesses("ENTRY(4, \"a,b,c\") = \"a\""));
    assert!(guesses("ENTRY(1, \"a,b,c\", \",\", 4) = \"a\""));
}

#[test]
fn lookup_and_num_entries_take_at_most_three_and_two_arguments() {
    assert!(exact("LOOKUP(\"b\", \"a,b,c\") = 2"));
    assert!(exact("LOOKUP(\"B\", \"a,b,c\") = 2"));
    assert!(exact("LOOKUP(\"z\", \"a,b,c\") = 0"));
    assert!(exact("LOOKUP(\"b\", \"a;b;c\", \";\") = 2"));
    assert!(guesses("LOOKUP(\"b\", \"a;b;c\", \";\", 1) = 2"));
    assert!(exact("NUM-ENTRIES(\"a,b,c\") = 3"));
    assert!(exact("NUM-ENTRIES(\"\") = 0"));
    assert!(exact("NUM-ENTRIES(\"a;b\", \";\") = 2"));
    assert!(guesses("NUM-ENTRIES(\"a;b\", \";\", 1) = 2"));
}

#[test]
fn index_finds_the_first_or_the_last_place() {
    assert!(exact("INDEX(\"abcabc\", \"c\") = 3"));
    assert!(exact("R-INDEX(\"abcabc\", \"c\") = 6"));
    assert!(exact("INDEX(\"abc\", \"z\") = 0"));
    assert!(exact("INDEX(\"ABC\", \"b\") = 2"));
    assert!(guesses("INDEX(\"abc\", \"\") = 0"));
}

#[test]
fn the_text_functions() {
    assert!(exact("LENGTH(\"abc\") = 3"));
    assert!(exact("TRIM(\"  a \") = \"a\""));
    assert!(exact("LEFT-TRIM(\"  a \") = \"a \""));
    assert!(exact("RIGHT-TRIM(\"  a \") = \"  a\""));
    assert!(exact("LC(\"AbC\") = \"abc\""));
    assert!(exact("ABSOLUTE(-4) = 4"));
    assert!(exact("INTEGER(\"12\") = 12"));
    assert!(exact("STRING(12) = \"12\""));
    assert!(exact("STRING(TRUE) = \"yes\""));
    assert!(exact("LOGICAL(\"yes\")"));
    assert!(!exact("LOGICAL(\"no\")"));
}

#[test]
fn begins_and_matches_compare_text() {
    assert!(exact("\"abcdef\" BEGINS \"abc\""));
    assert!(!exact("\"abcdef\" BEGINS \"bcd\""));
    assert!(exact("\"ABCDEF\" BEGINS \"abc\""));
    assert!(exact("\"abcdef\" MATCHES \"abc*\""));
    assert!(exact("\"abcdef\" MATCHES \"*def\""));
    assert!(exact("\"abcdef\" MATCHES \"a*f\""));
    assert!(exact("\"abcdef\" MATCHES \"a.cdef\""));
    assert!(exact("\"abcdef\" MATCHES \"*\""));
    assert!(!exact("\"abcdef\" MATCHES \"abc\""));
    assert!(!exact("\"abcdef\" MATCHES \"*x*\""));
    assert!(exact("\"abcdef\" MATCHES \"*cd*\""));
    assert!(exact("\"abcdef\" MATCHES \"**f\""));
}

#[test]
fn a_number_and_a_text_of_digits_compare_as_numbers_in_the_loose_guess() {
    // The AVM rejects the comparison. The guess reads both sides as numbers, so
    // `01` and `1` are equal, though they are unequal as text.
    for (condition, value) in [
        ("\"01\" = 1", true),
        ("\"01\" <> 1", false),
        ("1 = \"01\"", true),
        ("1 <> \"01\"", false),
    ] {
        let evaluation = eval(condition);
        assert_eq!(evaluation.value, value, "{condition}");
        assert!(!evaluation.gaps.is_empty(), "{condition} is a guess");
    }
}

#[test]
fn a_pattern_may_end_in_stars_and_a_match_may_backtrack_far() {
    assert!(exact("\"\" MATCHES \"*\""));
    assert!(exact("\"\" MATCHES \"***\""));
    assert!(exact("\"a\" MATCHES \"a**\""));
    assert!(!exact("\"a\" MATCHES \"a**b\""));
    assert!(!exact("\"\" MATCHES \"a*\""));
    // An empty pattern matches only an empty text, and its first round is
    // within the bound.
    assert!(!exact("\"a\" MATCHES \"\""));
    assert!(exact("\"\" MATCHES \"\""));
    // Each star backtracks over the whole text before the match fails.
    let text = "a".repeat(200);
    let pattern = format!("{}b", "*a".repeat(20));
    assert!(!exact(&format!("\"{text}\" MATCHES \"{pattern}\"")));
    let pattern = format!("{}a", "*a".repeat(20));
    assert!(exact(&format!("\"{text}\" MATCHES \"{pattern}\"")));
    // With one star, each start of the match after it reads the whole tail of
    // the pattern before it fails: about one round for each pair of positions.
    let text = "a".repeat(300);
    let pattern = format!("*{}b", "a".repeat(30));
    assert!(!exact(&format!("\"{text}\" MATCHES \"{pattern}\"")));
}

#[test]
fn a_comment_ends_a_condition_or_a_part_of_it() {
    assert!(exact("1 = 1 // the rest is a comment = 2"));
    assert!(exact("1 /* inside */ = 1"));
    assert!(exact("1 = /* nested /* deeper */ still */ 1"));
    assert!(exact("1 = 1 /* open"));
}

#[test]
fn a_period_that_ends_a_word_ends_the_condition() {
    assert!(exact("NOT FALSE ."));
    assert!(exact("1.5 > 1"));
    assert!(exact("1 = 1 ."));
}

#[test]
fn a_string_literal_ignores_a_trailing_attribute() {
    assert!(exact("\"x\":U = \"x\""));
    assert!(exact("'x':U = 'x'"));
    assert!(exact("\"x\":L = \"x\""));
}

#[test]
fn an_unterminated_string_is_a_syntax_error() {
    assert!(guesses("\"abc = 1"));
    assert!(guesses("'abc"));
}

#[test]
fn a_decimal_needs_digits_on_both_sides_of_its_point() {
    assert!(exact("1.5 = 1.5"));
    assert!(exact("0.5 < 1"));
}

#[test]
fn a_mixed_comparison_is_a_guess() {
    assert!(guesses("1 = \"1\""));
    assert!(guesses("TRUE = 1"));
    assert!(guesses("\"a\" = TRUE"));
}

#[test]
fn unknown_values_compare_unknown() {
    assert!(exact("? = ?"));
    assert!(!exact("? = 1"));
    assert!(!exact("1 = ?"));
    assert!(exact("? <> 1"));
    assert!(!exact("? < 1"));
}

#[test]
fn and_or_not_follow_three_valued_logic() {
    assert!(exact("TRUE AND TRUE"));
    assert!(!exact("TRUE AND FALSE"));
    assert!(!exact("FALSE AND TRUE"));
    assert!(exact("TRUE OR FALSE"));
    assert!(exact("FALSE OR TRUE"));
    assert!(!exact("FALSE OR FALSE"));
    assert!(!exact("NOT TRUE"));
    assert!(exact("NOT FALSE"));
    assert!(!exact("? AND TRUE"));
    assert!(exact("? OR TRUE"));
    assert!(!exact("NOT ?"));
}

fn invalid_messages(condition: &str) -> Vec<String> {
    eval(condition)
        .gaps
        .into_iter()
        .filter_map(|gap| match gap {
            Gap::Invalid(message) => Some(message),
            _ => None,
        })
        .collect()
}

#[test]
fn a_token_left_over_is_named_in_the_message() {
    for (condition, message) in [
        ("1 = 1 )", "unexpected ')'"),
        ("1 = 1 ?", "unexpected '?'"),
        ("1 = 1 ,", "unexpected ','"),
        ("1 = 1 (", "unexpected '('"),
        ("1 = 1 foo", "unexpected name 'foo'"),
        ("1 = 1 1.5", "unexpected decimal '1.5'"),
        ("1 = 1 ~", "unexpected character '~'"),
        ("1 = 1 .5", "unexpected character '.'"),
        ("1 = + 2", "unexpected '+'"),
        ("<", "unexpected LT"),
        (">", "unexpected GT"),
        // A period after a number with no digit after it is a character of its own.
        ("5.a", "unexpected character '.'"),
    ] {
        assert_eq!(
            invalid_messages(condition).first().map(String::as_str),
            Some(message),
            "{condition}"
        );
    }
    // A quote that nothing closes is a character of its own after the string.
    assert_eq!(invalid_messages("\"a"), ["unexpected character '\"'"]);
    assert_eq!(invalid_messages("'a"), ["unexpected character '''"]);
}

#[test]
fn a_condition_may_end_in_any_operator() {
    for condition in [
        "<", ">", "-", "1 <", "1 >", "1 -", "1 <=", "1 >=", "1 <>", "1 /", "1 +", "5.", "5.x",
        "\"a\" =", "'a':", "\"a\":", "1 = 1 -",
    ] {
        // The point is that the reader stops at the end of the text.
        let _ = eval(condition);
    }
    assert!(exact("5."));
}

#[test]
fn a_period_that_starts_a_token_is_text_unless_it_ends_the_condition() {
    assert!(guesses("1 = 1 .5"));
    assert!(!guesses("1 = 1 ."));
    assert!(!guesses("1 = 1 .\n"));
}

#[test]
fn an_operand_that_is_a_guess_adds_no_gap_for_its_operator() {
    for condition in [
        "x + 1",
        "1 + x",
        "x - 1",
        "1 - x",
        "x * 2",
        "2 * x",
        "x MODULO 2",
    ] {
        assert_eq!(
            eval(condition).gaps,
            [Gap::Unmodelled("the name 'x'".to_string())],
            "{condition}"
        );
    }
    // Two guesses are two gaps, one for each name.
    assert_eq!(eval("x + y").gaps.len(), 2);
}

#[test]
fn a_comparison_with_a_guess_is_false_with_every_operator() {
    for (symbol, keyword, _) in OPERATORS {
        for operator in [symbol, keyword] {
            let condition = format!("1 {operator} x");
            assert!(!eval(&condition).value, "{condition}");
            let condition = format!("x {operator} 1");
            assert!(!eval(&condition).value, "{condition}");
        }
    }
}

#[test]
fn a_mixed_comparison_reads_a_text_that_is_no_decimal_as_text() {
    for (condition, value) in [
        ("TRUE = \"true\"", true),
        ("TRUE = \"yes\"", false),
        ("5 = \"5x\"", false),
        ("1.5 = \"1.5\"", true),
        ("1.50 = \"1.5\"", true),
        ("0.5 = \".5\"", false),
        ("1.5 = \"a.5\"", false),
        ("9.5 < \"10x.5\"", false),
        ("1.5 = \"1.x\"", false),
        ("1.5 = \"-1.5\"", false),
    ] {
        let evaluation = eval(condition);
        assert_eq!(evaluation.value, value, "{condition}");
        assert!(!evaluation.gaps.is_empty(), "{condition}");
    }
}

#[test]
fn the_negation_of_the_smallest_number_is_a_guess() {
    assert!(exact("-9223372036854775807 < 0"));
    assert!(exact("- 9223372036854775807 < 0"));
    assert!(guesses("-(-9223372036854775807 - 1) > 0"));
}

fn eval_with_databases(condition: &str, listed: &[&str], types: &[(&str, &str)]) -> Evaluation {
    let vars = PreprocVarTable::new();
    let config = PreprocessorConfig {
        databases: Some(listed.iter().map(|name| (*name).to_string()).collect()),
        database_types: types
            .iter()
            .map(|(name, kind)| ((*name).to_string(), (*kind).to_string()))
            .collect(),
        ..PreprocessorConfig::default()
    };
    evaluate(
        condition,
        &Environment {
            vars: &vars,
            config: &config,
            known: None,
        },
    )
}

#[test]
fn the_type_of_a_listed_database_is_a_default_until_the_config_names_it() {
    let unnamed = eval_with_databases("DBTYPE(\"sales\") = \"PROGRESS\"", &["sales"], &[]);
    assert!(unnamed.value);
    assert!(unnamed.gaps.is_empty(), "{:?}", unnamed.gaps);
    assert!(unnamed.reads_default);

    let named = eval_with_databases(
        "DBTYPE(\"sales\") = \"ORACLE\"",
        &["sales"],
        &[("sales", "ORACLE")],
    );
    assert!(named.value);
    assert!(!named.reads_default);

    // `LDBNAME` and `CONNECTED` read no default.
    assert!(!eval_with_databases("CONNECTED(\"sales\")", &["sales"], &[]).reads_default);
}

#[test]
fn a_database_function_with_a_sequence_number_is_a_guess_that_says_so() {
    let evaluation = eval_with_databases("DBTYPE(1) = \"PROGRESS\"", &["sales"], &[]);
    assert!(
        evaluation.gaps.iter().any(|gap| matches!(
            gap,
            Gap::Unmodelled(text) if text.contains("a sequence number")
        )),
        "{:?}",
        evaluation.gaps
    );
}

#[test]
fn an_order_of_text_is_a_guess_for_characters_the_collation_decides() {
    assert!(!guesses("\"apple\" < \"banana\""));
    assert!(guesses("\"café\" < \"cafe\""));
    assert!(guesses("\"a\u{1}b\" < \"a\""));
    assert!(guesses("\"a~b\" < \"a\""));
    assert!(guesses("\"a\" < \"a~\""));
    // A tilde that escapes a brace is a reference of its own, not text.
    assert!(!guesses("\"a~{b\" < \"b\""));
    assert!(!guesses("\"a~}b\" < \"b\""));
    // The same bytes on both sides are equal under every collation.
    assert!(!guesses("\"é\" = \"é\""));
}

#[test]
fn a_not_may_stand_where_an_operand_starts() {
    assert!(exact("TRUE = NOT FALSE"));
    assert!(exact("FALSE = NOT TRUE"));
    assert!(!exact("TRUE = NOT TRUE"));
    assert!(exact("1 = 1 AND TRUE = NOT FALSE"));
}

#[test]
fn a_brace_that_starts_no_reference_does_not_hide_the_next_one() {
    let mut vars = PreprocVarTable::new();
    vars.define("v", "1");
    let config = PreprocessorConfig::default();
    let environment = Environment {
        vars: &vars,
        config: &config,
        known: None,
    };
    for condition in [
        "\"{\" = \"{\" AND {&v} = 1",
        "\"{ {\" = \"{ {\" AND {&v} = 1",
        "\"{a {b {&v}\" <> \"x\" AND {&v} = 1",
        "\"{x {x {&v}\" = \"{x {x 1\"",
    ] {
        let evaluation = evaluate(condition, &environment);
        assert!(evaluation.value, "{condition}: {:?}", evaluation.gaps);
        assert!(evaluation.gaps.is_empty(), "{condition}");
    }
}

#[test]
fn a_division_is_an_operator_the_evaluator_does_not_model() {
    assert_eq!(
        eval("6 / 3 = 2").gaps,
        [Gap::Unmodelled("the operator '/'".to_string())]
    );
    assert!(invalid_messages("6 / 3 = 2").is_empty());
}
