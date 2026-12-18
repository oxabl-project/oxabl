//! The reading of a condition: its tokens, its numbers, the references that
//! it holds and the words of its messages. All inputs are synthetic.

use super::*;

fn word(text: &str) -> CondToken {
    CondToken::Ident(text.to_string())
}

fn text(text: &str) -> CondToken {
    CondToken::StringLit(text.to_string())
}

#[test]
fn tokenize_reads_each_operator() {
    use CondToken::*;
    assert_eq!(
        tokenize("( ) , ? + * = <> <= < >= > /"),
        [
            LParen, RParen, Comma, Question, Plus, Star, Eq, Neq, Le, Lt, Ge, Gt, Slash
        ]
    );
    assert_eq!(tokenize("a<"), [word("a"), Lt]);
    assert_eq!(tokenize("a>"), [word("a"), Gt]);
    assert_eq!(tokenize("a<b"), [word("a"), Lt, word("b")]);
    assert_eq!(tokenize("a>b"), [word("a"), Gt, word("b")]);
    assert_eq!(tokenize("a<=b"), [word("a"), Le, word("b")]);
    assert_eq!(tokenize("a>=b"), [word("a"), Ge, word("b")]);
    assert_eq!(tokenize("4/2"), [Number(4), Slash, Number(2)]);
}

#[test]
fn tokenize_reads_each_keyword_in_any_case() {
    use CondToken::*;
    assert_eq!(
        tokenize("not AND Or true Yes FALSE no eq NE lt gt LE ge matches BEGINS modulo"),
        [
            Not, And, Or, True, True, False, False, Eq, Neq, Lt, Gt, Le, Ge, Matches, Begins,
            Modulo
        ]
    );
    // A word longer than any keyword, and one that only starts like one.
    assert_eq!(
        tokenize("matchesx definedx notx a-b_c"),
        [
            word("matchesx"),
            word("definedx"),
            word("notx"),
            word("a-b_c")
        ]
    );
}

#[test]
fn tokenize_reads_defined_with_its_name() {
    use CondToken::*;
    assert_eq!(tokenize("DEFINED(a)"), [Defined("a".into())]);
    assert_eq!(tokenize("defined ( \"b\" )"), [Defined("b".into())]);
    assert_eq!(
        tokenize("DEFINED('c.d') = 1"),
        [Defined("c.d".into()), Eq, Number(1)]
    );
    assert_eq!(tokenize("DEFINED a"), [BareDefined, word("a")]);
    assert_eq!(tokenize("DEFINED(a"), [BareDefined, LParen, word("a")]);
}

#[test]
fn tokenize_reads_numbers_and_signs() {
    use CondToken::*;
    assert_eq!(tokenize("12"), [Number(12)]);
    assert_eq!(tokenize("1.5"), [Decimal("1.5".into())]);
    assert_eq!(tokenize("-1.5"), [Decimal("-1.5".into())]);
    assert_eq!(tokenize("-5"), [Number(-5)]);
    assert_eq!(tokenize("(-5)"), [LParen, Number(-5), RParen]);
    assert_eq!(tokenize("NOT -5"), [Not, Number(-5)]);
    assert_eq!(tokenize("1 -5"), [Number(1), Minus, Number(5)]);
    assert_eq!(tokenize("x -5"), [word("x"), Minus, Number(5)]);
    assert_eq!(tokenize("\"s\" -5"), [text("s"), Minus, Number(5)]);
    assert_eq!(
        tokenize("(1) -5"),
        [LParen, Number(1), RParen, Minus, Number(5)]
    );
    assert_eq!(tokenize("? -5"), [Question, Minus, Number(5)]);
    assert_eq!(tokenize("yes -5"), [True, Minus, Number(5)]);
    assert_eq!(
        tokenize("1.5 -5"),
        [Decimal("1.5".into()), Minus, Number(5)]
    );
    assert_eq!(tokenize("-"), [Minus]);
    assert_eq!(tokenize("-a"), [Minus, word("a")]);
    assert_eq!(tokenize("1 - 5"), [Number(1), Minus, Number(5)]);
    // Too large for an integer: kept as written.
    assert_eq!(
        tokenize("99999999999999999999"),
        [Decimal("99999999999999999999".into())]
    );
    // A point with no digit after it is not part of the number.
    assert_eq!(tokenize("1.x"), [Number(1), Other('.'), word("x")]);
    assert_eq!(
        tokenize("1.5.2"),
        [Decimal("1.5".into()), Other('.'), Number(2)]
    );
}

#[test]
fn tokenize_reads_strings() {
    use CondToken::*;
    assert_eq!(tokenize("\"abc\""), [text("abc")]);
    assert_eq!(tokenize("'it'"), [text("it")]);
    assert_eq!(tokenize("\"a'b\" 'c\"d'"), [text("a'b"), text("c\"d")]);
    assert_eq!(tokenize("\"abc"), [text("abc"), Other('"')]);
    assert_eq!(tokenize("'abc"), [text("abc"), Other('\'')]);
    assert_eq!(tokenize("\"\""), [text("")]);
    // A marker after a literal is no part of the condition.
    assert_eq!(tokenize("\"x\":U = \"y\":L"), [text("x"), Eq, text("y")]);
    assert_eq!(tokenize("\"x\":"), [text("x")]);
    assert_eq!(tokenize("\"x\":U1"), [text("x"), Number(1)]);
    assert_eq!(tokenize("\"x\" :U"), [text("x"), Other(':'), word("U")]);
}

#[test]
fn tokenize_skips_comments_and_stops_at_a_final_period_or_else() {
    use CondToken::*;
    assert_eq!(tokenize("1 /* c */ 2"), [Number(1), Number(2)]);
    assert_eq!(tokenize("1 /* a /* b */ c */ 2"), [Number(1), Number(2)]);
    assert_eq!(tokenize("1 /* open"), [Number(1)]);
    assert_eq!(tokenize("1 // c\n 2"), [Number(1), Number(2)]);
    assert_eq!(tokenize("1 // c"), [Number(1)]);
    assert_eq!(tokenize("1 /"), [Number(1), Slash]);
    assert_eq!(tokenize("a . b"), [word("a")]);
    assert_eq!(tokenize("a."), [word("a")]);
    assert_eq!(tokenize("a.\nb"), [word("a")]);
    assert_eq!(tokenize("a.b"), [word("a"), Other('.'), word("b")]);
    assert_eq!(tokenize("a &else"), [word("a")]);
    assert_eq!(tokenize("a &ELSE  \n"), [word("a")]);
    assert_eq!(
        tokenize("a &else b"),
        [word("a"), Other('&'), word("else"), word("b")]
    );
    assert_eq!(tokenize("a &els"), [word("a"), Other('&'), word("els")]);
    assert_eq!(tokenize("é"), [Other('é')]);
    assert_eq!(tokenize("a é b"), [word("a"), Other('é'), word("b")]);
    assert!(tokenize("").is_empty());
    assert!(tokenize(" \t\r\n").is_empty());
}

#[test]
fn skip_comment_ends_after_the_closing_marker() {
    assert_eq!(skip_comment(b"/* a */ b", 0), 7);
    assert_eq!(skip_comment(b"/* a /* b */ c */ d", 0), 17);
    assert_eq!(skip_comment(b"/* open", 0), 7);
    assert_eq!(skip_comment(b"x /**/ y", 2), 6);
    assert_eq!(skip_comment(b"/*/ x */", 0), 8);
}

#[test]
fn a_decimal_is_read_whole_or_not_at_all() {
    for (text, negative, int, frac) in [
        ("1.50", false, "1", "5"),
        ("-0.5", true, "", "5"),
        ("007", false, "7", ""),
        (" 2.0 ", false, "2", ""),
        ("0", false, "", ""),
    ] {
        let d = Decimal::parse(text).unwrap_or_else(|| panic!("{text:?}"));
        assert_eq!(
            (d.negative, d.int.as_str(), d.frac.as_str()),
            (negative, int, frac)
        );
    }
    for text in ["", "-", ".5", "a", "1a", "1.a", "1.5.2", "--1", "1,5", "+1"] {
        assert!(Decimal::parse(text).is_none(), "{text:?}");
    }
}

#[test]
fn decimals_compare_by_sign_then_magnitude() {
    use std::cmp::Ordering::{Equal, Greater, Less};
    let d = |text: &str| Decimal::parse(text).unwrap();
    for (a, b, order) in [
        ("1.5", "1.5", Equal),
        ("1.5", "1.50", Equal),
        ("1.5", "1.6", Less),
        ("1.6", "1.5", Greater),
        ("2", "10", Less),
        ("10", "2", Greater),
        ("-1.5", "1.5", Less),
        ("1.5", "-1.5", Greater),
        ("-1.5", "-1.6", Greater),
        ("-1.6", "-1.5", Less),
        ("-2", "-10", Greater),
        ("-0", "0", Equal),
        ("0.0", "-0.0", Equal),
        ("-0", "1", Less),
        ("-1", "0", Less),
    ] {
        assert_eq!(d(a).cmp(&d(b)), order, "{a} {b}");
    }
}

#[test]
fn find_var_ref_and_last_var_ref_find_the_references() {
    assert_eq!(find_var_ref("a {&x} {&y}"), Some(2));
    assert_eq!(find_var_ref("{a} {1} &{"), None);
    assert_eq!(last_var_ref("a {&x} {&y}"), Some(7));
    assert_eq!(last_var_ref("{&x}"), Some(0));
    assert_eq!(last_var_ref("{x} {1} &{ {"), None);
    assert_eq!(last_var_ref("{"), None);
    assert_eq!(last_var_ref(""), None);
    assert_eq!(last_var_ref("ab{&"), Some(2));
}

fn table() -> PreprocVarTable {
    let mut vars = PreprocVarTable::new();
    vars.define("a", "1");
    vars.define("b", "two");
    vars.define("a-two", "nested");
    vars.define("loop", "{&loop}");
    vars
}

/// The expansion of `text` and the names that it looked up.
fn expand(text: &str) -> (String, Vec<String>) {
    let mut seen = Vec::new();
    let out = expand_refs_with(text, &table(), |name| seen.push(name.to_string())).into_owned();
    let mut visited = Vec::new();
    visit_ref_names(text, &table(), |name| visited.push(name.to_string()));
    assert_eq!(visited, seen, "{text:?}: the two walks name the same");
    (out, seen)
}

#[test]
fn references_expand_from_the_variable_table() {
    let names = |list: &[&str]| list.iter().map(|s| s.to_string()).collect::<Vec<_>>();
    assert_eq!(expand("plain"), ("plain".to_string(), names(&[])));
    assert_eq!(expand("{&a}"), ("1".to_string(), names(&["a"])));
    assert_eq!(
        expand("x{&a}y{&b}z"),
        ("x1ytwoz".to_string(), names(&["a", "b"]))
    );
    assert_eq!(expand("{&nope}!"), ("!".to_string(), names(&["nope"])));
    assert_eq!(expand("{&a"), ("{&a".to_string(), names(&[])));
    assert_eq!(expand("{&a} {&b"), ("1 {&b".to_string(), names(&["a"])));
    assert_eq!(expand("}{&a}}"), ("}1}".to_string(), names(&["a"])));
    // A value is not scanned again.
    assert_eq!(expand("{&loop}"), ("{&loop}".to_string(), names(&["loop"])));
    // A reference inside the name of another.
    assert_eq!(
        expand("{&a-{&b}}"),
        ("nested".to_string(), names(&["b", "a-two"]))
    );
    assert_eq!(
        expand("[{&a-{&b}}] {&a}"),
        ("[nested] 1".to_string(), names(&["b", "a-two", "a"]))
    );
    assert_eq!(expand("{&a-{&b}"), ("{&a-two".to_string(), names(&["b"])));
    assert_eq!(expand("{&{&a}}"), ("".to_string(), names(&["a", "1"])));
    assert_eq!(
        expand("{&a-{&b}}}"),
        ("nested}".to_string(), names(&["b", "a-two"]))
    );
}

#[test]
fn more_references_than_the_fixed_list_holds_are_still_named_in_order() {
    let text: String = (0..12).map(|i| format!("{{&v{i}}}")).collect();
    let (out, seen) = expand(&text);
    assert_eq!(out, "");
    let want: Vec<String> = (0..12).map(|i| format!("v{i}")).collect();
    assert_eq!(seen, want);
    // Exactly as many as the list holds.
    let text: String = (0..8).map(|i| format!("{{&v{i}}}")).collect();
    assert_eq!(expand(&text).1.len(), 8);
    let text: String = (0..9).map(|i| format!("{{&v{i}}}")).collect();
    assert_eq!(expand(&text).1.len(), 9);
}

fn message(condition: &str) -> String {
    let vars = PreprocVarTable::new();
    let config = PreprocessorConfig::default();
    let evaluation = evaluate(
        condition,
        &Environment {
            vars: &vars,
            config: &config,
            known: None,
        },
    );
    match evaluation.gaps.as_slice() {
        [Gap::Invalid(text) | Gap::Unmodelled(text)] => text.clone(),
        other => panic!("{condition:?}: {other:?}"),
    }
}

#[test]
fn a_token_left_over_is_named_in_the_message() {
    assert_eq!(message("1 foo"), "unexpected name 'foo'");
    assert_eq!(message("1 1.5"), "unexpected decimal '1.5'");
    assert_eq!(message("1 ¬"), "unexpected character '¬'");
    assert_eq!(message("1 )"), "unexpected ')'");
    assert_eq!(message("1 ,"), "unexpected ','");
    assert_eq!(message("1 ?"), "unexpected '?'");
    assert_eq!(message("1 ("), "unexpected '('");
    assert_eq!(message("1 2"), "unexpected NUMBER(2)");
    assert_eq!(message("1 \"s\""), "unexpected STRINGLIT(\"S\")");
    assert_eq!(message("1 AND"), "an expression that ends early");
    assert_eq!(message("1 =  )"), "unexpected ')'");
    assert_eq!(message("1 = ,"), "unexpected ','");
    assert_eq!(message("1 = *"), "unexpected '*'");
    assert_eq!(message("1 = /"), "unexpected '/'");
    assert_eq!(message("1 + )"), "unexpected ')'");
}

#[test]
fn an_operator_that_cannot_apply_is_named_in_the_message() {
    assert_eq!(message("1.5 + 1"), "the operator '+'");
    assert_eq!(message("\"a\" - 1"), "the operator '-'");
    assert_eq!(message("1 / 2"), "the operator '/'");
    assert_eq!(message("\"a\" * 2"), "the operator '*'");
    assert_eq!(message("1 MODULO 0"), "the operator MODULO");
}

fn run(condition: &str, config: &PreprocessorConfig) -> Evaluation {
    let vars = PreprocVarTable::new();
    evaluate(
        condition,
        &Environment {
            vars: &vars,
            config,
            known: None,
        },
    )
}

fn run_default(condition: &str) -> Evaluation {
    run(condition, &PreprocessorConfig::default())
}

#[test]
fn decimals_compare_with_every_operator() {
    for (condition, value) in [
        ("1.5 = 1.50", true),
        ("1.5 = 1.6", false),
        ("1.5 <> 1.50", false),
        ("1.5 <> 1.6", true),
        ("1.5 < 1.6", true),
        ("1.6 < 1.5", false),
        ("1.6 > 1.5", true),
        ("1.5 > 1.6", false),
        ("1.5 <= 1.5", true),
        ("1.6 <= 1.5", false),
        ("1.5 >= 1.5", true),
        ("1.5 >= 1.6", false),
        ("2 = 2.0", true),
    ] {
        let evaluation = run_default(condition);
        assert_eq!(evaluation.value, value, "{condition}");
    }
    for (condition, value) in [
        ("1 = 1", true),
        ("1 = 2", false),
        ("1 <> 2", true),
        ("1 <> 1", false),
        ("1 < 2", true),
        ("2 < 1", false),
        ("2 > 1", true),
        ("1 > 2", false),
        ("1 <= 1", true),
        ("2 <= 1", false),
        ("1 >= 1", true),
        ("1 >= 2", false),
        ("yes = yes", true),
        ("yes <> no", true),
    ] {
        let evaluation = run_default(condition);
        assert!(evaluation.gaps.is_empty(), "{condition}");
        assert_eq!(evaluation.value, value, "{condition}");
    }
}

#[test]
fn a_mixed_comparison_reads_each_value_as_its_text() {
    for (condition, value) in [
        ("yes = \"true\"", true),
        ("no = \"false\"", true),
        ("yes = \"false\"", false),
        ("1 = \"1\"", true),
        ("1 = \"2\"", false),
    ] {
        let evaluation = run_default(condition);
        assert_eq!(evaluation.value, value, "{condition}");
        assert_eq!(evaluation.gaps.len(), 1, "{condition}");
    }
}

#[test]
fn a_part_that_is_a_guess_compares_false_with_every_operator() {
    for condition in [
        "foo = 1",
        "foo <> 1",
        "1 <> foo",
        "foo < 1",
        "foo MATCHES \"a\"",
        "foo <> \"\"",
        "\"\" <> foo",
    ] {
        let evaluation = run_default(condition);
        assert!(!evaluation.value, "{condition}");
        assert_eq!(
            evaluation.gaps.len(),
            1,
            "{condition}: {:?}",
            evaluation.gaps
        );
    }
}

#[test]
fn a_guess_raises_one_gap_in_a_sum_or_a_product() {
    for condition in [
        "foo + 1",
        "1 + foo",
        "foo - 1",
        "foo * 2",
        "2 * foo",
        "foo MODULO 2",
    ] {
        assert_eq!(run_default(condition).gaps.len(), 1, "{condition}");
    }
}

#[test]
fn a_number_that_cannot_be_negated_is_a_guess() {
    assert!(!run_default("-(-9223372036854775807 - 1)").gaps.is_empty());
    let evaluation = run_default("-(-9223372036854775807) = 9223372036854775807");
    assert!(evaluation.gaps.is_empty());
    assert!(evaluation.value);
    assert!(!run_default("5 MODULO 0 = 0").gaps.is_empty());
    assert!(run_default("5 MODULO 3 = 2").value);
}

#[test]
fn text_with_characters_the_evaluator_does_not_collate_is_a_guess() {
    for (condition, guess) in [
        ("\"é\" = \"é\"", false),
        ("\"é\" = \"e\"", true),
        ("\"é\" < \"é\"", false),
        ("\"é\" < \"f\"", true),
        ("\"é\" MATCHES \"é\"", true),
        ("\"é\" BEGINS \"é\"", true),
        ("\"a\" MATCHES \"a\"", false),
        ("\"a~b\" = \"a~c\"", true),
        ("\"a\" < \"b\"", false),
        ("\"a \" < \"b\"", true),
        ("\"a\" < \"b \"", true),
        ("\"a \" = \"b\"", false),
        ("\"a \" > \"a\"", true),
    ] {
        assert_eq!(
            !run_default(condition).gaps.is_empty(),
            guess,
            "{condition}"
        );
    }
    assert!(run_default("\"a\" < \"b\"").orders_text);
    assert!(run_default("\"a\" >= \"b\"").orders_text);
    assert!(!run_default("\"a\" = \"b\"").orders_text);
    assert!(!run_default("\"a\" MATCHES \"b\"").orders_text);
}

#[test]
fn a_database_type_that_the_config_does_not_state_is_a_default() {
    let mut config = PreprocessorConfig {
        databases: Some(vec!["sports".to_string()]),
        ..PreprocessorConfig::default()
    };
    let evaluation = run("DBTYPE(\"sports\") = \"PROGRESS\"", &config);
    assert!(evaluation.value && evaluation.reads_default);
    config
        .database_types
        .insert("sports".to_string(), "ORACLE".to_string());
    let evaluation = run("DBTYPE(\"sports\") = \"ORACLE\"", &config);
    assert!(evaluation.value && !evaluation.reads_default);
}
