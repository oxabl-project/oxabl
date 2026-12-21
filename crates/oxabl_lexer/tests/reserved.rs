use oxabl_lexer::{RESERVED_KEYWORDS, is_reserved_keyword};

#[test]
fn official_reserved_words_are_reserved_in_any_ascii_case() {
    for word in ["for", "each", "define", "FOR", "Each", "DeFiNe"] {
        assert!(is_reserved_keyword(word), "{word} must be reserved");
    }
}

#[test]
fn a_prefix_below_the_minimum_is_not_reserved() {
    assert!(is_reserved_keyword("def"));
    assert!(is_reserved_keyword("defi"));
    assert!(!is_reserved_keyword("de"));
    assert!(!is_reserved_keyword("fo"));
}

#[test]
fn keywords_the_lexer_knows_but_the_language_does_not_reserve_are_free() {
    // `procedure` and `defined` have token kinds, but the official reserved
    // list does not contain them: a routine may use them as a name.
    assert!(!is_reserved_keyword("procedure"));
    assert!(!is_reserved_keyword("defined"));
}

#[test]
fn only_ascii_words_up_to_the_keyword_buffer_are_checked() {
    assert!(!is_reserved_keyword(""));
    assert!(!is_reserved_keyword("größe"));
    assert!(!is_reserved_keyword(&"f".repeat(100)));
    assert_eq!(RESERVED_KEYWORDS.len(), 541);
}

#[test]
fn the_table_is_sorted_lowercase_and_has_no_duplicates() {
    assert!(RESERVED_KEYWORDS.is_sorted());
    for pair in RESERVED_KEYWORDS.windows(2) {
        assert_ne!(pair[0], pair[1]);
    }
    for word in RESERVED_KEYWORDS {
        assert!(word.is_ascii());
        assert_eq!(*word, word.to_ascii_lowercase());
    }
}
