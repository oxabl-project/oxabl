//! The keyword matcher against the table it is built from.
//!
//! The matcher hashes folded words; these tests ask it for every spelling of
//! `kind::SPELLINGS`, in other cases, with text after it, and for the words
//! one byte longer or shorter, and compare its answer with a plain lookup of
//! the lower-case word in a map of the table.

use std::collections::HashMap;

use crate::Kind;
use crate::keywords::match_keyword;
use crate::kind::SPELLINGS;

fn table() -> HashMap<String, Kind> {
    let mut table = HashMap::new();
    for (text, kind) in SPELLINGS {
        let spelling = String::from_utf8(text.to_vec()).unwrap_or_default();
        assert!(!spelling.is_empty(), "{text:?}");
        assert_eq!(spelling, spelling.to_ascii_lowercase(), "lower case");
        assert!(table.insert(spelling, kind).is_none(), "a spelling twice");
    }
    assert!(table.len() > 900, "the table has {} spellings", table.len());
    table
}

fn matched(word: &[u8], window: &[u8]) -> Option<Kind> {
    match_keyword(window, word.len())
}

/// Every other ASCII letter in upper case.
fn mixed(word: &str) -> String {
    word.chars()
        .enumerate()
        .map(|(i, c)| {
            if i % 2 == 0 {
                c.to_ascii_uppercase()
            } else {
                c
            }
        })
        .collect()
}

#[test]
fn every_spelling_matches_in_any_case_with_any_text_after_it() {
    let table = table();
    for (spelling, &kind) in &table {
        for word in [
            spelling.clone(),
            spelling.to_ascii_uppercase(),
            mixed(spelling),
        ] {
            assert_eq!(
                matched(word.as_bytes(), word.as_bytes()),
                Some(kind),
                "{word:?}"
            );
            for after in [" ", "X", "-x", ". DEFINE VARIABLE x AS INTEGER NO-UNDO."] {
                let window = format!("{word}{after}");
                assert_eq!(
                    matched(word.as_bytes(), window.as_bytes()),
                    Some(kind),
                    "{word:?} before {after:?}"
                );
            }
        }
    }
}

#[test]
fn a_word_one_byte_longer_or_shorter_matches_what_the_table_says() {
    let table = table();
    for spelling in table.keys() {
        let mut words = Vec::new();
        for extra in ["a", "z", "-", "0", "_", "#", "\u{e9}", "\0"] {
            words.push(format!("{spelling}{extra}"));
            words.push(format!("{extra}{spelling}"));
        }
        if let Some((cut, _)) = spelling.char_indices().last() {
            words.push(spelling[..cut].to_string());
        }
        for word in words {
            let expected = table.get(&word.to_ascii_lowercase()).copied();
            assert_eq!(
                matched(word.as_bytes(), word.as_bytes()),
                expected,
                "{word:?}"
            );
        }
    }
}

#[test]
fn words_that_no_keyword_spells_do_not_match() {
    let table = table();
    for word in [
        "",
        "x",
        "customer-account",
        "defineX",
        "DEFINE-VARIABLE",
        "a-very-long-identifier-name-that-is-no-keyword-at-all-and-goes-on",
        "\u{e9}t\u{e9}",
    ] {
        let expected = table.get(&word.to_ascii_lowercase()).copied();
        assert_eq!(
            matched(word.as_bytes(), word.as_bytes()),
            expected,
            "{word:?}"
        );
    }
    assert_eq!(
        matched(b"define", b"de"),
        None,
        "a window shorter than the word"
    );
}
