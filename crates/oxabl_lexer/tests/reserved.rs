use oxabl_lexer::{Kind, RESERVED_KEYWORDS, is_reserved_keyword, tokenize};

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
    assert_eq!(RESERVED_KEYWORDS.len(), 745);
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

/// The keyword list: a name and, for some, its shortest abbreviation per line.
const KEYWORD_LIST: &str = include_str!("../../../resources/abl_reserved_keywords.txt");

fn is_one_keyword(word: &str) -> bool {
    let tokens = tokenize(word);
    tokens.len() == 2 && tokens[1].kind == Kind::Eof && tokens[0].kind != Kind::Identifier
}

#[test]
fn every_listed_keyword_and_abbreviation_is_one_keyword_to_the_lexer() {
    let mut wrong = Vec::new();
    for line in KEYWORD_LIST.lines().skip(1) {
        let fields: Vec<&str> = line.split_ascii_whitespace().collect();
        // Punctuation and preprocessor directives are not words.
        let Some(name) = fields
            .first()
            .filter(|name| name.starts_with(|c: char| c.is_ascii_alphabetic()))
        else {
            continue;
        };
        let shortest = match fields[1..] {
            [] => *name,
            [shortest] if name.starts_with(shortest) => shortest,
            _ => {
                wrong.push(format!("`{line}` is not a name and one of its prefixes"));
                continue;
            }
        };
        for length in shortest.len()..=name.len() {
            if !is_one_keyword(&name[..length]) {
                wrong.push(format!("`{}` of {name} is no keyword", &name[..length]));
            }
        }
    }
    assert!(wrong.is_empty(), "{wrong:#?}");
}

/// Reserved words that have no `Kind`: functions, system handles, method names,
/// operating system commands and the like, which the lexer reads as names.
const READ_AS_NAMES: &[&str] = &[
    "btos",
    "by-pointer",
    "by-variant-point",
    "by-variant-pointe",
    "by-variant-pointer",
    "com-self",
    "component-self",
    "cpstream",
    "ctos",
    "current_date",
    "db-remote-host",
    "dll-call-type",
    "dslog-manager",
    "dynamic-cast",
    "dynamic-property",
    "exclusive-web",
    "exclusive-web-",
    "exclusive-web-u",
    "exclusive-web-us",
    "exclusive-web-use",
    "exclusive-web-user",
    "false-leaks",
    "file-infor",
    "file-inform",
    "file-informa",
    "file-informat",
    "file-informati",
    "file-informatio",
    "file-information",
    "fromnoreorder",
    "get-coll",
    "get-colla",
    "get-collat",
    "get-collati",
    "get-collatio",
    "get-collation",
    "get-column",
    "get-message-type",
    "get-row",
    "leak-detection",
    "machine-class",
    "no-help",
    "no-return-val",
    "no-return-valu",
    "no-return-value",
    "os-drive",
    "os-drives",
    "os-error",
    "os2",
    "os400",
    "record-len",
    "record-leng",
    "record-lengt",
    "record-length",
    "return-val",
    "return-valu",
    "return-value",
    "row-created",
    "row-deleted",
    "row-modified",
    "row-unmodified",
    "skip-group-duplicates",
    "source-procedure",
    "stomp-detection",
    "stomp-frequency",
    "stop-after",
    "string-xref",
    "super",
    "target-procedure",
    "tenant-where",
    "text-seg",
    "text-seg-",
    "text-seg-g",
    "text-seg-gr",
    "text-seg-gro",
    "text-seg-grow",
    "text-seg-growt",
    "text-seg-growth",
    "today",
    "use-revvideo",
    "use-underline",
    "user",
    "vms",
    "web-con",
    "web-cont",
    "web-conte",
    "web-contex",
    "web-context",
    "window-delayed-min",
    "window-delayed-mini",
    "window-delayed-minim",
    "window-delayed-minimi",
    "window-delayed-minimiz",
    "window-delayed-minimize",
    "xcode-session-key",
    "xor",
];

#[test]
fn every_reserved_word_is_one_keyword_or_a_listed_name_to_the_lexer() {
    let names: Vec<&str> = RESERVED_KEYWORDS
        .iter()
        .copied()
        .filter(|word| !is_one_keyword(word))
        .collect();
    assert_eq!(names, READ_AS_NAMES);
    for name in names {
        let tokens = tokenize(name);
        assert_eq!(
            (tokens.len(), tokens[0].kind),
            (2, Kind::Identifier),
            "{name}"
        );
    }
}
