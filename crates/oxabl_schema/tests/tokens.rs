//! The tokens of a `.df` text, through the lossless tree: each kind of token
//! with its text, where a token ends, and which tokens start a directive.
//! All inputs are synthetic.

use oxabl_common::FileId;
use oxabl_schema::{SCHEMA0001, TreeTokenKind, Verb, parse_df, parse_df_tree};

use TreeTokenKind::{
    Annotation, BlockComment, Bom, Comma, Dot, Equals, Error, LParen, LineComment, Newline,
    QuotedString, RParen, Whitespace, Word,
};

fn tokens(text: &str) -> Vec<(TreeTokenKind, &str)> {
    let tree = parse_df_tree(text, FileId::new(1));
    tree.tokens()
        .iter()
        .map(|t| (t.kind, &text[t.span.start as usize..t.span.end as usize]))
        .collect()
}

fn verbs(text: &str) -> Vec<Verb> {
    let tree = parse_df_tree(text, FileId::new(1));
    tree.directives().iter().map(|d| d.verb).collect()
}

/// The spans of the findings of the tokenizer (the parser reports the tokens it
/// does not expect with the same code).
fn lexical_errors(text: &str) -> Vec<(u32, u32, String)> {
    parse_df(text, FileId::new(1))
        .diagnostics
        .iter()
        .filter(|d| d.code.0 == SCHEMA0001 && !d.message.starts_with("unexpected `"))
        .map(|d| (d.span.span.start, d.span.span.end, d.message.clone()))
        .collect()
}

#[test]
fn punctuation_and_words() {
    assert_eq!(
        tokens("(a,b)=c."),
        [
            (LParen, "("),
            (Word, "a"),
            (Comma, ","),
            (Word, "b"),
            (RParen, ")"),
            (Equals, "="),
            (Word, "c"),
            (Dot, "."),
        ]
    );
}

#[test]
fn whitespace_is_a_run_and_each_line_feed_is_a_token() {
    assert_eq!(
        tokens("a \t\r b\n\nc"),
        [
            (Word, "a"),
            (Whitespace, " \t\r "),
            (Word, "b"),
            (Newline, "\n"),
            (Newline, "\n"),
            (Word, "c"),
        ]
    );
}

#[test]
fn a_line_comment_stops_before_the_line_feed() {
    assert_eq!(
        tokens("a # c d\nb"),
        [
            (Word, "a"),
            (Whitespace, " "),
            (LineComment, "# c d"),
            (Newline, "\n"),
            (Word, "b"),
        ]
    );
    assert_eq!(tokens("#x"), [(LineComment, "#x")]);
    assert_eq!(tokens("a#b"), [(Word, "a"), (LineComment, "#b")]);
}

#[test]
fn a_block_comment_ends_at_the_first_star_slash() {
    assert_eq!(
        tokens("a /* b */ c"),
        [
            (Word, "a"),
            (Whitespace, " "),
            (BlockComment, "/* b */"),
            (Whitespace, " "),
            (Word, "c"),
        ]
    );
    assert_eq!(tokens("/**/x"), [(BlockComment, "/**/"), (Word, "x")]);
    assert_eq!(
        tokens("/* x **/y"),
        [(BlockComment, "/* x **/"), (Word, "y")]
    );
    assert_eq!(
        tokens("/* a\n/* b */ c */"),
        [
            (BlockComment, "/* a\n/* b */"),
            (Whitespace, " "),
            (Word, "c"),
            (Whitespace, " "),
            (Word, "*/"),
        ],
        "comments do not nest"
    );
    assert_eq!(lexical_errors("/**/ x"), []);
}

#[test]
fn a_block_comment_without_an_end_runs_to_the_end_of_the_text() {
    for text in [
        "/*",
        "/*/",
        "/* x * / y",
        "a /* x\ny",
        "/*x",
        "/* x *",
        "/**",
        "/*\n*",
    ] {
        let found = tokens(text);
        let (kind, last) = *found.last().expect("tokens");
        assert_eq!(kind, BlockComment, "{text:?}");
        assert!(last.starts_with("/*"), "{text:?}");
        assert!(text.ends_with(last), "{text:?}");
        let start = text.len() - last.len();
        assert_eq!(
            lexical_errors(text),
            [(
                u32::try_from(start).unwrap(),
                u32::try_from(text.len()).unwrap(),
                "unterminated `/* ... */` comment".to_string()
            )],
            "{text:?}"
        );
    }
}

#[test]
fn a_slash_that_starts_no_comment_is_part_of_a_word() {
    assert_eq!(
        tokens("a / b"),
        [
            (Word, "a"),
            (Whitespace, " "),
            (Word, "/"),
            (Whitespace, " "),
            (Word, "b"),
        ]
    );
    assert_eq!(tokens("/x"), [(Word, "/x")]);
    assert_eq!(tokens("/"), [(Word, "/")]);
}

#[test]
fn a_quoted_string_holds_doubled_quotes_and_line_feeds() {
    assert_eq!(tokens(r#""a""b""#), [(QuotedString, r#""a""b""#)]);
    assert_eq!(tokens(r#""""#), [(QuotedString, r#""""#)]);
    assert_eq!(tokens(r#""""""#), [(QuotedString, r#""""""#)]);
    assert_eq!(tokens(r#""a""""#), [(QuotedString, r#""a""""#)]);
    assert_eq!(
        tokens("\"a\nb\" c"),
        [(QuotedString, "\"a\nb\""), (Whitespace, " "), (Word, "c"),]
    );
    assert_eq!(
        tokens(r#""a" "b""#),
        [
            (QuotedString, r#""a""#),
            (Whitespace, " "),
            (QuotedString, r#""b""#),
        ]
    );
    assert_eq!(lexical_errors("\"a\nb\" \"\"\"\""), []);
}

#[test]
fn a_quoted_string_without_an_end_runs_to_the_end_of_the_text() {
    for (text, start) in [("\"abc", 0), ("x \"abc\n", 2), ("\"a\"\"", 0), ("\"", 0)] {
        let found = tokens(text);
        let (kind, last) = *found.last().expect("tokens");
        assert_eq!(kind, QuotedString, "{text:?}");
        assert_eq!(last, &text[start..], "{text:?}");
        assert_eq!(
            lexical_errors(text),
            [(
                u32::try_from(start).unwrap(),
                u32::try_from(text.len()).unwrap(),
                "unterminated quoted string".to_string()
            )],
            "{text:?}"
        );
    }
}

#[test]
fn an_annotation_is_an_at_sign_and_its_name() {
    assert_eq!(
        tokens("@foo.bar_1 baz"),
        [(Annotation, "@foo.bar_1"), (Whitespace, " "), (Word, "baz")]
    );
    assert_eq!(tokens("@"), [(Annotation, "@")]);
    assert_eq!(tokens("@a-b"), [(Annotation, "@a"), (Word, "-b")]);
}

#[test]
fn a_word_stops_at_a_delimiter() {
    for delimiter in [' ', '\t', '\r', '\n', '"', '(', ')', '=', ',', '.', '#'] {
        let text = format!("ab{delimiter}cd");
        let found = tokens(&text);
        assert_eq!((found[0].0, found[0].1), (Word, "ab"), "{text:?}");
        assert_ne!(found[1].0, Word, "{text:?}");
        assert!(found.len() >= 2, "{text:?}");
    }
    assert_eq!(tokens("a-b_c@d/e*f"), [(Word, "a-b_c@d/e*f")]);
}

#[test]
fn a_single_quote_starts_no_token() {
    assert_eq!(tokens("ab'cd"), [(Word, "ab"), (Error, "'"), (Word, "cd")]);
    assert_eq!(tokens("''"), [(Error, "'"), (Error, "'")]);
    assert_eq!(
        lexical_errors("ab'cd"),
        [(2, 3, "unexpected byte 0x27".to_string())]
    );
    assert_eq!(
        lexical_errors("'"),
        [(0, 1, "unexpected byte 0x27".to_string())]
    );
}

#[test]
fn a_byte_order_mark_is_its_own_token() {
    assert_eq!(tokens("\u{feff}ADD"), [(Bom, "\u{feff}"), (Word, "ADD")]);
    assert_eq!(tokens("a\u{feff}"), [(Word, "a\u{feff}")]);
}

#[test]
fn a_keyword_after_a_line_feed_inside_a_string_or_a_comment_starts_a_directive() {
    // The tokenizer counts a token after a line feed that a string or a
    // comment holds as the first of its line, as the first token of a line
    // is what starts a directive.
    assert_eq!(
        verbs("ADD SEQUENCE \"a\nb\" ADD SEQUENCE \"c\"\n"),
        [Verb::Add, Verb::Add]
    );
    assert_eq!(
        verbs("ADD SEQUENCE \"a\" /* x\n */ ADD SEQUENCE \"c\"\n"),
        [Verb::Add, Verb::Add]
    );
    assert_eq!(
        verbs("ADD SEQUENCE \"a\" # x\n ADD SEQUENCE \"c\"\n"),
        [Verb::Add, Verb::Add]
    );
    assert_eq!(
        verbs("ADD SEQUENCE \"a\"\n ADD SEQUENCE \"c\"\n"),
        [Verb::Add, Verb::Add]
    );
}

#[test]
fn a_keyword_in_the_middle_of_a_line_starts_no_directive() {
    assert_eq!(
        verbs("ADD SEQUENCE \"a\" ADD SEQUENCE \"c\"\n"),
        [Verb::Add]
    );
    assert_eq!(
        verbs("ADD SEQUENCE \"a\" \"b\" ADD SEQUENCE \"c\"\n"),
        [Verb::Add]
    );
    assert_eq!(
        verbs("ADD SEQUENCE \"a\" /* x */ ADD SEQUENCE \"c\"\n"),
        [Verb::Add]
    );
}

#[test]
fn doubled_quotes_in_a_quoted_value_are_one_quote() {
    let schema = |text: &str| {
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        fs.insert(std::path::PathBuf::from("/a.df"), text.to_string());
        oxabl_schema::SchemaLoader::load_files(&[std::path::PathBuf::from("/a.df")], &fs).0
    };
    for (written, decoded) in [
        ("a\"\"b", "a\"b"),
        ("\"\"a", "\"a"),
        ("a\"\"", "a\""),
        ("a\"\"b\"\"c", "a\"b\"c"),
        ("plain", "plain"),
    ] {
        let schema = schema(&format!(
            "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  DESCRIPTION \"{written}\"\n"
        ));
        let table = schema.get(&oxabl_schema::fold_atom("t")).expect("table");
        assert_eq!(table.description.as_deref(), Some(decoded), "{written}");
    }
}
