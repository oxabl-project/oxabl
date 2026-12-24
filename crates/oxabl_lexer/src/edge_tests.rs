//! The tokens at the edges of the scans: a run of each length from 0 to past
//! two blocks of 16, at each place in a block, and a text that ends inside each
//! kind of token.

use crate::{Kind, tokenize};

/// `(kind, the text of the token)` of each token but the last, `Eof`.
fn spelled(source: &str) -> Vec<(Kind, &str)> {
    let mut tokens = tokenize(source);
    let eof = tokens.pop().expect("tokenize gives Eof");
    assert_eq!(eof.kind, Kind::Eof, "{source:?}");
    assert_eq!(eof.range().end, source.len(), "{source:?}");
    tokens
        .into_iter()
        .map(|token| (token.kind, token.slice(source)))
        .collect()
}

#[test]
fn a_name_of_each_length_is_one_token_at_each_place_of_a_block() {
    // The second filler has no `&`, which starts the scan anew, so its long
    // names are scanned in blocks.
    for part in ["aZ0_-#$%&q9", "aZ0_-#$%q9"] {
        let filler = part.repeat(14);
        for len in 1..=130 {
            let name = &filler[..len];
            for lead in 0..17 {
                let before = " ".repeat(lead);
                for (after, rest) in [
                    ("", &[][..]),
                    (".", &[(Kind::Period, ".")][..]),
                    (" (                    ", &[(Kind::LeftParen, "(")][..]),
                    ("\t\r\n\x0c", &[(Kind::Invalid, "\x0c")][..]),
                    ("é", &[(Kind::Invalid, "é")][..]),
                ] {
                    let source = format!("{before}{name}{after}");
                    let mut expected = vec![(Kind::Identifier, name)];
                    expected.extend_from_slice(rest);
                    assert_eq!(spelled(&source), expected, "{source:?}");
                }
            }
        }
    }
}

#[test]
fn a_name_goes_on_over_an_escape_at_each_place_of_a_block() {
    let filler = "q".repeat(64);
    for len in 1..=40 {
        let name = format!("{}\\x{}", &filler[..len], &filler[..len]);
        let source = format!("{name} .");
        let expected = vec![(Kind::Identifier, name.as_str()), (Kind::Period, ".")];
        assert_eq!(spelled(&source), expected);
        // A backslash that no word byte follows ends the name.
        let open = format!("{}\\", &filler[..len]);
        let expected = vec![(Kind::Identifier, &filler[..len]), (Kind::Invalid, "\\")];
        assert_eq!(spelled(&open), expected);
    }
}

#[test]
fn a_string_or_a_comment_of_each_length_ends_at_its_end() {
    for len in 0..=130 {
        let body = "x".repeat(len);
        for (source, kind) in [
            (format!("\"{body}\""), Kind::StringLiteral),
            (format!("'{body}'"), Kind::StringLiteral),
            (format!("\"{body}\":U"), Kind::StringLiteral),
            (format!("\"{body}~\"\""), Kind::StringLiteral),
            (format!("\"{body}\"\"{body}\""), Kind::StringLiteral),
            (format!("/*{body}*/"), Kind::Comment),
            (format!("/*{body}/*{body}*/{body}*/"), Kind::Comment),
            (format!("//{body}\n"), Kind::Comment),
        ] {
            let followed = format!("{source} q");
            let tokens = spelled(&followed);
            let expected = vec![(kind, source.as_str()), (Kind::Identifier, "q")];
            assert_eq!(tokens, expected, "{followed:?}");
        }
    }
}

#[test]
fn a_text_that_ends_inside_a_token_gives_that_token_to_the_end() {
    for len in 0..=40 {
        let body = "x".repeat(len);
        for (source, kind) in [
            (format!("\"{body}"), Kind::Invalid),
            (format!("'{body}~"), Kind::Invalid),
            (format!("\"{body}\\"), Kind::Invalid),
            (format!("/*{body}"), Kind::Invalid),
            (format!("/*{body}*"), Kind::Invalid),
            (format!("/*{body}/*{body}*/"), Kind::Invalid),
            (format!("//{body}"), Kind::Comment),
            (format!("{{x{body}"), Kind::Invalid),
            (format!("{{x{body}~"), Kind::Invalid),
            (format!("{{&x{body}"), Kind::Preprop),
            (format!("&x{body}"), Kind::Comment),
            (format!("x{body}"), Kind::Identifier),
            (format!("1{}", "2".repeat(len % 9)), Kind::IntegerLiteral),
        ] {
            assert_eq!(
                spelled(&source),
                vec![(kind, source.as_str())],
                "{source:?}"
            );
        }
    }
    assert_eq!(spelled("{1"), vec![(Kind::Invalid, "{1")]);
    // The token after a lone tilde starts at the tilde, `Eof` among them.
    for source in ["a~", "a ~"] {
        assert_eq!(spelled(source), vec![(Kind::Identifier, "a")]);
        let eof = tokenize(source).pop().expect("tokenize gives Eof");
        assert_eq!(eof.range(), source.len() - 1..source.len(), "{source:?}");
    }
    assert_eq!(
        spelled("a\\"),
        vec![(Kind::Identifier, "a"), (Kind::Invalid, "\\")]
    );
}

#[test]
fn a_define_that_ends_the_text_is_closed_before_the_end() {
    for tail in ["", " ", "\t", " v", " ~", " ~\n", "\r"] {
        let source = format!("&SCOPED-DEFINE x{tail}");
        let kinds: Vec<Kind> = tokenize(&source).iter().map(|t| t.kind).collect();
        assert_eq!(
            kinds.first(),
            Some(&Kind::PreprocScopedDefine),
            "{source:?}"
        );
        assert_eq!(
            &kinds[kinds.len() - 2..],
            [Kind::PreprocEnd, Kind::Eof],
            "{source:?}"
        );
    }
}
