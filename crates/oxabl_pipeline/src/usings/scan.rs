//! What a file does with the names that a `USING` could bring: the words it
//! writes, and the forms that could name a class that no word shows.
//!
//! A scan reads tokens, never comments. It counts the words that the caller
//! asks for, in code and in strings, and notes the forms that make a `USING`
//! possibly needed with no word to show it. Each rule fails closed: a doubt
//! keeps the `USING`.

use std::collections::{HashMap, HashSet};
use std::ops::Range;

use oxabl_lexer::{Kind, Token};

/// How often a word is written.
#[derive(Debug, Default, Clone, Copy)]
pub(super) struct Hits {
    pub code: u32,
    pub string: u32,
}

/// What one scan found.
#[derive(Debug, Default)]
pub(super) struct Scan {
    pub hits: HashMap<String, Hits>,
    /// A form that can create or find a class by a name known at run time.
    pub dynamic: Option<&'static str>,
    /// A preprocessor reference that is part of a word or in the place of a type.
    pub glued: bool,
    /// An include reference, written by name.
    pub includes: bool,
}

fn is_word_char(c: char) -> bool {
    c.is_alphanumeric() || matches!(c, '_' | '-' | '$' | '#' | '%')
}

fn is_word(slice: &str) -> bool {
    slice
        .chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// Which tokens a scan reads, by the byte they start at.
#[derive(Clone, Copy)]
pub(super) enum Filter<'a> {
    All,
    /// Every token that starts outside the ranges.
    Skip(&'a [Range<usize>]),
    /// Only the tokens that start inside a range.
    Only(&'a [Range<usize>]),
}

impl Filter<'_> {
    fn reads(self, at: usize) -> bool {
        match self {
            Filter::All => true,
            Filter::Skip(ranges) => !ranges.iter().any(|r| r.contains(&at)),
            Filter::Only(ranges) => ranges.iter().any(|r| r.contains(&at)),
        }
    }
}

/// Scan the `tokens` of `text` that `filter` reads. The words of `wants` (lower
/// case) are counted.
pub(super) fn scan(
    text: &str,
    tokens: &[Token],
    filter: Filter<'_>,
    wants: &HashSet<String>,
) -> Scan {
    let mut out = Scan::default();
    for (i, token) in tokens.iter().enumerate() {
        let at = token.start as usize;
        if matches!(token.kind, Kind::Comment | Kind::Eof) || !filter.reads(at) {
            continue;
        }
        let slice = token.slice(text);
        count_words(slice, token.kind == Kind::StringLiteral, wants, &mut out);
        dynamic_form(text, tokens, i, &mut out);
        glued_reference(text, tokens, i, &mut out);
    }
    out
}

/// Count the words of `slice` that the caller wants.
fn count_words(slice: &str, string: bool, wants: &HashSet<String>, out: &mut Scan) {
    for word in slice.split(|c| !is_word_char(c)).filter(|w| !w.is_empty()) {
        let lower = word.to_lowercase();
        if !wants.contains(&lower) {
            continue;
        }
        let hits = out.hits.entry(lower).or_default();
        if string {
            hits.string += 1;
        } else {
            hits.code += 1;
        }
    }
}

/// Note a form that names a class at run time.
fn dynamic_form(text: &str, tokens: &[Token], i: usize, out: &mut Scan) {
    let token = tokens[i];
    let reason = match token.kind {
        Kind::DynamicNew => "DYNAMIC-NEW can create any class by its name",
        Kind::DynamicInvoke => "DYNAMIC-INVOKE can call a class by its name",
        Kind::DynamicEnum => "DYNAMIC-ENUM can read an enum by its name",
        Kind::Cast if computed_cast(text, tokens, i) => "CAST has a type that is not a plain name",
        _ if token.slice(text).eq_ignore_ascii_case("GetClass") => {
            "Progress.Lang.Class:GetClass finds a class by its name"
        }
        _ => return,
    };
    out.dynamic.get_or_insert(reason);
}

/// Whether the `CAST` at `i` has a second argument that is not a (dotted) name.
fn computed_cast(text: &str, tokens: &[Token], i: usize) -> bool {
    let mut depth = 0u32;
    let mut after_comma = false;
    let mut previous_end = None;
    for token in &tokens[i + 1..] {
        match token.kind {
            Kind::Comment => continue,
            Kind::Eof => return true,
            Kind::LeftParen => depth += 1,
            Kind::RightParen => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return false;
                }
            }
            Kind::Comma if depth == 1 && !after_comma => {
                after_comma = true;
                previous_end = None;
                continue;
            }
            _ => {}
        }
        if after_comma && depth == 1 {
            // A type is words joined by periods that touch them.
            let slice = token.slice(text);
            let part = is_word(slice) || token.kind == Kind::Period;
            let joined = previous_end.is_none_or(|end| end == token.start);
            if !part || !joined {
                return true;
            }
            previous_end = Some(token.end);
        } else if after_comma {
            return true;
        }
    }
    true
}

/// Note a `{&name}` or `{1}` that is part of a word, or stands where a type name
/// goes.
fn glued_reference(text: &str, tokens: &[Token], i: usize, out: &mut Scan) {
    let token = tokens[i];
    let slice = token.slice(text);
    if token.kind == Kind::IncludeReference {
        out.includes = true;
        return;
    }
    if !(slice.starts_with("{&") || token.kind == Kind::IncludeArgReference) {
        return;
    }
    let touches_before = i > 0
        && tokens[i - 1].end == token.start
        && text[..token.start as usize]
            .chars()
            .next_back()
            .is_some_and(is_word_char);
    let touches_after = tokens.get(i + 1).is_some_and(|next| {
        next.start == token.end
            && text[token.end as usize..]
                .chars()
                .next()
                .is_some_and(is_word_char)
    });
    let typed = tokens[..i]
        .iter()
        .rev()
        .find(|t| t.kind != Kind::Comment)
        .is_some_and(|t| {
            matches!(
                t.kind,
                Kind::KwAs | Kind::New | Kind::Inherits | Kind::Implements | Kind::TypeOf
            )
        });
    out.glued |= touches_before || touches_after || typed;
}

#[cfg(test)]
mod tests {
    use super::*;

    fn run(text: &str, wants: &[&str]) -> Scan {
        let tokens = oxabl_lexer::tokenize(text);
        let wants = wants.iter().map(|w| w.to_string()).collect();
        scan(text, &tokens, Filter::All, &wants)
    }

    #[test]
    fn words_count_in_code_and_in_strings_but_not_in_comments() {
        let found = run("x = Foo:Bar(). y = \"Foo\". /* Foo */ z = foo.\n", &["foo"]);
        let hits = found.hits["foo"];
        assert_eq!((hits.code, hits.string), (2, 1));
    }

    #[test]
    fn dynamic_forms_are_found() {
        let reason = |t: &str| run(t, &[]).dynamic;
        assert!(reason("o = DYNAMIC-NEW c ().").is_some());
        assert!(reason("c = Progress.Lang.Class:GetClass(n).").is_some());
        assert!(reason("o = CAST(x, VALUE(n)).").is_some());
        assert!(reason("o = CAST(x, a.b.Foo).").is_none());
        assert!(reason("o = CAST(x, Foo).").is_none());
    }

    #[test]
    fn a_reference_in_a_word_or_a_type_place_is_glued() {
        let glued = |t: &str| run(t, &[]).glued;
        assert!(glued("DEFINE VARIABLE o AS {&PKG}Foo."));
        assert!(glued("DEFINE VARIABLE o AS {&TYPE}."));
        assert!(glued("o = NEW {1}()."));
        assert!(!glued("h = {&WINDOW-NAME}:HANDLE."));
    }
}
