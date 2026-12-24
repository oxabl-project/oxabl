//! An include file as an item: what it reads and defines, from its own tokens.

use std::collections::{BTreeMap, BTreeSet};

use oxabl_common::SourceMap;
use oxabl_lexer::{Kind, Token, tokenize};

use crate::comment::Comments;
use crate::model::{Define, DefineScope, Include, NamedReference, Place};

/// Names that the compiler defines, so that no includer passes them.
const PREDEFINED: [&str; 8] = [
    "batch-mode",
    "file-name",
    "line-number",
    "opsys",
    "process-architecture",
    "sequence",
    "window-system",
    "window-system-version",
];

/// The item of the include file at `path` (as the model writes it) with the
/// text `text`. `included_by` is filled by the caller.
pub(crate) fn include_item(path: &str, text: &str) -> Include {
    let tokens = tokenize(text);
    let lines = SourceMap::new(text);
    let mut positional = BTreeSet::new();
    let mut named = BTreeMap::new();
    let mut defines = Vec::new();
    // The names the file sets, and those it sets only as a default.
    let mut set = BTreeSet::new();
    let mut defaulted = BTreeSet::new();
    // Per open `&IF`: the name its current branch gives a default.
    let mut guards: Vec<Option<String>> = Vec::new();
    for (i, token) in tokens.iter().enumerate() {
        let word = token.slice(text);
        let scope = match token.kind {
            Kind::PreprocGlobalDefine => Some(DefineScope::Global),
            Kind::PreprocScopedDefine => Some(DefineScope::Scoped),
            _ => None,
        };
        if let Some(scope) = scope {
            // The name is in the directive token or the next one.
            let name = word.split_whitespace().nth(1).or_else(|| {
                let next = tokens[i + 1..].iter().find(|t| t.kind != Kind::Comment)?;
                Some(next.slice(text))
            });
            if let Some(name) = name {
                let folded = name.to_ascii_lowercase();
                if guards.iter().flatten().any(|guard| *guard == folded) {
                    defaulted.insert(folded);
                } else {
                    set.insert(folded);
                }
                defines.push(Define {
                    name: name.to_string(),
                    scope,
                    place: place(path, text, &lines, token.start as usize),
                });
            }
        } else if token.kind == Kind::PreprocIf {
            guards.push(default_guard(&tokens[i + 1..], text));
        } else if matches!(token.kind, Kind::PreprocElseif | Kind::PreprocElse) {
            if let Some(guard) = guards.last_mut() {
                *guard = None;
            }
        } else if token.kind == Kind::PreprocEndif {
            guards.pop();
        } else if word.starts_with('{') {
            references(word, &mut positional, &mut named);
        } else if token.kind == Kind::StringLiteral {
            // The scan of one reference reads those inside it too.
            let mut read = 0;
            for at in oxabl_preprocessor::string_references(word) {
                if at >= read {
                    read = at + references(&word[at..], &mut positional, &mut named);
                }
            }
        }
    }
    named.retain(|folded: &String, _| {
        !set.contains(folded) && !PREDEFINED.contains(&folded.as_str())
    });
    let named_references = named
        .into_iter()
        .map(|(folded, name)| NamedReference {
            name,
            optional: defaulted.contains(&folded),
        })
        .collect();
    Include {
        path: path.to_string(),
        doc: Comments::alone(text, &tokens).include().map(Box::new),
        positional_arguments: positional.into_iter().collect(),
        named_references,
        defines,
        included_by: Vec::new(),
    }
}

/// The name `x` when `tokens`, after an `&IF`, are `DEFINED(x) = 0 &THEN` or
/// `NOT DEFINED(x) &THEN`, in lower case.
fn default_guard(tokens: &[Token], text: &str) -> Option<String> {
    let mut words = tokens
        .iter()
        .filter(|t| t.kind != Kind::Comment)
        .map(|t| (t.kind, t.slice(text)));
    let (mut kind, mut word) = words.next()?;
    let negated = kind == Kind::Not;
    if negated {
        (kind, word) = words.next()?;
    }
    if kind != Kind::Identifier || !word.eq_ignore_ascii_case("DEFINED") {
        return None;
    }
    if words.next()?.0 != Kind::LeftParen {
        return None;
    }
    let name = words.next()?.1.to_ascii_lowercase();
    if words.next()?.0 != Kind::RightParen {
        return None;
    }
    if !negated && (!matches!(words.next()?.0, Kind::Equals | Kind::Eq) || words.next()?.1 != "0") {
        return None;
    }
    (words.next()?.0 == Kind::PreprocThen).then_some(name)
}

/// Note the arguments that the reference at the start of `text` reads, and
/// those of the references inside it. Gives the length of the reference.
fn references(
    text: &str,
    positional: &mut BTreeSet<u32>,
    named: &mut BTreeMap<String, String>,
) -> usize {
    let mut depth = 0u32;
    // The `{` with no brace after it so far: an argument holds no brace.
    let mut open = None;
    for (at, byte) in text.bytes().enumerate() {
        match byte {
            b'{' => {
                crate::step();
                depth += 1;
                open = Some(at + 1);
            }
            b'}' => {
                if let Some(start) = open.take() {
                    argument(text[start..at].trim(), positional, named);
                }
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return at + 1;
                }
            }
            _ => {}
        }
    }
    text.len()
}

/// Note the argument that `inner`, the text of a reference, reads.
fn argument(inner: &str, positional: &mut BTreeSet<u32>, named: &mut BTreeMap<String, String>) {
    if let Some(name) = inner.strip_prefix('&') {
        let name = name.trim();
        if !name.is_empty() && !name.contains(' ') {
            named
                .entry(name.to_ascii_lowercase())
                .or_insert_with(|| name.to_string());
        }
    } else if let Ok(number) = inner.parse::<u32>()
        && number > 0
    {
        positional.insert(number);
    }
}

fn place(path: &str, text: &str, lines: &SourceMap, at: usize) -> Place {
    let (line, byte_column) = lines.lookup(at);
    let column = text[at + 1 - byte_column..at].chars().count() + 1;
    Place {
        file: path.to_string(),
        line: u32::try_from(line).unwrap_or(u32::MAX),
        column: u32::try_from(column).unwrap_or(u32::MAX),
    }
}
