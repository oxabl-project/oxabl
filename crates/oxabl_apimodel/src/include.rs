//! An include file as an item: what it reads and defines, from its own tokens.

use std::collections::{BTreeMap, BTreeSet};

use oxabl_common::SourceMap;
use oxabl_lexer::{Kind, tokenize};

use crate::model::{Define, DefineScope, Include, Place};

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
    let mut defined = BTreeSet::new();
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
                defined.insert(name.to_ascii_lowercase());
                defines.push(Define {
                    name: name.to_string(),
                    scope,
                    place: place(path, text, &lines, token.start as usize),
                });
            }
        } else if word.starts_with('{') {
            references(word, &mut positional, &mut named);
        } else if token.kind == Kind::StringLiteral {
            for at in oxabl_preprocessor::string_references(word) {
                references(&word[at..], &mut positional, &mut named);
            }
        }
    }
    named.retain(|folded: &String, _| {
        !defined.contains(folded) && !PREDEFINED.contains(&folded.as_str())
    });
    Include {
        path: path.to_string(),
        positional_arguments: positional.into_iter().collect(),
        named_references: named.into_values().collect(),
        defines,
        included_by: Vec::new(),
    }
}

/// Note the arguments that the reference at the start of `text` reads, and
/// those of the references inside it.
fn references(text: &str, positional: &mut BTreeSet<u32>, named: &mut BTreeMap<String, String>) {
    let bytes = text.as_bytes();
    let mut depth = 0u32;
    for (at, byte) in bytes.iter().enumerate() {
        match byte {
            b'{' => {
                depth += 1;
                let rest = &text[at + 1..];
                let Some(end) = rest.find('}') else {
                    continue;
                };
                let inner = rest[..end].trim();
                if let Some(name) = inner.strip_prefix('&') {
                    let name = name.trim();
                    if !name.is_empty() && !name.contains(['{', ' ']) {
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
            b'}' => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    break;
                }
            }
            _ => {}
        }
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
