//! The text scans a rename uses where the semantic model has no site: a word
//! in an inactive branch or in a preprocessor definition, a `LIKE`, a field
//! written by an abbreviation, and a temp-table that leaves the unit. Each one
//! only looks for text that can mean the name, so a rename that finds it
//! refuses.

use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_ast::NodeId;
use oxabl_common::VirtualSpan;
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::{ScopeId, SymbolKind};

use super::holds_word;
use crate::references::file_name;
use crate::{Gap, Navigation};

fn is_word_byte(b: u8) -> bool {
    b.is_ascii_alphanumeric() || matches!(b, b'#' | b'$' | b'%' | b'&' | b'-' | b'_')
}

/// The line of the first preprocessor directive in `text` whose text holds
/// `name`: a definition body (also over continued lines), an `&UNDEFINE`, an
/// AppBuilder block. The conditions of `&IF` are not definitions.
fn definition_holding(text: &str, name: &str) -> Option<usize> {
    let mut continued = false;
    for (at, line) in text.lines().enumerate() {
        let trimmed = line.trim_start();
        let lower = trimmed.get(..7).unwrap_or(trimmed).to_ascii_lowercase();
        let condition = ["&if", "&elseif", "&else", "&endif", "&then"]
            .iter()
            .any(|word| lower.starts_with(word));
        let directive = continued || (trimmed.starts_with('&') && !condition);
        if directive && holds_word(line, name) {
            return Some(at + 1);
        }
        continued = directive && line.trim_end().ends_with('~');
    }
    None
}

/// Whether the name that follows `LIKE` in `rest` has `name` as a part:
/// `LIKE name` or `LIKE table.name`.
fn like_target_holds(rest: &str, name: &str) -> bool {
    let rest = rest.trim_start();
    let bytes = rest.as_bytes();
    let mut end = 0;
    while end < bytes.len() {
        let dotted = bytes[end] == b'.' && bytes.get(end + 1).is_some_and(|b| is_word_byte(*b));
        if !(is_word_byte(bytes[end]) || dotted) {
            break;
        }
        end += 1;
    }
    rest[..end]
        .split('.')
        .any(|part| part.eq_ignore_ascii_case(name))
}

/// Whether `word`, the name of an attribute or a method after a colon, hands
/// the names of a table or a field to other code.
fn hands_over_names(word: &str) -> bool {
    let word = word.to_ascii_lowercase();
    word == "handle"
        || word == "buffer-field"
        || word == "default-buffer-handle"
        || word.starts_with("write-")
        || word.starts_with("read-")
}

impl Navigation<'_, '_> {
    pub(super) fn word_of(&self, token: &Token) -> &str {
        self.expanded
            .text
            .get(token.start as usize..token.end as usize)
            .unwrap_or("")
    }

    /// Whether the expanded text writes `name` as an identifier.
    pub(super) fn writes_identifier(&self, name: &str) -> bool {
        self.parsed().tokens.iter().any(|token| {
            token.kind == Kind::Identifier
                && self
                    .word_of(token)
                    .split(['.', ':'])
                    .any(|part| part.eq_ignore_ascii_case(name))
        })
    }

    /// The file of the first stretch of text in a branch that the preprocessor
    /// does not compile that holds `name`.
    pub(super) fn inactive_holding(&self, name: &str) -> Option<String> {
        let expanded = self.expanded;
        expanded.skipped_text().iter().find_map(|skipped| {
            let text = expanded.skipped_text_of(skipped)?;
            if !holds_word(text, name) {
                return None;
            }
            let path = if skipped.site.file == expanded.root_file() {
                self.root_path()
            } else {
                expanded.file_path(skipped.site.file).map(Path::to_path_buf)
            };
            Some(path.map(|path| file_name(&path)).unwrap_or_default())
        })
    }

    /// The gaps for a preprocessor definition that holds `name`, in the text
    /// of the unit and of each include it read. A `{&define}` that expands the
    /// body writes the name where no rename can change it.
    pub fn rename_definition_gaps(
        &self,
        name: &str,
        source: &str,
        read: &dyn Fn(&Path) -> Option<Arc<str>>,
    ) -> Vec<Gap> {
        let mut found: Vec<(String, usize)> = Vec::new();
        if let Some(line) = definition_holding(source, name) {
            let root = self.root_path().map(|path| file_name(&path));
            found.push((root.unwrap_or_default(), line));
        }
        for path in self.expanded.dependency_paths() {
            let Some(text) = read(path) else { continue };
            if let Some(line) = definition_holding(&text, name) {
                found.push((file_name(path), line));
            }
        }
        found
            .into_iter()
            .map(|(file, line)| {
                Gap::of_referent(format!(
                    "a preprocessor definition in {file}:{line} holds `{name}`: a `{{&...}}` \
                     that expands it writes the name where a rename cannot change it"
                ))
            })
            .collect()
    }

    /// Whether a `LIKE` of the expanded text names `name`.
    pub(super) fn like_names(&self, name: &str) -> bool {
        let text = &self.expanded.text;
        self.parsed()
            .tokens
            .iter()
            .filter(|token| token.kind == Kind::Like)
            .any(|token| like_target_holds(text.get(token.end as usize..).unwrap_or(""), name))
    }

    /// An identifier of the expanded text that is a part of the field `name`
    /// from its start, shorter than it, and that no declaration of the unit
    /// has: a field written by an abbreviation, which the search does not
    /// resolve to the field.
    pub(super) fn abbreviation_of(&self, name: &str) -> Option<String> {
        let symbols = &self.model.semantic.symbols;
        let tokens = self.parsed().tokens;
        let mut declared: Option<HashSet<String>> = None;
        for (at, token) in tokens.iter().enumerate() {
            let word = self.word_of(token);
            if token.kind != Kind::Identifier
                || word.is_empty()
                || word.len() >= name.len()
                || !name.as_bytes()[..word.len()].eq_ignore_ascii_case(word.as_bytes())
                || (at > 0 && tokens[at - 1].kind == Kind::Colon)
            {
                continue;
            }
            let declared = declared.get_or_insert_with(|| {
                symbols
                    .iter()
                    .map(|(_, symbol)| symbol.name.to_string())
                    .collect()
            });
            if !declared.contains(&word.to_ascii_lowercase()) {
                return Some(word.to_string());
            }
        }
        None
    }

    /// A field of the same temp-table as the field `old` whose name is a
    /// prefix of `new_name`, or that starts with it: an abbreviation of one is
    /// then an abbreviation of the other.
    pub(super) fn sibling_field(&self, old: &str, new_name: &str) -> Option<String> {
        let symbols = &self.model.semantic.symbols;
        let (old, new) = (old.to_ascii_lowercase(), new_name.to_ascii_lowercase());
        let fields = || {
            symbols.iter().map(|(_, symbol)| symbol).filter(|symbol| {
                symbol.kind == SymbolKind::Field && symbol.declaration != NodeId::DUMMY
            })
        };
        let tables: Vec<ScopeId> = fields()
            .filter(|symbol| *symbol.name == *old)
            .map(|symbol| symbol.declared_in)
            .collect();
        fields()
            .filter(|symbol| tables.contains(&symbol.declared_in) && *symbol.name != *old)
            .find(|symbol| symbol.name.starts_with(&new) || new.starts_with(&*symbol.name))
            .map(|symbol| symbol.name.to_string())
    }

    /// How a temp-table, a dataset or their fields leave the unit, if the
    /// expanded text shows one: as a parameter, as a handle, or through a
    /// method that reads or writes their names. Other code then reads the
    /// names at run time.
    pub(super) fn leaves_unit(&self) -> Option<String> {
        const DEFINITION: [Kind; 7] = [
            Kind::Define,
            Kind::New,
            Kind::Shared,
            Kind::Global,
            Kind::KwStatic,
            Kind::Public,
            Kind::Private,
        ];
        let tokens = self.parsed().tokens;
        tokens.iter().enumerate().find_map(|(at, token)| {
            let previous = at.checked_sub(1).map(|before| tokens[before].kind);
            let word = self.word_of(token);
            let leaves = match token.kind {
                Kind::TableHandle | Kind::DatasetHandle | Kind::Table => true,
                Kind::Dataset => !previous.is_some_and(|kind| DEFINITION.contains(&kind)),
                _ => previous == Some(Kind::Colon) && hands_over_names(word),
            };
            let colon = if previous == Some(Kind::Colon) {
                ":"
            } else {
                ""
            };
            leaves.then(|| format!("{colon}{word}"))
        })
    }

    /// The names of `FUNCTION name ...` of the expanded text: the definition
    /// and each prototype (`FORWARD`, `IN`, `MAP TO`).
    pub(super) fn function_names(&self, name: &str) -> Vec<VirtualSpan> {
        self.parsed()
            .tokens
            .windows(2)
            .filter(|pair| pair[0].kind == Kind::Function && pair[1].kind == Kind::Identifier)
            .filter(|pair| self.word_of(&pair[1]).eq_ignore_ascii_case(name))
            .map(|pair| VirtualSpan {
                start: pair[1].start,
                end: pair[1].end,
            })
            .collect()
    }

    /// For a cursor on the name of a function prototype, which the semantic
    /// model does not keep: the place of the function's definition, which
    /// names the same function.
    pub(super) fn definition_of_prototype(
        &self,
        file: &Path,
        offset: u32,
    ) -> Option<(PathBuf, u32)> {
        let file = oxabl_index::search::normalize_lexically(file);
        let virt = [Some(offset), offset.checked_sub(1)]
            .into_iter()
            .flatten()
            .find_map(|at| self.expanded_at(&file, at))?;
        let tokens = self.parsed().tokens;
        let at = tokens
            .iter()
            .position(|token| token.start <= virt && virt < token.end)?;
        let named = tokens[at].kind == Kind::Identifier;
        if at == 0 || !named || tokens[at - 1].kind != Kind::Function {
            return None;
        }
        let name = self.word_of(&tokens[at]).to_ascii_lowercase();
        let symbols = &self.model.semantic.symbols;
        let (_, symbol) = symbols.iter().find(|(_, symbol)| {
            symbol.kind == SymbolKind::Function
                && symbol.declaration != NodeId::DUMMY
                && *symbol.name == *name
        })?;
        let target = self.place(symbol.name_span)?;
        Some((target.path, target.span?.start))
    }
}
