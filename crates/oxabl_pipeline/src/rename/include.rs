//! What a rename reads of the includes of a unit that the references search
//! does not: an include that the unit expands more than once, and the includes
//! of a branch that the preprocessor does not compile now.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use super::holds_word;
use crate::references::file_name;
use crate::{Gap, Navigation, UnitReferences};

/// How many include files a scan of the includes of a branch reads, and how
/// deep it follows them. Past either, the scan refuses.
const MAX_FILES: usize = 64;
const MAX_DEPTH: usize = 4;

/// The names of the include references (`{name.i}`, `{name.i args}`) in
/// `text`, and whether one is named by a preprocessor value (`{{&x}.i}`). A
/// `{&name}` or `{1}` is text or an argument, not an include.
fn include_references(text: &str) -> (Vec<String>, bool) {
    let mut names = Vec::new();
    let mut computed = false;
    let mut at = 0;
    while let Some(open) = text[at..].find('{').map(|found| found + at) {
        let rest = &text[open + 1..];
        let end = rest.find('}').unwrap_or(rest.len());
        let first = rest[..end].split_whitespace().next().unwrap_or("");
        if first.contains('{') {
            computed = true;
        } else if !(first.is_empty()
            || first.starts_with(['*', '&'])
            || first.chars().all(|c| c.is_ascii_digit()))
        {
            names.push(first.to_string());
        }
        at = open + 1;
    }
    (names, computed)
}

impl Navigation<'_, '_> {
    /// The first include file with a place in `found` that this unit expands
    /// more than once, and how many times: each expansion can bind the name to
    /// another declaration, and one edit changes all of them.
    pub(super) fn repeated_include(&self, found: &UnitReferences) -> Option<(String, usize)> {
        let expansions = self.expanded.include_expansions();
        found.occurrences.iter().find_map(|occurrence| {
            let path = &occurrence.place.path;
            let times = expansions
                .iter()
                .filter(|include| include.path == path.as_path())
                .count();
            (times > 1).then(|| (file_name(path), times))
        })
    }

    /// The gaps for the includes of a branch that the preprocessor does not
    /// compile now: another set of values includes them, so a place there
    /// that writes `old` or `new` is read with the new meaning.
    pub fn rename_inactive_gaps(
        &self,
        names: &[&str],
        source: &str,
        read: &dyn Fn(&Path) -> Option<Arc<str>>,
    ) -> Vec<Gap> {
        let Some(root) = self.root_path() else {
            return Vec::new();
        };
        let mut reasons: Vec<String> = Vec::new();
        let mut seen: Vec<PathBuf> = Vec::new();
        let mut queue: Vec<(String, usize)> = Vec::new();
        for skipped in self.expanded.skipped_includes() {
            if skipped.computed_name || skipped.name.contains('{') {
                reasons.push(
                    "an include in a branch that the preprocessor does not compile now is \
                     named by a preprocessor value: oxabl cannot read it"
                        .to_string(),
                );
                continue;
            }
            let first = skipped.name.split_whitespace().next().unwrap_or("");
            queue.push((first.trim_matches(['"', '\'']).to_string(), 1));
        }
        let search = self.run.config().include_paths_for(Some(&root), source);
        let base = root.parent().map(Path::to_path_buf);
        while let Some((name, depth)) = queue.pop() {
            let found = base
                .iter()
                .chain(search.iter())
                .map(|dir| dir.join(&name))
                .find_map(|path| read(&path).map(|text| (path, text)));
            let Some((path, text)) = found else {
                reasons.push(format!(
                    "the include `{name}` of a branch that the preprocessor does not compile \
                     now is not found: oxabl cannot read it"
                ));
                continue;
            };
            if seen.contains(&path) {
                continue;
            }
            if seen.len() >= MAX_FILES || depth > MAX_DEPTH {
                reasons.push(
                    "the includes of a branch that the preprocessor does not compile now nest \
                     too deep for oxabl to read"
                        .to_string(),
                );
                continue;
            }
            seen.push(path.clone());
            if let Some(word) = names.iter().find(|word| holds_word(&text, word)) {
                reasons.push(format!(
                    "`{word}` is written in {}, which a branch that the preprocessor does not \
                     compile now includes: another set of preprocessor values compiles it",
                    file_name(&path)
                ));
            }
            let (inner, computed) = include_references(&text);
            if computed {
                reasons.push(format!(
                    "{} names an include by a preprocessor value: oxabl cannot read it",
                    file_name(&path)
                ));
            }
            queue.extend(inner.into_iter().map(|inner| (inner, depth + 1)));
        }
        reasons.sort();
        reasons.dedup();
        reasons
            .into_iter()
            .map(|reason| Gap::in_unit(reason, root.clone()))
            .collect()
    }
}
