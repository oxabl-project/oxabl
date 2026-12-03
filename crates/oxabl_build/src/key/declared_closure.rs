//! The files that a declared include reads through includes of its own.
//!
//! A declaration names the files that an encrypted file reads. A file that is
//! not encrypted reads more files through its own `{name}` references, and
//! oxabl can read those: they belong in the key too. The scan is
//! deliberately small. A reference with arguments, a preprocessor name, a
//! name that is computed, a name that leaves the workspace, or a file that no
//! workspace directory of the PROPATH holds is a fact that the text of the
//! file does not settle, and the caller takes the tree of the PROPATH.

use rustc_hash::FxHashSet;

use crate::paths::PathMap;

/// Words that make a text depend on the file that includes it.
const CONTEXT_WORDS: [&[u8]; 2] = [b"&global", b"defined("];

/// What one entry of a PROPATH is, for the search of an include name.
enum Place<'a> {
    /// A directory below the workspace root.
    Directory(&'a str),
    /// `$OUT`: it holds r-code, which no include name reaches.
    Output,
    /// Anything else (`$DLC`, a library, an absolute directory): it may hold
    /// the file, and this scan cannot say.
    Elsewhere,
}

fn place(entry: &str) -> Place<'_> {
    match entry {
        "$OUT" => Place::Output,
        _ if crate::paths::windows::is_library_or_absolute(entry) => Place::Elsewhere,
        _ => Place::Directory(entry),
    }
}

/// The names of the include references in `text`, or why the text depends on
/// the file that includes it.
fn references(text: &[u8]) -> Result<Vec<String>, String> {
    let lower = text.to_ascii_lowercase();
    for word in CONTEXT_WORDS {
        if lower.windows(word.len()).any(|window| window == word) {
            return Err(format!(
                "it uses `{}`, which depends on the file that includes it",
                String::from_utf8_lossy(word)
            ));
        }
    }
    let mut names = Vec::new();
    let mut at = 0;
    while let Some(open) = text[at..].iter().position(|byte| *byte == b'{') {
        let start = at + open + 1;
        let Some(length) = text[start..].iter().position(|byte| *byte == b'}') else {
            return Err("it has a `{` with no `}`".to_string());
        };
        let inside = &text[start..start + length];
        let simple = !inside.is_empty()
            && !inside[0].is_ascii_digit()
            && inside
                .iter()
                .all(|byte| byte.is_ascii_alphanumeric() || b"_-./".contains(byte));
        if !simple {
            return Err(format!(
                "its reference `{{{}}}` has arguments, is a name or is computed",
                String::from_utf8_lossy(inside)
            ));
        }
        names.push(String::from_utf8_lossy(inside).into_owned());
        at = start + length + 1;
    }
    Ok(names)
}

/// The workspace file that the include name `name` reaches first on `propath`
/// (root-relative), or why oxabl cannot say.
fn resolve(paths: &PathMap, propath: &[String], name: &str) -> Result<String, String> {
    if crate::paths::windows::is_absolute(name) || name.split('/').any(|part| part == "..") {
        return Err(format!("the include name {name} can leave the workspace"));
    }
    for entry in propath {
        match place(entry) {
            Place::Output => {}
            Place::Elsewhere => {
                return Err(format!(
                    "the include {name} could be in {entry}, before the workspace holds it"
                ));
            }
            Place::Directory(directory) => {
                let candidate = match directory {
                    "." | "" => name.to_string(),
                    _ => format!("{directory}/{name}"),
                };
                if paths.absolute(&candidate).is_file() {
                    return Ok(candidate);
                }
            }
        }
    }
    Err(format!(
        "no workspace directory of the PROPATH holds {name}"
    ))
}

/// The files below `file` through include references, root-relative and
/// sorted, without `file`. A file that is not there, or lies under `$`, has
/// none. A file for which `looks_encrypted` says yes is in the list and is not
/// read: its reads are the business of its own declaration.
pub fn closure(
    paths: &PathMap,
    propath: &[String],
    file: &str,
    looks_encrypted: &mut dyn FnMut(&str) -> bool,
) -> Result<Vec<String>, String> {
    let mut seen: FxHashSet<String> = FxHashSet::default();
    seen.insert(file.to_string());
    let mut pending = vec![file.to_string()];
    let mut found: Vec<String> = Vec::new();
    while let Some(path) = pending.pop() {
        if path.starts_with('$') || (path != file && looks_encrypted(&path)) {
            continue;
        }
        let absolute = paths.absolute(&path);
        if !absolute.is_file() {
            continue;
        }
        let text =
            std::fs::read(&absolute).map_err(|error| format!("{path} cannot be read: {error}"))?;
        for name in references(&text).map_err(|why| format!("{path}: {why}"))? {
            let target = resolve(paths, propath, &name).map_err(|why| format!("{path}: {why}"))?;
            if seen.insert(target.clone()) {
                found.push(target.clone());
                pending.push(target);
            }
        }
    }
    found.sort();
    Ok(found)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn names(text: &str) -> Result<Vec<String>, String> {
        references(text.as_bytes())
    }

    #[test]
    fn plain_references_are_names_and_anything_else_is_context() {
        assert_eq!(
            names("{inc/a.i}\nDEF VAR x AS INT.\n{b.i}").unwrap(),
            ["inc/a.i", "b.i"]
        );
        assert_eq!(names("no references").unwrap(), Vec::<String>::new());
        for text in [
            "{inc/a.i arg}",
            "{1}",
            "{&name}",
            "{inc/{1}.i}",
            "{open",
            "{}",
            "{\"a.i\"}",
            "&GLOBAL-DEFINE x 1",
            "&IF DEFINED(x) &THEN",
        ] {
            assert!(names(text).is_err(), "{text}");
        }
    }
}
