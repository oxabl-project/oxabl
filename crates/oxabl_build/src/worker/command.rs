//! The worker command template.

use std::borrow::Cow;
use std::collections::BTreeMap;

use super::ScratchTarget;

/// The values a placeholder takes.
pub struct Values<'a> {
    pub program: &'a str,
    pub root: &'a str,
    pub worker: usize,
    pub build: &'a str,
    /// The scratch databases, for the command of a scratch worker; `None` for
    /// every other worker, whose command has no `{db}` and no `{db:<name>}`.
    pub scratch: Option<&'a ScratchTarget>,
}

const PLACEHOLDERS: [&str; 4] = ["program", "root", "worker", "build"];

/// The spelling under which a placeholder is looked up: the name of
/// `{db:<name>}` is a logical database name, matched with ASCII case ignored.
fn folded(name: &str) -> Cow<'_, str> {
    match name.strip_prefix("db:") {
        Some(ldb) => Cow::Owned(format!("db:{}", ldb.to_ascii_lowercase())),
        None => Cow::Borrowed(name),
    }
}

/// Expands one argument. `names` are the placeholders that the command may
/// use; `values` gives their text, or `None` when only the names are checked.
fn expand_arg(
    arg: &str,
    names: &[&str],
    values: Option<&BTreeMap<String, String>>,
) -> Result<String, String> {
    let mut out = String::new();
    let mut rest = arg;
    while let Some(at) = rest.find('{') {
        out.push_str(&rest[..at]);
        rest = &rest[at + 1..];
        if let Some(after) = rest.strip_prefix('{') {
            out.push('{');
            rest = after;
            continue;
        }
        let end = rest.find('}').ok_or_else(|| {
            format!("`{arg}` has a `{{` with no closing `}}`; write `{{{{` for a literal `{{`")
        })?;
        let name = &rest[..end];
        let folded_name = folded(name);
        if !names.iter().any(|known| folded(known) == folded_name) {
            let known: Vec<String> = names.iter().map(|n| format!("{{{n}}}")).collect();
            return Err(format!(
                "`{{{name}}}` is not a placeholder; use {}",
                known.join(", ")
            ));
        }
        if let Some(text) = values.and_then(|values| values.get(folded_name.as_ref())) {
            out.push_str(text);
        }
        rest = &rest[end + 1..];
    }
    out.push_str(rest);
    Ok(out)
}

/// Checks that the command is not empty and uses only known placeholders.
pub fn validate(argv: &[String]) -> Result<(), String> {
    if argv.first().is_none_or(|program| program.is_empty()) {
        return Err("must name a program".into());
    }
    argv.iter()
        .try_for_each(|arg| expand_arg(arg, &PLACEHOLDERS, None).map(|_| ()))
}

/// Checks that `argv` names a program and uses only the placeholders `names`.
pub fn validate_names(argv: &[String], names: &[&str]) -> Result<(), String> {
    if argv.first().is_none_or(|program| program.is_empty()) {
        return Err("must name a program".into());
    }
    argv.iter()
        .try_for_each(|arg| expand_arg(arg, names, None).map(|_| ()))
}

/// The argument list with each placeholder of `values` replaced; any other
/// placeholder is an error.
pub fn expand_values(argv: &[String], values: &[(&str, String)]) -> Result<Vec<String>, String> {
    let map: BTreeMap<String, String> = values
        .iter()
        .map(|(name, text)| (folded(name).into_owned(), text.clone()))
        .collect();
    let names: Vec<&str> = values.iter().map(|(name, _)| *name).collect();
    argv.iter()
        .map(|arg| expand_arg(arg, &names, Some(&map)))
        .collect()
}

/// The argument list with every placeholder replaced. `{db}` is a placeholder
/// only when `values` has one scratch database, and `{db:<name>}` only when it
/// has databases by name.
pub fn expand(argv: &[String], values: &Values<'_>) -> Result<Vec<String>, String> {
    let mut pairs = vec![
        ("program".to_string(), values.program.to_string()),
        ("root".to_string(), values.root.to_string()),
        ("worker".to_string(), values.worker.to_string()),
        ("build".to_string(), values.build.to_string()),
    ];
    match values.scratch {
        Some(ScratchTarget::One { db }) => pairs.push(("db".to_string(), db.clone())),
        Some(ScratchTarget::Named(databases)) => pairs.extend(
            databases
                .iter()
                .map(|database| (format!("db:{}", database.ldb), database.db.clone())),
        ),
        None => {}
    }
    let borrowed: Vec<(&str, String)> = pairs
        .iter()
        .map(|(name, text)| (name.as_str(), text.clone()))
        .collect();
    expand_values(argv, &borrowed)
}
