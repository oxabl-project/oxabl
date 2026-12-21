//! The worker command template.

use std::collections::BTreeMap;

/// The values a placeholder takes.
pub struct Values<'a> {
    pub program: &'a str,
    pub root: &'a str,
    pub worker: usize,
    pub build: &'a str,
    /// The scratch database path, for the command of a scratch worker; `None`
    /// for every other worker, whose command has no `{db}`.
    pub db: Option<&'a str>,
}

const PLACEHOLDERS: [&str; 4] = ["program", "root", "worker", "build"];

/// Expands one argument. `names` are the placeholders that the command may
/// use; `values` gives their text, or `None` when only the names are checked.
fn expand_arg(
    arg: &str,
    names: &[&str],
    values: Option<&BTreeMap<&str, String>>,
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
        if !names.contains(&name) {
            let known: Vec<String> = names.iter().map(|n| format!("{{{n}}}")).collect();
            return Err(format!(
                "`{{{name}}}` is not a placeholder; use {}",
                known.join(", ")
            ));
        }
        if let Some(text) = values.and_then(|values| values.get(name)) {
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
    let map: BTreeMap<&str, String> = values.iter().cloned().collect();
    let names: Vec<&str> = values.iter().map(|(name, _)| *name).collect();
    argv.iter()
        .map(|arg| expand_arg(arg, &names, Some(&map)))
        .collect()
}

/// The argument list with every placeholder replaced. `{db}` is a placeholder
/// only when `values` has a scratch database.
pub fn expand(argv: &[String], values: &Values<'_>) -> Result<Vec<String>, String> {
    let mut map = BTreeMap::from([
        ("program", values.program.to_string()),
        ("root", values.root.to_string()),
        ("worker", values.worker.to_string()),
        ("build", values.build.to_string()),
    ]);
    let mut names = PLACEHOLDERS.to_vec();
    if let Some(db) = values.db {
        map.insert("db", db.to_string());
        names.push("db");
    }
    argv.iter()
        .map(|arg| expand_arg(arg, &names, Some(&map)))
        .collect()
}
