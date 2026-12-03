//! Turn the reflection dump into `resources/progress_builtin_reflected.json`
//! (`docs/design/builtin-catalog.md`, "The dump" and "The catalog").
//!
//! The import needs no OpenEdge. A dump that does not read writes no file and
//! the message names its line. The same dump gives the same bytes, and so
//! does a dump with the lines of one type in another order.

mod dump;
mod generic;
mod write;

pub(crate) use dump::MAX_DUMP_BYTES;
use dump::{Form, Group, Outcome, Reflected, base_of, fail, fold};
use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};

/// The catalog, relative to the workspace root.
pub const CATALOG_PATH: &str = "resources/progress_builtin_reflected.json";

const MAX_TYPE_PARAMS: usize = 3;

pub fn run_builtin_catalog(args: &[String]) -> Result<(), String> {
    let mut dump_path = None;
    let mut out_path = PathBuf::from(CATALOG_PATH);
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--out" => {
                i += 1;
                out_path = PathBuf::from(args.get(i).ok_or("`--out` needs a value")?);
            }
            other if other.starts_with("--") => return Err(format!("unknown option `{other}`")),
            other if dump_path.is_none() => dump_path = Some(PathBuf::from(other)),
            other => return Err(format!("a second dump `{other}`")),
        }
        i += 1;
    }
    let dump_path = dump_path.ok_or("needs the path of the dump")?;
    let text = fs::read_to_string(&dump_path)
        .map_err(|e| format!("reading {}: {e}", dump_path.display()))?;
    let out = crate::progress_docs::workspace_root().join(&out_path);
    import(&text, &dump_path.display().to_string(), &out)
}

/// Check a dump of the runtime without writing a catalog. The message names the line.
pub(crate) fn check_dump(text: &str) -> Result<(), String> {
    dump::read(text).map(|_| ())
}

/// Write the catalog of `text` to `out`. `label` names the dump in a message. A dump that does
/// not read writes no file.
pub(crate) fn import(text: &str, label: &str, out: &Path) -> Result<(), String> {
    let catalog = build(text).map_err(|e| format!("{label}: {e}"))?;
    fs::write(out, &catalog.text).map_err(|e| format!("writing {}: {e}", out.display()))?;
    eprintln!(
        "wrote {} ({} types, {} not loaded)",
        out.display(),
        catalog.loaded,
        catalog.not_loaded
    );
    Ok(())
}

struct Catalog {
    text: String,
    loaded: usize,
    not_loaded: usize,
}

/// One type of the catalog before it is written.
struct Entry {
    line: usize,
    name: String,
    source: Source,
}

enum Source {
    NotLoaded(u32),
    Loaded {
        reflected: Box<Reflected>,
        documented: bool,
        type_params: Vec<String>,
    },
}

fn build(text: &str) -> Result<Catalog, String> {
    let dump = dump::read(text)?;
    let entries = collect(&dump.groups)?;
    let mut names: HashMap<String, String> = HashMap::with_capacity(entries.len());
    for entry in &entries {
        if names
            .insert(fold(&entry.name), entry.name.clone())
            .is_some()
        {
            return fail(
                entry.line,
                format!("the type `{}` is reflected twice", entry.name),
            );
        }
    }
    let mut rendered: Vec<(String, String)> = Vec::with_capacity(entries.len());
    let mut not_loaded = 0;
    for entry in &entries {
        let text = match &entry.source {
            Source::NotLoaded(number) => {
                not_loaded += 1;
                write::not_loaded_text(&entry.name, *number)?
            }
            Source::Loaded {
                reflected,
                documented,
                type_params,
            } => {
                let ctx = write::Context {
                    names: &names,
                    type_params,
                };
                write::type_text(&ctx, *documented, reflected)?
            }
        };
        rendered.push((fold(&entry.name), text));
    }
    rendered.sort();
    let texts: Vec<String> = rendered.into_iter().map(|(_, text)| text).collect();
    Ok(Catalog {
        text: write::file_text(&dump.openedge, &dump.proversion, &texts)?,
        loaded: entries.len() - not_loaded,
        not_loaded,
    })
}

type ClosedRuns<'a> = HashMap<(String, Form), &'a Group>;

/// The entries of the catalog, from the groups of the dump. The closed runs
/// of a generic type join its bare run.
fn collect(groups: &[Group]) -> Result<Vec<Entry>, String> {
    let mut closed: ClosedRuns = HashMap::new();
    for group in groups
        .iter()
        .filter(|g| matches!(g.form, Form::ClosedA | Form::ClosedB))
    {
        let key = (fold(base_of(&group.requested)), group.form);
        if closed.insert(key, group).is_some() {
            return fail(
                group.line,
                format!("`{}` has a closed run twice", group.requested),
            );
        }
    }
    let mut used = HashSet::new();
    let mut entries = Vec::with_capacity(groups.len());
    for group in groups {
        match group.form {
            Form::ClosedA | Form::ClosedB => {}
            Form::Bare => entries.push(generic_entry(group, &closed, &mut used)?),
            Form::Plain | Form::Closure => entries.push(plain_entry(group)?),
        }
    }
    for group in groups
        .iter()
        .filter(|g| matches!(g.form, Form::ClosedA | Form::ClosedB))
    {
        if !used.contains(&(fold(base_of(&group.requested)), group.form)) {
            return fail(
                group.line,
                format!("`{}` has a closed run and no bare run", group.requested),
            );
        }
    }
    Ok(entries)
}

fn plain_entry(group: &Group) -> Result<Entry, String> {
    if group.requested.contains('<') {
        return fail(
            group.line,
            "a plain request names type parameters: use the form `bare`",
        );
    }
    let line = group.outcome.line;
    let name = group.requested.clone();
    let source = match &group.outcome.value {
        Outcome::NotLoaded(number) => Source::NotLoaded(*number),
        Outcome::Loaded(reflected) => {
            check_name(reflected, &name)?;
            if reflected.flags.generic {
                return fail(
                    line,
                    format!("`{name}` is generic: ask for it with the form `bare`"),
                );
            }
            if !reflected.name_args.is_empty() {
                return fail(line, "the name of a plain type has type arguments");
            }
            Source::Loaded {
                reflected: reflected.clone(),
                documented: group.form == Form::Plain,
                type_params: Vec::new(),
            }
        }
    };
    let name = reflected_name(&group.outcome.value).unwrap_or(name);
    Ok(Entry { line, name, source })
}

fn generic_entry(
    group: &Group,
    closed: &ClosedRuns,
    used: &mut HashSet<(String, Form)>,
) -> Result<Entry, String> {
    let type_params = type_params(group)?;
    let base = base_of(&group.requested).to_string();
    let key = |form| (fold(&base), form);
    let runs = [Form::ClosedA, Form::ClosedB].map(|form| closed.get(&key(form)).copied());
    used.insert(key(Form::ClosedA));
    used.insert(key(Form::ClosedB));
    let line = group.outcome.line;
    let Outcome::Loaded(bare) = &group.outcome.value else {
        for run in runs.into_iter().flatten() {
            if matches!(run.outcome.value, Outcome::Loaded(_)) {
                return fail(
                    run.line,
                    format!("`{base}` does not load but its closed run does"),
                );
            }
        }
        let Outcome::NotLoaded(number) = &group.outcome.value else {
            unreachable!("the other outcome is handled above");
        };
        return Ok(Entry {
            line,
            name: base,
            source: Source::NotLoaded(*number),
        });
    };
    check_name(bare, &base)?;
    if !bare.flags.generic {
        return fail(
            line,
            format!("`{base}` is not generic, but it has type parameters"),
        );
    }
    let [Some(run_a), Some(run_b)] = runs else {
        return fail(
            group.line,
            format!("`{base}` has no closed run A or no closed run B"),
        );
    };
    let (Outcome::Loaded(a), Outcome::Loaded(b)) = (&run_a.outcome.value, &run_b.outcome.value)
    else {
        return fail(
            group.line,
            format!("a closed run of `{base}` does not load"),
        );
    };
    let merged = generic::combine(bare, a, b, type_params.len())?;
    Ok(Entry {
        line,
        name: reflected_name(&group.outcome.value).unwrap_or(base),
        source: Source::Loaded {
            reflected: Box::new(merged),
            documented: true,
            type_params,
        },
    })
}

/// The spelling of the type that the runtime gives, which the catalog keeps.
fn reflected_name(outcome: &Outcome) -> Option<String> {
    match outcome {
        Outcome::Loaded(reflected) => Some(reflected.name.clone()),
        Outcome::NotLoaded(_) => None,
    }
}

fn check_name(reflected: &Reflected, requested: &str) -> Result<(), String> {
    if fold(&reflected.name) == fold(requested) {
        return Ok(());
    }
    fail(
        reflected.line,
        format!(
            "TYPE `{}` answers the request for `{requested}`",
            reflected.name
        ),
    )
}

/// The documented parameters of a generic request: `Name<K,V>`.
fn type_params(group: &Group) -> Result<Vec<String>, String> {
    let line = group.line;
    let requested = &group.requested;
    let inner = requested
        .split_once('<')
        .and_then(|(_, rest)| rest.strip_suffix('>'))
        .ok_or_else(|| format!("line {line}: `{requested}` has no `<parameters>`"))?;
    let names: Vec<String> = inner.split(',').map(str::to_string).collect();
    if names.len() > MAX_TYPE_PARAMS {
        return fail(
            line,
            format!("`{requested}` has more than {MAX_TYPE_PARAMS} type parameters"),
        );
    }
    if names
        .iter()
        .any(|name| name.is_empty() || name.contains(['<', '>']))
    {
        return fail(
            line,
            format!("`{requested}` has a type parameter that is not a name"),
        );
    }
    Ok(names)
}
