//! Turn the reflection dump into `resources/progress_builtin_reflected.json`
//! (`docs/design/builtin-catalog.md`, "The dump" and "The catalog").
//!
//! The import needs no OpenEdge. It keeps the documented surface only: a member stays when a
//! page of the crawl lists its name on the type or on a supertype (`filter`). A dump that does
//! not read writes no file and the message names its line. The same dump and crawl give the same
//! bytes, and so does a dump with the lines of one type in another order.

mod dump;
mod filter;
mod generic;
mod merge;
mod write;

pub(crate) use dump::MAX_DUMP_BYTES;
use dump::{Form, Group, Outcome, Reflected, base_of, fail, fold};
use filter::{Dropped, Filtered, Pages};
use oxabl_codegen::is_net_name;
use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};

/// The catalog, relative to the workspace root.
pub const CATALOG_PATH: &str = "resources/progress_builtin_reflected.json";

const MAX_TYPE_PARAMS: usize = 3;

pub fn run_builtin_catalog(args: &[String]) -> Result<(), String> {
    let mut dump_path = None;
    let mut out_path = PathBuf::from(CATALOG_PATH);
    let mut crawl_path = PathBuf::from(crate::progress_docs::BUILTIN_CLASSES_JSON);
    let mut source = None;
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--out" => {
                i += 1;
                out_path = PathBuf::from(args.get(i).ok_or("`--out` needs a value")?);
            }
            "--crawl" => {
                i += 1;
                crawl_path = PathBuf::from(args.get(i).ok_or("`--crawl` needs a value")?);
            }
            "--source" => {
                i += 1;
                source = Some(args.get(i).ok_or("`--source` needs a value")?.as_str());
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
    let root = crate::progress_docs::workspace_root();
    import_with(
        &text,
        &dump_path.display().to_string(),
        &root.join(&out_path),
        &root.join(&crawl_path),
        source,
    )
}

/// Check a dump of the runtime without writing a catalog. The message names the line.
pub(crate) fn check_dump(text: &str) -> Result<(), String> {
    dump::read(text).map(|_| ())
}

/// Write the catalog of `text` to `out`, filtered by the committed crawl. `label` names the dump
/// in a message. A dump that does not read writes no file.
pub(crate) fn import(text: &str, label: &str, out: &Path) -> Result<(), String> {
    let crawl =
        crate::progress_docs::workspace_root().join(crate::progress_docs::BUILTIN_CLASSES_JSON);
    import_with(text, label, out, &crawl, None)
}

fn import_with(
    text: &str,
    label: &str,
    out: &Path,
    crawl: &Path,
    source: Option<&str>,
) -> Result<(), String> {
    if let Some(name) = source.filter(|name| !is_source_name(name)) {
        return Err(format!(
            "the source `{name}` is not a word of letters, digits and `-`"
        ));
    }
    let pages = Pages::read(crawl)?;
    let catalog = build(text, &pages, source).map_err(|e| format!("{label}: {e}"))?;
    let old = match fs::read_to_string(out) {
        Ok(text) => Some(merge::read(&text)),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
        Err(e) => return Err(format!("reading {}: {e}", out.display())),
    };
    let old = old
        .transpose()
        .map_err(|e| format!("{}: {e}", out.display()))?;
    let document = match (source, old) {
        (Some(name), Some(old)) => old.add_source(catalog.document, name)?,
        (Some(name), None) => {
            return Err(format!(
                "`--source {name}` adds to a catalog, and {} does not exist",
                out.display()
            ));
        }
        (None, Some(old)) => catalog.document.keep_sources(old)?,
        (None, None) => catalog.document,
    };
    let loaded = document.types.iter().filter(|t| t.is_loaded()).count();
    let not_loaded = document.types.len() - loaded;
    fs::write(out, document.text()?).map_err(|e| format!("writing {}: {e}", out.display()))?;
    eprintln!(
        "wrote {} ({loaded} types, {not_loaded} not loaded)",
        out.display(),
    );
    println!(
        "dropped {} public or protected members that no page lists and {} private or package \
         members; {} of {} types are not complete",
        catalog.dropped.unlisted, catalog.dropped.hidden, catalog.incomplete, catalog.total,
    );
    Ok(())
}

/// A name that the catalog and the messages can hold as it is.
fn is_source_name(name: &str) -> bool {
    !name.is_empty() && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '-')
}

/// The catalog of one dump.
struct Catalog {
    document: merge::Document,
    total: usize,
    dropped: Dropped,
    incomplete: usize,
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

fn build(text: &str, pages: &Pages, source: Option<&str>) -> Result<Catalog, String> {
    let dump = dump::read(text)?;
    let entries = collect(&dump.groups)?;
    let mut names: HashMap<String, String> = HashMap::with_capacity(entries.len());
    let mut slots: HashMap<String, usize> = HashMap::with_capacity(entries.len());
    for (slot, entry) in entries.iter().enumerate() {
        let folded = fold(&entry.name);
        if names.insert(folded.clone(), entry.name.clone()).is_some() {
            return fail(
                entry.line,
                format!("the type `{}` is reflected twice", entry.name),
            );
        }
        slots.insert(folded, slot);
    }
    let kept = filter_all(&entries, &slots, pages);
    let complete = completeness(&entries, &slots, &kept);
    let mut types = Vec::with_capacity(entries.len());
    let tried: Vec<String> = source.iter().map(|name| name.to_string()).collect();
    let mut dropped = Dropped::default();
    for (slot, entry) in entries.iter().enumerate() {
        let text = match (&entry.source, &kept[slot]) {
            (Source::NotLoaded(number), _) => write::not_loaded_text(&entry.name, *number, &tried)?,
            (Source::Loaded { type_params, .. }, Some(kept)) => {
                dropped.unlisted += kept.filtered.dropped.unlisted;
                dropped.hidden += kept.filtered.dropped.hidden;
                let ctx = write::Context {
                    names: &names,
                    type_params,
                    source,
                };
                let head = write::Head {
                    documented: kept.documented,
                    complete: complete[slot],
                };
                write::type_text(&ctx, head, &kept.filtered.reflected)?
            }
            (Source::Loaded { .. }, None) => unreachable!("every loaded type is filtered"),
        };
        types.push(merge::Chunk::new(text)?);
    }
    let release = merge::Release {
        openedge: dump.openedge.clone(),
        proversion: dump.proversion.clone(),
    };
    Ok(Catalog {
        document: merge::Document {
            openedge: dump.openedge,
            proversion: dump.proversion,
            sources: source
                .map(|name| (name.to_string(), release))
                .into_iter()
                .collect(),
            types,
        },
        total: entries.len(),
        dropped,
        incomplete: complete.iter().filter(|done| !**done).count(),
    })
}

/// A loaded type after the filter.
struct Kept {
    /// The dump asked for it by its documented name and the crawl has its page.
    documented: bool,
    filtered: Filtered,
}

/// Filter each loaded type. A type that does not load gives `None`.
fn filter_all(
    entries: &[Entry],
    slots: &HashMap<String, usize>,
    pages: &Pages,
) -> Vec<Option<Kept>> {
    entries
        .iter()
        .enumerate()
        .map(|(slot, entry)| {
            let Source::Loaded {
                reflected,
                documented,
                ..
            } = &entry.source
            else {
                return None;
            };
            let own = pages.page(&fold(&entry.name)).filter(|_| *documented);
            let above: Vec<_> = supertypes(entries, slots, slot)
                .into_iter()
                .filter_map(|above| pages.page(&fold(&entries[above].name)))
                .collect();
            Some(Kept {
                documented: own.is_some(),
                filtered: filter::filter(reflected, own, &above),
            })
        })
        .collect()
}

/// The slots of the supertypes of the type in `slot`, transitive, each once. A supertype that is
/// not in the catalog is not here: the writer refuses such a name.
fn supertypes(entries: &[Entry], slots: &HashMap<String, usize>, slot: usize) -> Vec<usize> {
    let mut found: Vec<usize> = Vec::new();
    let mut pending = vec![slot];
    // Each slot enters `found` once, so the walk ends within `entries.len()` steps.
    while let Some(current) = pending.pop() {
        let Source::Loaded { reflected, .. } = &entries[current].source else {
            continue;
        };
        for name in filter::direct_supertypes(reflected) {
            if let Some(&above) = slots.get(&name)
                && above != slot
                && !found.contains(&above)
            {
                found.push(above);
                pending.push(above);
            }
        }
    }
    assert!(found.len() < entries.len().max(1));
    found
}

/// `complete` for each type: the type and every type its surface reaches load, have a page,
/// lost no public or protected member to the filter and have no .NET supertype. Then an absence finding never comes from a
/// member that the catalog does not ship.
fn completeness(
    entries: &[Entry],
    slots: &HashMap<String, usize>,
    kept: &[Option<Kept>],
) -> Vec<bool> {
    let clean: Vec<bool> = kept
        .iter()
        .map(|kept| {
            kept.as_ref().is_some_and(|kept| {
                let net = filter::direct_supertypes(&kept.filtered.reflected)
                    .iter()
                    .any(|name| is_net_name(name));
                kept.documented && kept.filtered.dropped.unlisted == 0 && !net
            })
        })
        .collect();
    (0..entries.len())
        .map(|slot| {
            clean[slot]
                && supertypes(entries, slots, slot)
                    .into_iter()
                    .all(|above| clean[above])
        })
        .collect()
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
