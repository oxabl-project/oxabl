//! `oxabl db down` and `oxabl db list`
//! (`docs/design/build-tool/test-databases.md`).

use std::process::ExitCode;

use oxabl_build::error::BuildError;

use super::store::{Name, Place, State, Store, foreign};
use super::up::{exit, project};

#[derive(clap::Args)]
pub struct Args {
    /// The name that `oxabl db up` took (default: `default`).
    #[arg(conflicts_with = "all")]
    name: Option<String>,
    /// Remove every set of databases that `oxabl db up` made.
    #[arg(long)]
    all: bool,
    #[command(flatten)]
    place: Place,
}

#[derive(clap::Args)]
pub struct ListArgs {
    /// Print one JSON object with the list `databases`.
    #[arg(long)]
    json: bool,
    #[command(flatten)]
    place: Place,
}

/// What a removal of one name did.
enum Removed {
    Yes,
    Nothing,
    /// `up` did not make it: why.
    Foreign(String),
}

pub(super) fn run(args: &Args) -> ExitCode {
    exit(down(args))
}

fn down(args: &Args) -> Result<ExitCode, BuildError> {
    let name = Name::parse(args.name.as_deref().unwrap_or("default"))?;
    let store = Store::open(&args.place.open()?)?;
    if args.all {
        return down_all(&store);
    }
    match remove(&store, &name)? {
        Removed::Yes => println!("removed the databases of `{}`", name.0),
        Removed::Nothing => eprintln!("note: nothing to remove for `{}`", name.0),
        Removed::Foreign(why) => return Err(foreign(&store.dir(&name), &why)),
    }
    Ok(ExitCode::SUCCESS)
}

/// Each name that can be removed is removed; one that is in use does not stop
/// the rest.
fn down_all(store: &Store) -> Result<ExitCode, BuildError> {
    let mut code = 0;
    let mut count = 0_usize;
    for name in store.names()? {
        match remove(store, &name) {
            Ok(Removed::Yes) => {
                println!("removed the databases of `{}`", name.0);
                count += 1;
            }
            Ok(Removed::Nothing) => {}
            Ok(Removed::Foreign(why)) => {
                eprintln!("note: left {}, which {why}", store.dir(&name).display());
            }
            Err(error) => {
                eprintln!("error: {error}");
                code = code.max(error.exit_code());
            }
        }
    }
    if count == 0 && code == 0 {
        eprintln!("note: nothing to remove");
    }
    Ok(ExitCode::from(code))
}

fn remove(store: &Store, name: &Name) -> Result<Removed, BuildError> {
    if !store.exists() {
        return Ok(Removed::Nothing);
    }
    let _lock = store.lock(name)?;
    Ok(match store.state(name)? {
        State::Absent => Removed::Nothing,
        State::Empty => Removed::Foreign("is an empty directory".into()),
        State::Foreign(why) => Removed::Foreign(why),
        State::Unfinished | State::Finished(_) => {
            store.remove(name)?;
            Removed::Yes
        }
    })
}

pub(super) fn list(args: &ListArgs) -> ExitCode {
    exit(listing(args))
}

#[derive(serde::Serialize)]
struct Entry {
    name: String,
    directory: String,
    finished: bool,
    databases: Vec<String>,
    /// Whether the schema files differ from the loaded ones; `None` when they
    /// cannot be read, or for an unfinished directory.
    changed: Option<bool>,
}

fn listing(args: &ListArgs) -> Result<ExitCode, BuildError> {
    let workspace = args.place.open()?;
    let store = Store::open(&workspace)?;
    // Read once, and only when there is something to compare it with.
    let mut current: Option<Option<String>> = None;
    let mut digest = || {
        current
            .get_or_insert_with(|| match project(&workspace) {
                Ok(project) => Some(project.digest),
                Err(error) => {
                    eprintln!("warning: cannot compare with the schema files: {error}");
                    None
                }
            })
            .clone()
    };
    let mut found = Vec::new();
    for name in store.names()? {
        let (finished, databases, changed) = match store.state(&name)? {
            State::Unfinished => (false, Vec::new(), None),
            State::Finished(record) => {
                let changed = digest().map(|digest| digest != record.schema);
                let ldbs = record.databases.into_iter().map(|database| database.ldb);
                (true, ldbs.collect(), changed)
            }
            State::Absent | State::Empty | State::Foreign(_) => continue,
        };
        found.push(Entry {
            directory: store.dir(&name).display().to_string(),
            name: name.0,
            finished,
            databases,
            changed,
        });
    }
    match args.json {
        true => println!("{}", serde_json::json!({ "databases": found })),
        false => print!("{}", text(&found)),
    }
    Ok(ExitCode::SUCCESS)
}

fn text(entries: &[Entry]) -> String {
    if entries.is_empty() {
        return "no test databases\n".to_string();
    }
    let line = |entry: &Entry| {
        let state = match (entry.finished, entry.changed) {
            (false, _) => "not finished",
            (true, Some(true)) => "schema files changed",
            (true, Some(false)) => "up to date",
            (true, None) => "schema files cannot be read",
        };
        match entry.databases.is_empty() {
            true => format!("{}: {state}\n", entry.name),
            false => format!("{} ({}): {state}\n", entry.name, entry.databases.join(", ")),
        }
    };
    entries.iter().map(line).collect()
}
