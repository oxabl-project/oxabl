//! `oxabl db`: commands about the database that the `.df` files describe.
//!
//! The command is `db` and the alias is `database`; both names come from the
//! attribute of the `Db` variant in `main.rs`, and nothing else spells them.
//! `oxabl schema` is another command (the JSON Schema of `oxabl.toml`) and
//! does not change.

use std::process::ExitCode;

mod diff;

#[derive(clap::Subcommand)]
pub enum Command {
    /// Show what changed between two schemas, object by object.
    ///
    /// Each side is a `.df` file or a folder of `.df` files (loaded in the
    /// order of their names, as the loader merges them). The built-in
    /// OpenEdge tables are not part of either side. A table, field, index or
    /// sequence is matched by its name, ignoring case; a case-only change of a
    /// name is a change of the attribute `NAME`. Two objects of different
    /// names are one renamed object only when `--renames` says so: the file is
    /// the rename file of `prodict/dump_inc.p`, one line each: `T,old,new`,
    /// `F,table,old,new` (the table as the first schema names it),
    /// `I,table,old,new` and `S,old,new`. A hint that names an object that is
    /// not there, or one that another hint names too, is not applied and is
    /// reported on stderr and in the JSON; the diff never guesses a rename. A
    /// sequence rename (`S`) is read and reported and not applied yet.
    ///
    /// The text has one line for each change: `+ table t`, `- field t.f`,
    /// `~ field t.f: FORMAT "x(8)" -> "x(10)"` and `> field t.a -> t.b`. An
    /// attribute of the physical class (areas, buffer pools, LOB storage) ends
    /// with `(physical)`. `--format json` prints the same changes as one JSON
    /// object, with `dataLoss` and `notWritable` for the delta.
    ///
    /// `--format df` prints the delta `.df` that turns A into B: `ADD`,
    /// `UPDATE`, `RENAME` and `DROP` directives, so that A and the delta load
    /// to B. A field whose data type or extent changes is dropped and added
    /// again, which loses its data: each such field is a `warning: data loss`
    /// line on stderr. A change that no directive can make (a flag that
    /// cannot be cleared, two tables that swap names) is an error that names
    /// it, with exit 2 and no delta. `--codepage NAME` ends the delta with the
    /// trailer of a dump. `--reverse` swaps the two sides and reverses each
    /// rename hint, for the delta that undoes the change.
    ///
    /// Exit codes: `0` when the schemas are the same, `1` when they differ,
    /// `2` for a usage error, a path that cannot be read, a folder with no
    /// `.df` file, or a schema file that did not load whole: a load error, or a
    /// directive that the loader does not apply (`CHANGE`, an unknown form of
    /// `UPDATE`, `RENAME` or `DROP`), which can hide a difference.
    Diff(diff::DiffArgs),
}

pub fn run(command: Command) -> ExitCode {
    match command {
        Command::Diff(args) => diff::run(&args),
    }
}
