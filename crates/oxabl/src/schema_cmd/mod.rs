//! `oxabl db`: commands about the database that the `.df` files describe.
//!
//! The command is `db` and the alias is `database`; both names come from the
//! attribute of the `Db` variant in `main.rs`, and nothing else spells them.
//! `oxabl schema` is another command (the JSON Schema of `oxabl.toml`) and
//! does not change.

use std::process::ExitCode;

mod base;
mod check;
mod classify;
mod diff;
mod down;
mod report;
mod store;
mod up;

#[derive(clap::Subcommand)]
pub enum Command {
    /// Show what changed between two schemas, object by object.
    ///
    /// Each side is a `.df` file or a folder of `.df` files (loaded in the
    /// order of their names, as the loader merges them). A file is UTF-8, or
    /// the code page that its trailer names (`cpstream=NAME`), as a dump of a
    /// database writes it. The built-in
    /// OpenEdge tables are not part of either side. A table, field, index or
    /// sequence is matched by its name, ignoring case; a case-only change of a
    /// name is a change of the attribute `NAME`. Two objects of different
    /// names are one renamed object only when `--renames` says so: the file is
    /// the rename file of `prodict/dump_inc.p`, one line each: `T,old,new`,
    /// `F,table,old,new` and `I,table,old,new` (the table as the first schema
    /// names it, or by its new name when a `T` line renames it, as
    /// `dump_inc.p` reads it) and `S,old,new`. A hint that names an object
    /// that is not there, or one that another hint names too, is not applied
    /// and is reported on stderr and in the JSON; the diff never guesses a
    /// rename.
    ///
    /// A comparison sees the attributes that the model keeps. It does not see
    /// the `LABEL-SA` and `VALMSG-SA` of a table, which OpenEdge stores, nor
    /// `ADD CONSTRAINT` and `ADD DATABASE`.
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
    /// it, with exit 2 and no delta. `--codepage NAME` writes the delta in that
    /// code page and ends it with the trailer of a dump. The delta writes the changes of logical attributes. A
    /// change of a physical attribute (an area, a buffer pool, LOB storage) is
    /// written only with `--physical`, and a cleared one never: no directive
    /// makes an object leave its area. OpenEdge also keeps the area of an
    /// object that an `UPDATE` names. `--reverse` swaps the two sides and reverses each
    /// rename hint, for the delta that undoes the change.
    ///
    /// Exit codes: `0` when the schemas are the same, `1` when they differ,
    /// `2` for a usage error, a path that cannot be read, a folder with no
    /// `.df` file, or a schema file that did not load whole: a load error, a
    /// directive that the loader does not apply (`CHANGE`, an unknown form of
    /// `UPDATE`, `RENAME` or `DROP`), or a table, field, index or sequence that
    /// is added twice (OpenEdge refuses the second `ADD`), which can hide a
    /// difference.
    Diff(diff::DiffArgs),
    /// Check what the code of the workspace says about a schema change.
    ///
    /// `--against` names the schema before the change: a `.df` file, a folder
    /// of `.df` files, or a git revision (the configured schema files as they
    /// were at it, read with `git`). The schema after the change is the
    /// `.df` files that `[workspace.schema]` names, as they are on disk. The
    /// code is read as it is on disk. Its usage is built against the base
    /// schema, because the code uses what the change drops.
    ///
    /// Four reports, in this order: the findings of the `schema` rules on the
    /// changed objects (DF012 and DF013 name the places of the uses); for each
    /// dropped or renamed table, field, index and sequence, the places of the
    /// code that use it; the uses that an added table or field name makes
    /// ambiguous or silently rebinds; and the diagnostics that the code gets
    /// under the new schema and did not have, from the files that the change
    /// can affect. `--renames` is a rename file as for `oxabl db diff`.
    ///
    /// A use that a gap hides (a dynamic query, a statement the parser
    /// skipped, an include that did not expand, a file that could not be
    /// analysed) is not counted, and a `USE-INDEX` that has the name of a field
    /// counts as a use of the field. An object with no use found and a gap in
    /// the pass is `not known`, not `not used`.
    /// `--json` prints one document with the lists `findings`, `uses`,
    /// `conflicts`, `notKnown` (programs that read a field whose data type
    /// changes) and `diagnostics`.
    ///
    /// Exit codes: `0` when nothing is reported; `1` when a finding, a use of
    /// a dropped or renamed object, an ambiguous or rebinding name, a new
    /// diagnostic, or a file that could not be compared is reported (an unsure
    /// conflict and a gap are printed and do not fail); `2` for a usage or
    /// configuration error, no schema, a base that cannot be read or did not
    /// load whole, a root that is not in a git work tree, or a revision that
    /// git does not know.
    Check(check::CheckArgs),
    /// Suggest the fields that hold sensitive data.
    ///
    /// Reads the fields of the `.df` files that `[workspace.schema]` names and
    /// prints a `[workspace.schema.classes]` table of those whose name or
    /// description suggests `pii`, `secret`, `financial` or `credential` data.
    /// A field that the configuration already classifies is left out. The
    /// command writes nothing: check each entry, then add it to `oxabl.toml`.
    ///
    /// Exit codes: `0`, or `2` for a configuration error or no schema.
    Classify(classify::ClassifyArgs),
    /// Make empty test databases with the schema of the project.
    ///
    /// `[build.scratch].create` makes each database in `<state>/db/NAME/`, and
    /// the `.df` files that `[workspace.schema]` names are loaded into it, as
    /// `oxabl build --check-delta` loads them. A project whose schema files
    /// divide into databases gets one database for each name of
    /// `[workspace.preprocessor] databases`. The directory also gets
    /// `connect.pf` with the `-db` and `-ld` parameters, for a `-pf` in
    /// tests (add `-1` for each database when no database server runs), and
    /// `oxabl-db.json`. The databases stay until `oxabl db down`.
    ///
    /// A second `up` with the same schema files does nothing. With other schema
    /// files it needs `--replace`. A failed or cancelled run leaves nothing.
    ///
    /// Unix only. Exit codes: `0`; `2` for a usage or configuration error, a
    /// schema that does not load whole, other schema files without
    /// `--replace`, or a directory that `up` did not make; `3` when a database
    /// cannot be made, the worker fails or the databases are in use; `130`
    /// when cancelled.
    Up(up::Args),
    /// Remove test databases that `oxabl db up` made.
    ///
    /// Only a directory below `<state>/db/` that `up` made is removed, by its
    /// name. A database that is in use (a `.lk` file beside it) stays, with its
    /// whole directory.
    ///
    /// Exit codes: `0`, also when there is nothing to remove; `2` for a name
    /// that is not allowed or a directory that `up` did not make; `3` when the
    /// databases are in use or cannot be removed.
    Down(down::Args),
    /// List the test databases that `oxabl db up` made.
    ///
    /// Each line has the name, the logical names of the databases and whether
    /// the schema files have changed since.
    ///
    /// Exit codes: `0`, or `2` for a configuration error.
    List(down::ListArgs),
}

pub fn run(command: Command) -> ExitCode {
    match command {
        Command::Diff(args) => diff::run(&args),
        Command::Check(args) => check::run(&args),
        Command::Classify(args) => classify::run(&args),
        Command::Up(args) => up::run(&args),
        Command::Down(args) => down::run(&args),
        Command::List(args) => down::list(&args),
    }
}
