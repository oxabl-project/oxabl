//! Diagnostic code inventory for `oxabl_schema`.
//!
//! Aligned to the repo-wide prefix convention (`PARSE###`, `PREPROC###`,
//! `SEM###`, `LINT###`).

/// `.df` parse / tokeniser error.
pub const SCHEMA0001: &str = "SCHEMA0001";
/// Duplicate table across merged `.df` files (warning; last-write-wins).
pub const SCHEMA0010: &str = "SCHEMA0010";
/// Duplicate field within a table (warning).
pub const SCHEMA0011: &str = "SCHEMA0011";
/// Field type conflict across merged `.df` files (error; field poisoned).
pub const SCHEMA0012: &str = "SCHEMA0012";
/// An `UPDATE`, `CHANGE`, `DROP` or `RENAME` directive that cannot apply: the
/// object is not there, a rename names a taken name, a drop names a field that
/// the primary index uses or the last index that is not a word index, or the
/// form is one the loader does not read (warning). The
/// directive changes nothing.
pub const SCHEMA0020: &str = "SCHEMA0020";
/// A `.df` path that is not UTF-8, which an editor cannot be given (error;
/// reported by the schema browser).
pub const SCHEMA0021: &str = "SCHEMA0021";
/// Schema path escapes the workspace root.
pub const SCHEMA0030: &str = "SCHEMA0030";
/// Resource soft cap exceeded (too many tables or fields).
pub const SCHEMA0031: &str = "SCHEMA0031";
/// A schema file that maps to no database of a configuration whose other files
/// name two or more (warning). The schema is read as one database.
pub const SCHEMA0040: &str = "SCHEMA0040";
/// An entry of `[workspace.schema.database]` that names no schema file or no
/// listed database (warning). The entry, or the name, is ignored.
pub const SCHEMA0041: &str = "SCHEMA0041";
/// Two or more delta files where one is allowed (warning). There is no delta.
pub const SCHEMA0042: &str = "SCHEMA0042";
/// Schema files of two or more databases in a configuration that lists more
/// databases than OpenEdge connects (warning). The schema is read as one.
pub const SCHEMA0043: &str = "SCHEMA0043";
/// A logical database name or an alias of the configuration that OpenEdge
/// refuses (error). The entry is ignored.
pub const SCHEMA0044: &str = "SCHEMA0044";
/// A database or an alias of the configuration that is listed twice, or an
/// alias that names no listed database (warning). The entry is ignored.
pub const SCHEMA0045: &str = "SCHEMA0045";
