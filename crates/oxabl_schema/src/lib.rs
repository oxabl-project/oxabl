//! Parser and in-memory model for Progress OpenEdge `.df` dump files.
//!
//! The `.df` format is the standard textual schema interchange for Progress
//! databases (see Riverside Software's `DumpFileGrammar.g4`). `oxabl_schema`
//! parses a subset sufficient for semantic analysis — `ADD TABLE`,
//! `ADD FIELD`, `ADD INDEX`, `ADD SEQUENCE`, their attributes, and the
//! `UPDATE`, `RENAME` and `DROP` directives of a delta file, which the loader
//! applies in file order. Unrecognised directives and unknown attributes
//! round-trip silently so that format drift across OpenEdge versions never
//! hard-errors the loader; a delta directive that cannot apply is the
//! warning `SCHEMA0020`.
//!
//! ```no_run
//! use std::path::PathBuf;
//! use oxabl_schema::SchemaLoader;
//! use oxabl_workspace::RealFileSystem;
//!
//! let fs = RealFileSystem;
//! let (schema, diags) = SchemaLoader::load_files(&[PathBuf::from("db.df")], &fs);
//! for table in schema.tables() {
//!     let _ = table;
//! }
//! # let _ = diags;
//! ```

mod atom;
mod bindings;
mod database;
mod diagnostics;
mod grammar;
mod index_rules;
mod layout;
mod like;
mod loader;
mod metaschema;
mod parser;
mod patch;
mod progress;
mod schema;
mod spelling;
#[cfg(feature = "test-support")]
pub mod test_support;
mod token;
mod tree;

pub use atom::fold_atom;
pub use bindings::{
    BINDINGS_MAX, Binding, Bindings, BlockKind, BoundName, Buffer, Cell, OPERANDS_MAX, Operand,
    Qualifier, StatementForm, StatementOperands, TableOperand, TaintAt, TriggerEvent, UnitKind,
    Written, cell, range_operands, range_owner, record_function_operand, statement_operands,
};
pub use database::{
    CANDIDATES_MAX, Candidates, DATABASES_MAX, Database, DatabaseId, DatabaseScope, KeyScope,
    Lookup, LookupAnswer, LookupKey, LookupKind, LookupSpace, LookupVia, MULTI_DATABASE_BUILD,
    NotKnownReason, SequenceAnswer, SequenceLookup, TableAnswer, TableLookup,
};
pub use diagnostics::{
    SCHEMA0001, SCHEMA0010, SCHEMA0011, SCHEMA0012, SCHEMA0020, SCHEMA0021, SCHEMA0030, SCHEMA0031,
    SCHEMA0040, SCHEMA0041, SCHEMA0042, SCHEMA0043, SCHEMA0044, SCHEMA0045,
};
pub use grammar::attribute_keywords;
pub use layout::{DatabaseFile, DatabaseFiles, DeclaredAliases, SchemaLayoutKey};
pub use like::{EffectiveIndex, EffectiveTable, of_join_fields};
pub use loader::{
    FileSchema, LOAD_FIELD_CAP, LOAD_TABLE_CAP, SchemaCache, SchemaLoader, SchemaSource,
    df_files_by_database, df_files_in_dir,
};
pub use metaschema::{METASCHEMA_DF, metaschema};
pub use parser::{ParseOutcome, SkippedDirective, parse_df};
pub use schema::{
    Field, FieldDetails, FieldResolution, Index, IndexField, Schema, SchemaRevision, SchemaType,
    Sequence, SequenceId, Table, TableId, Trigger,
};
pub use spelling::{InScope, Place, Spelling, spelling};
pub use tree::{
    Attribute, AttributeValue, DfTree, Directive, IndexFieldTokens, Inventory, ObjectKind, Trailer,
    TreeToken, TreeTokenKind, TriggerTokens, Verb, inventory, parse_df_tree,
};

mod names;
pub use names::{NameProblem, SCHEMA_NAME_LENGTH_MAX, SchemaNameKind, check_schema_name};

mod diff;
pub use diff::{
    AttrChange, AttrClass, DatabaseDiff, Delta, DeltaError, DeltaOptions, FieldDiff, IndexDiff,
    MAX_HINT_LINES, NameHint, ObjectChange, RenameHints, SchemaDiff, SequenceDiff, TableDiff,
    database_hint_problems, diff, diff_databases, diff_databases_with_hints, read_rename_hints,
    write_delta, write_delta_with,
};

mod display_format;
pub use display_format::{
    DisplayFormat, FormatError, FormatKind, FormatProblem, parse_display_format,
};

mod edit;
pub use edit::{
    DfEdit, EDITS_MAX, EditError, EditPlan, ObjectRef, TextEdit, Untouched, VALEXP_REASON,
    VALMSG_REASON, apply_model, apply_text, plan_edits, untouched_names,
};

mod format;
pub use format::{DfFormat, df_parse_problem, format_df, recount_trailer};

mod initial;
pub use initial::{InitialProblem, InitialValue, parse_initial};

mod print;
pub use print::{
    AddObject, AttrText, AttrValue, LineEnd, ObjectName, PrintDirective, PrintOptions,
    attribute_text, print_directive, print_directive_ended, print_field, print_index, print_schema,
    print_sequence, print_table, trailer, trailer_count, trailer_count_of_len,
};

pub use patch::{
    AttributeSet, Change, ChangeAction, ChangeTarget, FieldPatch, IndexPatch, Patch, SequencePatch,
    TablePatch,
};

pub use index_rules::redundant_to;
