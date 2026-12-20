//! An edit engine for `.df` texts (`docs/design/schema-edit.md`).
//!
//! [`plan_edits`] turns a list of [`DfEdit`]s into the [`TextEdit`]s that make
//! them on the text of a tree, and each edit touches only its own bytes: a
//! comment, a blank line and an attribute the edit does not name stay as they
//! were. [`apply_text`] makes the new text. [`apply_model`] makes the same edits
//! on a loaded [`Schema`], so a test can check that the text and the model
//! agree.
//!
//! Every edit names its object as it is in the text the tree was read from, so
//! the edits of one plan do not depend on each other.

mod index;
mod model;
mod plan;
mod text;

use oxabl_ast::Span;

use crate::names::NameProblem;
use crate::print::AttrText;
use crate::tree::ObjectKind;

pub use self::index::{VALEXP_REASON, VALMSG_REASON};
pub use self::model::apply_model;
pub use self::plan::{apply_text, plan_edits, untouched_names};
pub(crate) use self::text::file_line_end;

/// The most edits that one plan holds, before and after the expansion of a
/// rename.
pub const EDITS_MAX: usize = 10_000;

/// An object of the schema, by the name that the text gives it.
///
/// Names are written as in any case: the match ignores ASCII case. Only a
/// table, a field, an index and a sequence can be named.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ObjectRef {
    pub kind: ObjectKind,
    /// The table of a field or an index; `None` for a table and a sequence.
    pub table: Option<String>,
    pub name: String,
}

impl ObjectRef {
    #[must_use]
    pub fn table(name: &str) -> Self {
        ObjectRef {
            kind: ObjectKind::Table,
            table: None,
            name: name.to_string(),
        }
    }

    #[must_use]
    pub fn field(table: &str, name: &str) -> Self {
        ObjectRef {
            kind: ObjectKind::Field,
            table: Some(table.to_string()),
            name: name.to_string(),
        }
    }

    #[must_use]
    pub fn index(table: &str, name: &str) -> Self {
        ObjectRef {
            kind: ObjectKind::Index,
            table: Some(table.to_string()),
            name: name.to_string(),
        }
    }

    #[must_use]
    pub fn sequence(name: &str) -> Self {
        ObjectRef {
            kind: ObjectKind::Sequence,
            table: None,
            name: name.to_string(),
        }
    }
}

/// One change of a `.df`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DfEdit {
    /// Replaces the attribute of the object that has the keyword of
    /// `attribute`, or adds a line after the last attribute of its `ADD`
    /// directive. A keyword that may repeat (`INDEX-FIELD`, `TABLE-TRIGGER`,
    /// `FIELD-TRIGGER`) has no one value to set and is refused.
    SetAttribute {
        object: ObjectRef,
        attribute: AttrText,
    },
    /// Removes each attribute of the object with this keyword.
    RemoveAttribute { object: ObjectRef, keyword: String },
    /// Adds the text of one or more directives, as the printer writes them,
    /// after the `ADD` directive of `after`; with `None`, before the trailer.
    AddDirective {
        after: Option<ObjectRef>,
        directive: String,
    },
    /// Removes the `ADD` of the object, and the directives that name only it:
    /// for a table its fields and indexes, and any `UPDATE` or `DROP` of the
    /// object. A name of the object in another place is listed in
    /// [`EditPlan::untouched`].
    RemoveDirective { object: ObjectRef },
    /// Writes `new_name` in every place of the file that names the object (see
    /// `docs/design/schema-edit.md` for the places).
    Rename { object: ObjectRef, new_name: String },
}

/// A change of the original text: the bytes of `span` become `new_text`. An
/// empty span is an insertion.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TextEdit {
    pub span: Span,
    pub new_text: String,
}

/// A place that the plan did not change although it names an edited object, or
/// a count that the plan did not correct.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Untouched {
    pub span: Span,
    pub reason: &'static str,
}

/// The text edits of a list of [`DfEdit`]s: sorted by their start, with no
/// overlap. Insertions at one place keep the order of the edits that made them.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct EditPlan {
    pub edits: Vec<TextEdit>,
    pub untouched: Vec<Untouched>,
}

/// Why a list of edits has no plan.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EditError {
    /// The file has no `ADD` directive of the object.
    NotFound(ObjectRef),
    /// The file has this many `ADD` directives of the object.
    Ambiguous(ObjectRef, u32),
    /// Two edits change one byte.
    Overlap(Span),
    /// The new name of a rename is not a schema name.
    InvalidName(NameProblem),
    /// A rename to the name of another object of the same place.
    NameTaken(ObjectRef),
    /// The plan holds more than [`EDITS_MAX`] edits.
    TooMany,
    /// The text has a `SCHEMA0001` error, so its directives are not certain.
    Unparsed,
    /// The attribute is not an attribute of the kind of the object, or its
    /// text is not one attribute.
    InvalidAttribute(String),
    /// A keyword that may repeat has no one value to set.
    RepeatedKeyword(String),
    /// The object has no attribute with this keyword.
    NoSuchAttribute { object: ObjectRef, keyword: String },
    /// The text to add is not whole directives.
    InvalidDirective(&'static str),
    /// A rename would make the text load with a diagnostic that it did not
    /// give before (the message names it). A file with `RENAME` or `UPDATE`
    /// directives names an object by the names that the file gives it in turn,
    /// and the engine edits the names of the `ADD` of the object only.
    ChangesTheLoad(String),
}
