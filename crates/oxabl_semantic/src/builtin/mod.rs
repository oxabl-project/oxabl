//! The catalog of the built-in classes: one blob of columns that the binary reads in place.
//!
//! The format (`format`), the reader (`Catalog`, `view`) and the validation (`validate`) are
//! here, because the binary reads the blob. The writer is in `oxabl_codegen`. The design, the
//! counts and the cost are in `docs/design/builtin-data-layout.md`.

pub mod format;
mod ids;
mod kinds;
mod lookup;
mod names;
mod run;
pub(crate) mod sets;
mod shipped;
mod text;
mod validate;
mod view;

pub use ids::{
    BuiltinGenericId, BuiltinMemberId, BuiltinNameId, BuiltinTypeId, BuiltinTypeRef, StrRef,
};
pub use kinds::{
    BlobSource, BuiltinMemberKind, BuiltinParam, BuiltinShape, BuiltinType, Extent, PageForm,
    ParamMode, PrimitiveTy, Tail,
};
pub use names::{cmp_folded_bytes, name_bucket};
pub use oxabl_ast::AccessModifier;
pub(crate) use run::{
    BuiltinRun, builtin_name_atom, hash_member_name, may_be_object_member, object_type,
};
pub use shipped::shipped_bytes;
pub(crate) use shipped::{SHIPPED_NAME_COUNT, SHIPPED_TYPE_COUNT};
pub(crate) use view::RowFacts;
pub use view::{Catalog, MemberIds, MemberRange, MemberView, TypeView};
