//! The catalog of the built-in classes: one blob of columns that the binary reads in place.
//!
//! The format (`format`), the reader (`Catalog`, `view`) and the validation (`validate`) are
//! here, because the binary reads the blob. The writer is in `oxabl_codegen`. The design, the
//! counts and the cost are in `docs/design/builtin-data-layout.md`.

pub mod format;
mod hash;
mod ids;
mod kinds;
mod run;
mod shipped;
mod text;
mod validate;
mod view;

pub use hash::{cmp_folded, first_slot, name_hash, next_slot};
pub use ids::{
    BuiltinGenericId, BuiltinMemberId, BuiltinNameId, BuiltinTypeId, BuiltinTypeRef, StrRef,
};
pub use kinds::{
    BlobSource, BuiltinMemberKind, BuiltinParam, BuiltinShape, BuiltinType, Extent, PageForm,
    ParamMode, PrimitiveTy, Tail,
};
pub use oxabl_ast::AccessModifier;
pub(crate) use run::{BuiltinRun, hash_member_name, may_be_object_member, object_type};
pub use shipped::shipped_bytes;
pub use view::{Catalog, MemberIds, MemberRange, MemberView, TypeView};
