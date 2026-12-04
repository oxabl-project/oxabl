//! A row of the built-in catalog in the symbol space of one file: its type and its parameters.
//!
//! A member of a built-in type has no symbol for each overload: the overload set of a name is one
//! anchor symbol and the rows of the catalog ([`Overload::Row`]). The class types that a row
//! names get the symbol of their type when the resolve pass records the set
//! ([`row_class_types`]), so a reader after the pass turns a row into a type with one map read.

use std::borrow::Cow;

use smallvec::SmallVec;

use crate::builtin::format::member_flags;
use crate::builtin::{
    BuiltinMemberId, BuiltinMemberKind, BuiltinShape, BuiltinType, BuiltinTypeId, Catalog, Extent,
    RowFacts,
};
use crate::signature::{CallParam, CallParamKind};
use crate::symbol::{Overload, SymbolFlags, SymbolId, SymbolTable};
use crate::types::ResolvedType;

/// The parameters of a row that a reader holds with no allocation: a method of the shipped
/// catalog has at most a few.
pub type RowParams = SmallVec<[CallParam; 4]>;

/// A row of the catalog as an overload set holds it: the row, and what the overload pick reads of
/// it (where its parameter list is in the parameter columns, its length, its kind and flags), so
/// the pick reads no column of the row. Six bytes: a row and a parameter list are below the
/// bound of 65,534 rows of a kind, and a parameter list is far below 255 parameters.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RowRef {
    member: u16,
    params: u16,
    arity: u8,
    bits: u8,
}

const _: () = assert!(std::mem::size_of::<RowRef>() == 6);

/// The bits of [`RowRef::bits`].
mod row_bits {
    pub const DOCS_ONLY: u8 = 1;
    pub const STATIC: u8 = 1 << 1;
    pub const PROTECTED: u8 = 1 << 2;
    pub const METHOD: u8 = 1 << 3;
}

impl RowRef {
    /// The row `id` of the shipped catalog.
    pub fn new(id: BuiltinMemberId) -> RowRef {
        RowRef::of(id, &Catalog::shipped().row_facts(id))
    }

    /// The row `id`, whose facts are `facts`.
    pub(crate) fn of(id: BuiltinMemberId, facts: &RowFacts) -> RowRef {
        let flags = facts.flags;
        let kind = BuiltinMemberKind::from_bits(flags & member_flags::KIND_MASK);
        let bit = |yes: bool, bit: u8| if yes { bit } else { 0 };
        let bits = bit(flags & member_flags::DOCS_ONLY != 0, row_bits::DOCS_ONLY)
            | bit(
                flags & member_flags::STATIC != 0 || kind == Some(BuiltinMemberKind::EnumValue),
                row_bits::STATIC,
            )
            | bit(flags & member_flags::PROTECTED != 0, row_bits::PROTECTED)
            | bit(kind == Some(BuiltinMemberKind::Method), row_bits::METHOD);
        let member = u16::try_from(id.index());
        let start = u16::try_from(facts.params.start);
        let arity = u8::try_from(facts.params.len());
        assert!(
            member.is_ok() && start.is_ok() && arity.is_ok(),
            "a row, a parameter list and its length are within the bounds of the format"
        );
        RowRef {
            member: member.unwrap_or(u16::MAX),
            params: start.unwrap_or(u16::MAX),
            arity: arity.unwrap_or(u8::MAX),
            bits,
        }
    }

    /// The row.
    #[inline]
    pub fn member(self) -> BuiltinMemberId {
        BuiltinMemberId::from_index(u32::from(self.member))
    }

    /// The number of parameters.
    #[inline]
    pub(crate) fn arity(self) -> usize {
        usize::from(self.arity)
    }

    /// The row in the parameter columns of the catalog of the parameter at `at`, which is below
    /// [`Self::arity`].
    #[inline]
    pub(crate) fn param_row(self, at: usize) -> u32 {
        // `at` is below the arity, a `u8`.
        u32::from(self.params) + u32::try_from(at).unwrap_or(u32::from(u8::MAX))
    }

    /// A row that only the documentation lists.
    #[inline]
    pub fn is_docs_only(self) -> bool {
        self.bits & row_bits::DOCS_ONLY != 0
    }

    /// A static member: a static method, property or variable, or an enum value.
    #[inline]
    pub fn is_static(self) -> bool {
        self.bits & row_bits::STATIC != 0
    }

    /// A method row: the only kind with a parameter list.
    #[inline]
    pub fn is_method(self) -> bool {
        self.bits & row_bits::METHOD != 0
    }

    /// The flags that a symbol of the row would have: inherited, its access and whether it is
    /// static (an enum value is).
    pub fn flags(self) -> SymbolFlags {
        let access = if self.bits & row_bits::PROTECTED != 0 {
            SymbolFlags::PROTECTED
        } else {
            SymbolFlags::PUBLIC
        };
        let statik = if self.bits & row_bits::STATIC != 0 {
            SymbolFlags::STATIC
        } else {
            SymbolFlags::empty()
        };
        SymbolFlags::INHERITED | access | statik
    }
}

/// The type of a built-in primitive with its extent.
pub(crate) fn builtin_primitive(primitive: crate::PrimitiveTy, extent: Extent) -> ResolvedType {
    wrap_builtin_extent(ResolvedType::Primitive(primitive), extent)
}

/// `element` with the extent of a signature: an array type, or `Unknown` for an element that is
/// not known (as `ResolvedType::from_declared` does).
#[inline]
pub(crate) fn wrap_builtin_extent(element: ResolvedType, extent: Extent) -> ResolvedType {
    let extent = match extent {
        Extent::Scalar => return element,
        _ if element.is_unknown() => return ResolvedType::Unknown,
        Extent::Fixed(n) => Some(u32::from(n)),
        Extent::Indeterminate => None,
    };
    ResolvedType::Array {
        element: Box::new(element),
        extent,
    }
}

/// The class types whose symbol a reader of the row `id` with the facts `facts` needs: the type
/// of the row (the owner of an enum value) and, for a method, the types of its parameters, each
/// given to `keep`. A generic type, a type parameter and the type of the receiver need none.
pub(crate) fn row_class_types(
    id: BuiltinMemberId,
    facts: &RowFacts,
    mut keep: impl FnMut(BuiltinTypeId),
) {
    let catalog = Catalog::shipped();
    let kind = BuiltinMemberKind::from_bits(facts.flags & member_flags::KIND_MASK);
    if facts.flags & member_flags::DOCS_ONLY == 0 {
        let own = match kind {
            Some(BuiltinMemberKind::EnumValue) => Some(catalog.member(id).owner()),
            Some(
                BuiltinMemberKind::Method
                | BuiltinMemberKind::Property
                | BuiltinMemberKind::Variable,
            ) => catalog.plain_class(catalog.type_ref(facts.ty)),
            Some(BuiltinMemberKind::Constructor | BuiltinMemberKind::Event) | None => None,
        };
        if let Some(ty) = own {
            keep(ty);
        }
    }
    if kind == Some(BuiltinMemberKind::Method) {
        for at in facts.params.clone() {
            if let Some(ty) = catalog.plain_class(catalog.param_type(at)) {
                keep(ty);
            }
        }
    }
}

/// The class of a type that has a symbol of its own: a class of the catalog that is not generic.
fn plain_class(ty: BuiltinType) -> Option<BuiltinTypeId> {
    match ty {
        BuiltinType::Class(id, _) if !Catalog::shipped().ty(id).is_generic() => Some(id),
        _ => None,
    }
}

impl SymbolTable {
    /// The type of the declaration `overload` of a member of `receiver`: the declared type of a
    /// symbol, or the type of a row in this file's symbol space ([`Self::row_type`]).
    pub fn overload_type(&self, overload: Overload, receiver: SymbolId) -> Option<ResolvedType> {
        match overload {
            Overload::Symbol(sym) => self.get(sym).data_type.clone(),
            Overload::Row(row) => self.row_type(row.member(), receiver),
        }
    }

    /// The parameter list of the declaration `overload`: the stored list of a symbol, or the
    /// list of a row in this file's symbol space. `None` when the list is not known.
    pub fn overload_params(
        &self,
        overload: Overload,
        receiver: SymbolId,
    ) -> Option<Cow<'_, [CallParam]>> {
        match overload {
            Overload::Symbol(sym) => self.method_params(sym).map(Cow::Borrowed),
            Overload::Row(row) => row
                .is_method()
                .then(|| Cow::Owned(self.row_params(row.member(), receiver).into_vec())),
        }
    }

    /// The flags of the declaration `overload`.
    pub fn overload_flags(&self, overload: Overload) -> SymbolFlags {
        match overload {
            Overload::Symbol(sym) => self.get(sym).flags,
            Overload::Row(row) => row.flags(),
        }
    }

    /// The type of the built-in row `row` of a member of `receiver`, as a symbol of the member
    /// would have it. `None` for `VOID`, a constructor and an event. A row that only the
    /// documentation lists has the type `Unknown`.
    pub fn row_type(&self, row: BuiltinMemberId, receiver: SymbolId) -> Option<ResolvedType> {
        let view = Catalog::shipped().member(row);
        if view.is_docs_only() {
            return Some(ResolvedType::Unknown);
        }
        match view.kind() {
            BuiltinMemberKind::Constructor | BuiltinMemberKind::Event => None,
            BuiltinMemberKind::EnumValue => {
                Some(ResolvedType::Class(self.type_symbol(view.owner())))
            }
            BuiltinMemberKind::Method
            | BuiltinMemberKind::Property
            | BuiltinMemberKind::Variable => match view.ty() {
                BuiltinType::Void => None,
                ty => Some(self.builtin_value_type(ty, receiver)),
            },
        }
    }

    /// The parameters of the built-in method `row` of a member of `receiver`, with their modes
    /// and extents.
    pub fn row_params(&self, row: BuiltinMemberId, receiver: SymbolId) -> RowParams {
        let catalog = Catalog::shipped();
        catalog
            .member(row)
            .param_rows()
            .map(|at| CallParam {
                mode: catalog.param_mode(at),
                kind: self.param_kind(catalog.param_type(at), receiver),
            })
            .collect()
    }

    /// The kind of a parameter of the type `ty` of a built-in method.
    pub(crate) fn param_kind(&self, ty: BuiltinType, receiver: SymbolId) -> CallParamKind {
        match ty {
            BuiltinType::Shape(BuiltinShape::Buffer) => CallParamKind::Buffer,
            BuiltinType::Shape(BuiltinShape::Table) => CallParamKind::Table,
            BuiltinType::Shape(BuiltinShape::TableHandle) => CallParamKind::TableHandle,
            BuiltinType::Shape(BuiltinShape::Dataset) => CallParamKind::Dataset,
            BuiltinType::Shape(BuiltinShape::DatasetHandle) => CallParamKind::DatasetHandle,
            other => CallParamKind::Value(self.builtin_value_type(other, receiver)),
        }
    }

    /// A type of a signature of the catalog in this file's symbol space. A generic type, a type
    /// parameter, a .NET type and a type the catalog does not state are `Unknown`; the type of
    /// the receiver (the implicit rows of an enum) is `receiver`.
    pub(crate) fn builtin_value_type(&self, ty: BuiltinType, receiver: SymbolId) -> ResolvedType {
        match ty {
            BuiltinType::Primitive(primitive, extent) => builtin_primitive(primitive, extent),
            BuiltinType::Class(id, extent) => match plain_class(ty) {
                Some(_) => wrap_builtin_extent(ResolvedType::Class(self.type_symbol(id)), extent),
                None => ResolvedType::Unknown,
            },
            BuiltinType::SelfType => ResolvedType::Class(receiver),
            BuiltinType::Void
            | BuiltinType::GenericInstance(..)
            | BuiltinType::TypeParam(..)
            | BuiltinType::External(..)
            | BuiltinType::Shape(_)
            | BuiltinType::Any
            | BuiltinType::Unknown => ResolvedType::Unknown,
        }
    }

    /// The symbol of the built-in type `ty`, which the resolve pass made when it recorded the row
    /// that names it ([`row_class_types`]).
    fn type_symbol(&self, ty: BuiltinTypeId) -> SymbolId {
        let sym = self.builtin_type_symbol(ty);
        assert!(
            sym.is_some(),
            "the resolve pass makes the symbol of each type a row names"
        );
        sym.unwrap_or(SymbolId::new(0))
    }
}
