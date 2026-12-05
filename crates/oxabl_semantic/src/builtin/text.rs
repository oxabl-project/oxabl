//! The ABL text of a signature, for hover and signature help. Each function writes into the
//! buffer of the caller and allocates nothing else.

use std::fmt::Write;

use super::kinds::{
    BuiltinMemberKind, BuiltinParam, BuiltinShape, BuiltinType, Extent, ParamMode, PrimitiveTy,
};
use super::view::MemberView;

impl MemberView<'_> {
    /// The signature as ABL text, written into `out`:
    ///
    /// - `CONSTRUCTOR Name(INPUT name AS TYPE, ...)`
    /// - `METHOD [PROTECTED ][STATIC ]Name(INPUT name AS TYPE, ...) AS TYPE`
    /// - `PROPERTY [PROTECTED ][STATIC ]Name AS TYPE`, `VARIABLE` alike
    /// - `EVENT [PROTECTED ][STATIC ]Name(INPUT name AS TYPE, ...)`
    /// - `ENUM-VALUE Name`
    ///
    /// A parameter that is not a value reads `BUFFER name`, `INPUT TABLE name`,
    /// `INPUT TABLE-HANDLE name`, `INPUT DATASET name` or `INPUT DATASET-HANDLE name`. The words
    /// `APPEND`, `BIND` and `BY-REFERENCE` follow it. An extent follows a type: `EXTENT` or
    /// `EXTENT 3`. A type parameter reads as its name on the owner.
    pub fn write_signature(&self, out: &mut String) {
        let kind = self.kind();
        out.push_str(keyword(kind));
        out.push(' ');
        if self.access() == oxabl_ast::AccessModifier::Protected {
            out.push_str("PROTECTED ");
        }
        if self.is_static() {
            out.push_str("STATIC ");
        }
        out.push_str(self.name());
        match kind {
            BuiltinMemberKind::Constructor | BuiltinMemberKind::Event => self.write_params(out),
            BuiltinMemberKind::Method => {
                self.write_params(out);
                out.push_str(" AS ");
                self.write_type(self.ty(), out);
            }
            BuiltinMemberKind::Property | BuiltinMemberKind::Variable => {
                out.push_str(" AS ");
                self.write_type(self.ty(), out);
            }
            BuiltinMemberKind::EnumValue => {}
        }
    }

    fn write_params(&self, out: &mut String) {
        out.push('(');
        for (position, param) in self.params().enumerate() {
            if position > 0 {
                out.push_str(", ");
            }
            self.write_param(&param, out);
        }
        out.push(')');
    }

    fn write_param(&self, param: &BuiltinParam, out: &mut String) {
        let name = self.cat.str(param.name);
        match param.ty {
            BuiltinType::Shape(BuiltinShape::Buffer) => {
                out.push_str("BUFFER ");
                out.push_str(name);
            }
            BuiltinType::Shape(shape) => {
                out.push_str(mode_word(param.mode));
                out.push(' ');
                out.push_str(shape_word(shape));
                out.push(' ');
                out.push_str(name);
            }
            ty => {
                out.push_str(mode_word(param.mode));
                out.push(' ');
                out.push_str(name);
                out.push_str(" AS ");
                self.write_type(ty, out);
            }
        }
        for (set, word) in [
            (param.append, " APPEND"),
            (param.bind, " BIND"),
            (param.by_reference, " BY-REFERENCE"),
        ] {
            if set {
                out.push_str(word);
            }
        }
    }

    /// A type as a signature writes it (`CHARACTER`, `Progress.Lang.Object EXTENT`,
    /// `HashMap<K, V>`), written into `out`. A type parameter reads as its name on the owner.
    pub fn write_type(&self, ty: BuiltinType, out: &mut String) {
        match ty {
            BuiltinType::Void => out.push_str("VOID"),
            BuiltinType::Primitive(primitive, extent) => {
                out.push_str(primitive_word(primitive));
                write_extent(extent, out);
            }
            BuiltinType::Class(id, extent) => {
                out.push_str(self.cat.ty(id).name());
                write_extent(extent, out);
            }
            BuiltinType::GenericInstance(id, extent) => {
                out.push_str(self.cat.ty(self.cat.generic_base(id)).name());
                out.push('<');
                for (position, arg) in self.cat.generic_args(id).enumerate() {
                    if position > 0 {
                        out.push_str(", ");
                    }
                    self.write_type(arg, out);
                }
                out.push('>');
                write_extent(extent, out);
            }
            BuiltinType::TypeParam(index, extent) => {
                match self
                    .cat
                    .ty(self.owner())
                    .type_params()
                    .nth(usize::from(index))
                {
                    Some(name) => out.push_str(name),
                    None => {
                        out.push('T');
                        write_number(out, u32::from(index));
                    }
                }
                write_extent(extent, out);
            }
            BuiltinType::External(name, extent) => {
                out.push_str(self.cat.str(name));
                write_extent(extent, out);
            }
            BuiltinType::Shape(shape) => out.push_str(shape_word(shape)),
            BuiltinType::Any => out.push_str("ANY"),
            BuiltinType::SelfType => out.push_str("Self"),
            BuiltinType::Unknown => out.push('?'),
        }
    }
}

fn write_extent(extent: Extent, out: &mut String) {
    match extent {
        Extent::Scalar => {}
        Extent::Indeterminate => out.push_str(" EXTENT"),
        Extent::Fixed(count) => {
            out.push_str(" EXTENT ");
            write_number(out, u32::from(count));
        }
    }
}

fn write_number(out: &mut String, number: u32) {
    // A write into a `String` never fails.
    if write!(out, "{number}").is_err() {
        out.push('?');
    }
}

fn keyword(kind: BuiltinMemberKind) -> &'static str {
    match kind {
        BuiltinMemberKind::Constructor => "CONSTRUCTOR",
        BuiltinMemberKind::Method => "METHOD",
        BuiltinMemberKind::Property => "PROPERTY",
        BuiltinMemberKind::Event => "EVENT",
        BuiltinMemberKind::Variable => "VARIABLE",
        BuiltinMemberKind::EnumValue => "ENUM-VALUE",
    }
}

fn mode_word(mode: ParamMode) -> &'static str {
    match mode {
        ParamMode::Input => "INPUT",
        ParamMode::Output => "OUTPUT",
        ParamMode::InputOutput => "INPUT-OUTPUT",
    }
}

fn shape_word(shape: BuiltinShape) -> &'static str {
    match shape {
        BuiltinShape::Buffer => "BUFFER",
        BuiltinShape::Table => "TABLE",
        BuiltinShape::TableHandle => "TABLE-HANDLE",
        BuiltinShape::Dataset => "DATASET",
        BuiltinShape::DatasetHandle => "DATASET-HANDLE",
    }
}

fn primitive_word(primitive: PrimitiveTy) -> &'static str {
    match primitive {
        PrimitiveTy::Integer => "INTEGER",
        PrimitiveTy::Int64 => "INT64",
        PrimitiveTy::Decimal => "DECIMAL",
        PrimitiveTy::Character => "CHARACTER",
        PrimitiveTy::Longchar => "LONGCHAR",
        PrimitiveTy::Logical => "LOGICAL",
        PrimitiveTy::Date => "DATE",
        PrimitiveTy::Datetime => "DATETIME",
        PrimitiveTy::DatetimeTz => "DATETIME-TZ",
        PrimitiveTy::Handle => "HANDLE",
        PrimitiveTy::Rowid => "ROWID",
        PrimitiveTy::Recid => "RECID",
        PrimitiveTy::Raw => "RAW",
        PrimitiveTy::Memptr => "MEMPTR",
        PrimitiveTy::Clob => "CLOB",
        PrimitiveTy::Blob => "BLOB",
        PrimitiveTy::ComHandle => "COM-HANDLE",
    }
}
