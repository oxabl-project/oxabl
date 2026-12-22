//! Signature blobs (ECMA-335 II.23.2): method, field and property signatures,
//! and the type specifications that name a generic instance.
//!
//! A type is rendered to the name the catalog stores: an ABL primitive name
//! for a .NET primitive, `<Element> EXTENT` for an array, and the qualified
//! name for a class or value type. A generic instance is `Name<Arg, Arg>`.

use crate::bytes::Reader;

/// The deepest nesting of types in one signature that is followed.
pub const MAX_SIGNATURE_DEPTH: u32 = 32;
/// The most parameters of one signature, and arguments of one generic instance.
pub const MAX_SIGNATURE_ITEMS: u32 = 256;

const HAS_THIS: u8 = 0x20;
const GENERIC: u8 = 0x10;
const FIELD: u8 = 0x06;
const PROPERTY: u8 = 0x08;
const ELEMENT_BYREF: u8 = 0x10;
const ELEMENT_CMOD_REQD: u8 = 0x1F;
const ELEMENT_CMOD_OPT: u8 = 0x20;

/// What a signature needs from the metadata around it: a way to name the type
/// that a `TypeDefOrRef` coded index points at.
pub(crate) trait TypeNames {
    /// The qualified name for a coded `TypeDefOrRef` value, or `None` when it
    /// does not name a type.
    fn type_name(&self, coded: u32, type_params: &[String], depth: u32) -> Option<String>;
}

/// A decoded method signature.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct MethodSignature {
    pub(crate) has_this: bool,
    pub(crate) return_type: String,
    /// Each parameter's type and whether it is passed by reference.
    pub(crate) params: Vec<(String, bool)>,
}

/// A decoded property signature.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct PropertySignature {
    pub(crate) has_this: bool,
    pub(crate) property_type: String,
    pub(crate) index_params: Vec<String>,
}

/// The generic parameter names in scope while a signature is read.
pub(crate) struct Scope<'a> {
    pub(crate) type_params: &'a [String],
    pub(crate) method_params: &'a [String],
}

struct SignatureReader<'a, N: TypeNames> {
    reader: Reader<'a>,
    names: &'a N,
    scope: &'a Scope<'a>,
}

pub(crate) fn method_signature<N: TypeNames>(
    blob: &[u8],
    names: &N,
    scope: &Scope<'_>,
) -> Option<MethodSignature> {
    let mut sig = SignatureReader {
        reader: Reader::new(blob),
        names,
        scope,
    };
    let flags = sig.reader.u8()?;
    if flags & 0x0F == FIELD || flags & 0x0F == PROPERTY {
        return None;
    }
    if flags & GENERIC != 0 {
        sig.reader.compressed()?;
    }
    let count = sig.reader.compressed()?;
    if count > MAX_SIGNATURE_ITEMS {
        return None;
    }
    let (return_type, _) = sig.read_typed(0)?;
    let mut params = Vec::new();
    for _ in 0..count {
        params.push(sig.read_typed(0)?);
    }
    Some(MethodSignature {
        has_this: flags & HAS_THIS != 0,
        return_type,
        params,
    })
}

pub(crate) fn property_signature<N: TypeNames>(
    blob: &[u8],
    names: &N,
    scope: &Scope<'_>,
) -> Option<PropertySignature> {
    let mut sig = SignatureReader {
        reader: Reader::new(blob),
        names,
        scope,
    };
    let flags = sig.reader.u8()?;
    if flags & 0x0F != PROPERTY {
        return None;
    }
    let count = sig.reader.compressed()?;
    if count > MAX_SIGNATURE_ITEMS {
        return None;
    }
    let (property_type, _) = sig.read_typed(0)?;
    let mut index_params = Vec::new();
    for _ in 0..count {
        index_params.push(sig.read_typed(0)?.0);
    }
    Some(PropertySignature {
        has_this: flags & HAS_THIS != 0,
        property_type,
        index_params,
    })
}

pub(crate) fn field_signature<N: TypeNames>(
    blob: &[u8],
    names: &N,
    scope: &Scope<'_>,
) -> Option<String> {
    let mut sig = SignatureReader {
        reader: Reader::new(blob),
        names,
        scope,
    };
    if sig.reader.u8()? & 0x0F != FIELD {
        return None;
    }
    Some(sig.read_typed(0)?.0)
}

/// The type a `TypeSpec` blob names, such as `Base<T>`.
pub(crate) fn type_spec<N: TypeNames>(
    blob: &[u8],
    names: &N,
    scope: &Scope<'_>,
    depth: u32,
) -> Option<String> {
    let mut sig = SignatureReader {
        reader: Reader::new(blob),
        names,
        scope,
    };
    sig.read_type(depth)
}

/// The coded `TypeDefOrRef` of the generic type that a `TypeSpec` blob is an
/// instance of. `None` when the blob is not a generic instance.
pub(crate) fn generic_base(blob: &[u8]) -> Option<u32> {
    let mut reader = Reader::new(blob);
    // GENERICINST, then CLASS or VALUETYPE.
    if reader.u8()? != 0x15 || !matches!(reader.u8()?, 0x11 | 0x12) {
        return None;
    }
    reader.compressed()
}

impl<N: TypeNames> SignatureReader<'_, N> {
    /// A type with its custom modifiers and an optional `BYREF`: the form of a
    /// return type, a parameter and a field. Returns the type and whether it
    /// is passed by reference.
    fn read_typed(&mut self, depth: u32) -> Option<(String, bool)> {
        self.skip_modifiers()?;
        let mut peek = self.reader;
        if peek.u8()? == ELEMENT_BYREF {
            self.reader = peek;
            return Some((self.read_type(depth)?, true));
        }
        Some((self.read_type(depth)?, false))
    }

    /// Skip `CMOD_REQD` and `CMOD_OPT` entries: they change what the compiler
    /// accepts, not the type.
    fn skip_modifiers(&mut self) -> Option<()> {
        loop {
            let mut peek = self.reader;
            match peek.u8()? {
                ELEMENT_CMOD_REQD | ELEMENT_CMOD_OPT => {
                    self.reader = peek;
                    self.reader.compressed()?;
                }
                _ => return Some(()),
            }
        }
    }

    fn read_type(&mut self, depth: u32) -> Option<String> {
        if depth >= MAX_SIGNATURE_DEPTH {
            return None;
        }
        let element = self.reader.u8()?;
        if let Some(name) = primitive_name(element) {
            return Some(name.to_string());
        }
        match element {
            // CLASS, VALUETYPE.
            0x11 | 0x12 => self.read_named(depth),
            // PTR, BYREF, PINNED.
            0x0F | 0x10 | 0x45 => {
                self.skip_modifiers()?;
                self.read_type(depth + 1)
            }
            // SZARRAY.
            0x1D => {
                self.skip_modifiers()?;
                Some(format!("{} EXTENT", self.read_type(depth + 1)?))
            }
            0x14 => self.read_array(depth),
            0x15 => self.read_generic_instance(depth),
            // VAR, MVAR.
            0x13 => self.read_generic_parameter(self.scope.type_params, "T"),
            0x1E => self.read_generic_parameter(self.scope.method_params, "M"),
            // FNPTR: a native-int sized value.
            0x1B => {
                self.skip_function_pointer()?;
                Some("INT64".to_string())
            }
            // CMOD_REQD, CMOD_OPT, SENTINEL.
            0x1F | 0x20 => {
                self.reader.compressed()?;
                self.read_type(depth + 1)
            }
            0x41 => self.read_type(depth + 1),
            _ => None,
        }
    }

    fn read_named(&mut self, depth: u32) -> Option<String> {
        let coded = self.reader.compressed()?;
        let name = self
            .names
            .type_name(coded, self.scope.type_params, depth + 1)?;
        // `System.Decimal` is the ABL `DECIMAL`.
        Some(if name == "System.Decimal" {
            "DECIMAL".to_string()
        } else {
            name
        })
    }

    fn read_array(&mut self, depth: u32) -> Option<String> {
        let element = self.read_type(depth + 1)?;
        let rank = self.reader.compressed()?;
        if rank > MAX_SIGNATURE_ITEMS {
            return None;
        }
        for _ in 0..2 {
            // The sizes, then the lower bounds: a count and that many values.
            let count = self.reader.compressed()?;
            if count > MAX_SIGNATURE_ITEMS {
                return None;
            }
            for _ in 0..count {
                self.reader.compressed()?;
            }
        }
        Some(format!("{element} EXTENT"))
    }

    fn read_generic_instance(&mut self, depth: u32) -> Option<String> {
        let kind = self.reader.u8()?;
        if kind != 0x11 && kind != 0x12 {
            return None;
        }
        let coded = self.reader.compressed()?;
        let base = self
            .names
            .type_name(coded, self.scope.type_params, depth + 1)?;
        let count = self.reader.compressed()?;
        if count == 0 || count > MAX_SIGNATURE_ITEMS {
            return None;
        }
        let mut arguments = Vec::new();
        for _ in 0..count {
            arguments.push(self.read_type(depth + 1)?);
        }
        Some(format!("{base}<{}>", arguments.join(", ")))
    }

    fn read_generic_parameter(&mut self, names: &[String], prefix: &str) -> Option<String> {
        let number = self.reader.compressed()?;
        let index = usize::try_from(number).ok()?;
        Some(
            names
                .get(index)
                .cloned()
                .unwrap_or_else(|| format!("{prefix}{number}")),
        )
    }

    fn skip_function_pointer(&mut self) -> Option<()> {
        let flags = self.reader.u8()?;
        if flags & GENERIC != 0 {
            self.reader.compressed()?;
        }
        let count = self.reader.compressed()?;
        if count > MAX_SIGNATURE_ITEMS {
            return None;
        }
        self.read_typed(MAX_SIGNATURE_DEPTH - 8)?;
        for _ in 0..count {
            self.read_typed(MAX_SIGNATURE_DEPTH - 8)?;
        }
        Some(())
    }
}

/// The ABL name of a primitive element type.
fn primitive_name(element: u8) -> Option<&'static str> {
    Some(match element {
        0x01 => "VOID",
        0x02 => "LOGICAL",
        0x03 | 0x0E => "CHARACTER",
        0x04..=0x08 => "INTEGER",
        0x09..=0x0B | 0x18 | 0x19 => "INT64",
        0x0C | 0x0D => "DECIMAL",
        0x1C => "System.Object",
        0x16 => "System.TypedReference",
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Names;

    impl TypeNames for Names {
        fn type_name(&self, coded: u32, _: &[String], _: u32) -> Option<String> {
            match coded {
                // TypeDef row 1, TypeRef row 1, TypeRef row 2.
                0x04 => Some("Demo.Widget".to_string()),
                0x05 => Some("System.Windows.Forms.Control".to_string()),
                0x09 => Some("System.Collections.Generic.List".to_string()),
                _ => None,
            }
        }
    }

    fn scope() -> Scope<'static> {
        Scope {
            type_params: &[],
            method_params: &[],
        }
    }

    #[test]
    fn a_void_method_with_a_string_and_a_ref_integer() {
        // HASTHIS, two parameters, VOID, STRING, BYREF I4.
        let blob = [0x20, 0x02, 0x01, 0x0E, 0x10, 0x08];
        let sig = method_signature(&blob, &Names, &scope()).unwrap();
        assert!(sig.has_this);
        assert_eq!(sig.return_type, "VOID");
        assert_eq!(
            sig.params,
            vec![
                ("CHARACTER".to_string(), false),
                ("INTEGER".to_string(), true)
            ]
        );
    }

    #[test]
    fn classes_arrays_and_generic_instances() {
        // CLASS Control, SZARRAY STRING, GENERICINST CLASS List<I8>.
        let blob = [
            0x00, 0x02, 0x12, 0x05, 0x1D, 0x0E, 0x15, 0x12, 0x09, 0x01, 0x0A,
        ];
        let sig = method_signature(&blob, &Names, &scope()).unwrap();
        assert!(!sig.has_this);
        assert_eq!(sig.return_type, "System.Windows.Forms.Control");
        assert_eq!(sig.params[0].0, "CHARACTER EXTENT");
        assert_eq!(sig.params[1].0, "System.Collections.Generic.List<INT64>");
    }

    #[test]
    fn generic_parameters_use_the_names_in_scope() {
        let type_params = vec!["TKey".to_string()];
        let method_params = vec!["TResult".to_string()];
        let scope = Scope {
            type_params: &type_params,
            method_params: &method_params,
        };
        // Generic method: one generic parameter, one parameter, returns MVAR 0.
        let blob = [0x30, 0x01, 0x01, 0x1E, 0x00, 0x13, 0x00];
        let sig = method_signature(&blob, &Names, &scope).unwrap();
        assert_eq!(sig.return_type, "TResult");
        assert_eq!(sig.params[0].0, "TKey");
    }

    #[test]
    fn a_property_signature_with_an_index_parameter() {
        // PROPERTY | HASTHIS, one index parameter I4, type STRING.
        let blob = [0x28, 0x01, 0x0E, 0x08];
        let sig = property_signature(&blob, &Names, &scope()).unwrap();
        assert!(sig.has_this);
        assert_eq!(sig.property_type, "CHARACTER");
        assert_eq!(sig.index_params, vec!["INTEGER".to_string()]);
    }

    #[test]
    fn a_field_signature_skips_custom_modifiers() {
        // FIELD, CMOD_OPT TypeDef 1, then BOOLEAN.
        let blob = [0x06, 0x20, 0x04, 0x02];
        assert_eq!(
            field_signature(&blob, &Names, &scope()).as_deref(),
            Some("LOGICAL")
        );
    }

    #[test]
    fn decimal_value_type_maps_to_the_abl_decimal() {
        struct DecimalNames;
        impl TypeNames for DecimalNames {
            fn type_name(&self, _: u32, _: &[String], _: u32) -> Option<String> {
                Some("System.Decimal".to_string())
            }
        }
        let blob = [0x06, 0x11, 0x05];
        assert_eq!(
            field_signature(&blob, &DecimalNames, &scope()).as_deref(),
            Some("DECIMAL")
        );
    }

    #[test]
    fn malformed_signatures_give_none() {
        let cases: [&[u8]; 8] = [
            &[],
            &[0x20],
            &[0x20, 0x01],
            &[0x20, 0x01, 0x01],
            &[0x20, 0xFF, 0x01],
            &[0x00, 0x00, 0x14],
            &[0x00, 0x00, 0x12, 0x7F],
            &[0x06],
        ];
        for blob in cases {
            assert_eq!(
                method_signature(blob, &Names, &scope()),
                None,
                "{blob:02x?}"
            );
        }
        assert_eq!(field_signature(&[0x06], &Names, &scope()), None);
        assert_eq!(property_signature(&[0x20, 0x00], &Names, &scope()), None);
    }

    #[test]
    fn deep_nesting_stops_at_the_limit() {
        // PTR chain longer than the depth bound.
        let mut blob = vec![0x06];
        blob.extend(std::iter::repeat_n(0x0F, 40));
        blob.push(0x08);
        assert_eq!(field_signature(&blob, &Names, &scope()), None);
        let mut shallow = vec![0x06];
        shallow.extend(std::iter::repeat_n(0x0F, 10));
        shallow.push(0x08);
        assert_eq!(
            field_signature(&shallow, &Names, &scope()).as_deref(),
            Some("INTEGER")
        );
    }

    #[test]
    fn type_specs_name_a_generic_instance() {
        let blob = [0x15, 0x12, 0x09, 0x01, 0x0E];
        assert_eq!(
            type_spec(&blob, &Names, &scope(), 0).as_deref(),
            Some("System.Collections.Generic.List<CHARACTER>")
        );
    }
}
