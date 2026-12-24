//! The type of a member as text: the words of the reflected catalog (read strictly) and the
//! text of the documentation (read leniently, for the rows that only the documentation has).

use std::collections::HashMap;

use oxabl_semantic::builtin::{BuiltinShape, PrimitiveTy};

use crate::builtin_blob::{ExtentModel, TypeRefModel};

/// What a type name needs: the types of the catalog, by folded name, and the type parameters of
/// the type that owns the member.
pub struct TypeCx<'a> {
    pub names: &'a HashMap<String, String>,
    pub type_params: &'a [String],
}

/// What a read of a type did that the report counts.
#[derive(Default, Debug, Clone, Copy)]
pub struct Reduced {
    /// A generic instance inside the arguments of another one, which the format does not hold.
    pub nested_arguments: usize,
}

pub fn fold(text: &str) -> String {
    text.to_ascii_lowercase()
}

/// Whether `name` is an ABL identifier: a letter or `_`, then letters, digits, `_` and `-`.
pub fn is_identifier(name: &str) -> bool {
    let mut bytes = name.bytes();
    bytes
        .next()
        .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
        && bytes.all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
}

/// A member name after the `Type:` prefix that a page can put before it.
pub fn strip_type_prefix(name: &str) -> &str {
    match name.split_once(':') {
        Some((head, tail)) if is_identifier(head) => tail,
        _ => name,
    }
}

pub fn primitive(word: &str) -> Option<PrimitiveTy> {
    Some(match word {
        "INTEGER" => PrimitiveTy::Integer,
        "INT64" => PrimitiveTy::Int64,
        "DECIMAL" => PrimitiveTy::Decimal,
        "CHARACTER" => PrimitiveTy::Character,
        "LONGCHAR" => PrimitiveTy::Longchar,
        "LOGICAL" => PrimitiveTy::Logical,
        "DATE" => PrimitiveTy::Date,
        "DATETIME" => PrimitiveTy::Datetime,
        "DATETIME-TZ" => PrimitiveTy::DatetimeTz,
        "HANDLE" => PrimitiveTy::Handle,
        "ROWID" => PrimitiveTy::Rowid,
        "RECID" => PrimitiveTy::Recid,
        "RAW" => PrimitiveTy::Raw,
        "MEMPTR" => PrimitiveTy::Memptr,
        "CLOB" => PrimitiveTy::Clob,
        "BLOB" => PrimitiveTy::Blob,
        "COM-HANDLE" => PrimitiveTy::ComHandle,
        _ => return None,
    })
}

pub fn shape(word: &str) -> Option<BuiltinShape> {
    Some(match word {
        "BUFFER" => BuiltinShape::Buffer,
        "TABLE" => BuiltinShape::Table,
        "TABLE-HANDLE" => BuiltinShape::TableHandle,
        "DATASET" => BuiltinShape::Dataset,
        "DATASET-HANDLE" => BuiltinShape::DatasetHandle,
        _ => return None,
    })
}

/// The data types that the ABL has only for .NET signatures. The table has no primitive for
/// them, so each is a type outside it.
const NET_DATA_TYPES: [&str; 11] = [
    "BYTE",
    "DOUBLE",
    "FLOAT",
    "LONG",
    "SHORT",
    "SINGLE-CHARACTER",
    "UNSIGNED-BYTE",
    "UNSIGNED-INT",
    "UNSIGNED-INT64",
    "UNSIGNED-LONG",
    "UNSIGNED-SHORT",
];

/// The text without its extent, and the extent: `T EXTENT` and `T EXTENT 3`.
fn split_extent(text: &str) -> Result<(&str, ExtentModel), String> {
    if let Some(head) = text.strip_suffix(" EXTENT") {
        return Ok((head, ExtentModel::Indeterminate));
    }
    if let Some((head, size)) = text.rsplit_once(" EXTENT ") {
        let size: u32 = size
            .parse()
            .map_err(|_| format!("`{text}`: the size of the extent is not a number"))?;
        return Ok((head, ExtentModel::Fixed(size)));
    }
    Ok((text, ExtentModel::Scalar))
}

/// The parts of `a,b<c,d>,e` that a comma splits at the top level.
fn split_arguments(text: &str) -> Result<Vec<&str>, String> {
    let mut parts = Vec::new();
    let (mut depth, mut start) = (0usize, 0usize);
    for (at, byte) in text.bytes().enumerate() {
        match byte {
            b'<' => depth += 1,
            b'>' => {
                depth = depth
                    .checked_sub(1)
                    .ok_or_else(|| format!("`{text}`: a `>` that nothing opens"))?;
            }
            b',' if depth == 0 => {
                parts.push(&text[start..at]);
                start = at + 1;
            }
            _ => {}
        }
    }
    if depth != 0 {
        return Err(format!("`{text}`: a `<` that nothing closes"));
    }
    parts.push(&text[start..]);
    Ok(parts)
}

/// A type as the reflected catalog writes it: an ABL word, a type parameter, a class of the
/// catalog, or a class with arguments, and an extent. A word that names nothing is an error.
pub fn parse_strict(
    text: &str,
    cx: &TypeCx<'_>,
    reduced: &mut Reduced,
) -> Result<TypeRefModel, String> {
    let (base, extent) = split_extent(text)?;
    let Some(open) = base.find('<') else {
        return word(base, extent, cx);
    };
    let inner = base[open + 1..]
        .strip_suffix('>')
        .ok_or_else(|| format!("`{text}`: the arguments do not end with `>`"))?;
    let generic = class_of(&base[..open], cx)?;
    let mut args = Vec::new();
    for part in split_arguments(inner)? {
        args.push(argument(part, cx, reduced)?);
    }
    Ok(TypeRefModel::GenericInstance {
        base: generic,
        args,
        extent,
    })
}

/// An argument of a generic instance. The format holds no instance inside an instance, so an
/// inner instance keeps its generic type and loses its own arguments.
fn argument(text: &str, cx: &TypeCx<'_>, reduced: &mut Reduced) -> Result<TypeRefModel, String> {
    match text.find('<') {
        Some(open) => {
            reduced.nested_arguments += 1;
            Ok(TypeRefModel::Class(
                class_of(&text[..open], cx)?,
                ExtentModel::Scalar,
            ))
        }
        None => word(text, ExtentModel::Scalar, cx),
    }
}

fn class_of(name: &str, cx: &TypeCx<'_>) -> Result<String, String> {
    cx.names
        .get(&fold(name))
        .cloned()
        .ok_or_else(|| format!("the class `{name}` is not in the catalog"))
}

fn word(base: &str, extent: ExtentModel, cx: &TypeCx<'_>) -> Result<TypeRefModel, String> {
    let scalar = |model: TypeRefModel| {
        if extent == ExtentModel::Scalar {
            Ok(model)
        } else {
            Err(format!("`{base}` has no extent"))
        }
    };
    match base {
        "VOID" => return scalar(TypeRefModel::Void),
        "ANY" => return scalar(TypeRefModel::Any),
        _ => {}
    }
    if let Some(found) = shape(base) {
        return scalar(TypeRefModel::Shape(found));
    }
    if let Some(found) = primitive(base) {
        return Ok(TypeRefModel::Primitive(found, extent));
    }
    if let Some(index) = cx.type_params.iter().position(|name| name == base) {
        let index = u8::try_from(index).map_err(|_| format!("`{base}`: too many parameters"))?;
        return Ok(TypeRefModel::TypeParam(index, extent));
    }
    if NET_DATA_TYPES.contains(&base) {
        return Ok(TypeRefModel::External(base.to_string(), extent));
    }
    if base.bytes().all(|b| b.is_ascii_uppercase() || b == b'-') && !base.contains('.') {
        return Err(format!("`{base}` is a word that the catalog does not know"));
    }
    if !cx.names.contains_key(&fold(base)) && crate::is_net_name(base) {
        return Ok(TypeRefModel::External(base.to_string(), extent));
    }
    Ok(TypeRefModel::Class(class_of(base, cx)?, extent))
}

/// The type text of a documentation page, which holds the text of the page and not a clean type.
/// A page adds the kind of a type to it (`Progress.Lang.Enum class`, `CLASS System.Enum`) and
/// writes `EXTENT` after an array type. A text that is no type name is `Unknown`.
pub fn parse_docs(raw: &str, cx: &TypeCx<'_>) -> TypeRefModel {
    let words: Vec<&str> = raw.split_whitespace().collect();
    let (indeterminate, words) = match words.split_last() {
        Some((&"EXTENT", rest)) => (true, rest),
        _ => (false, &words[..]),
    };
    let words = match words {
        [first, rest @ ..] if first.eq_ignore_ascii_case("CLASS") && !rest.is_empty() => rest,
        _ => words,
    };
    let words = match words {
        [rest @ .., last]
            if !rest.is_empty()
                && ["class", "interface", "enumeration"]
                    .iter()
                    .any(|kind| last.eq_ignore_ascii_case(kind)) =>
        {
            rest
        }
        _ => words,
    };
    let [name] = words else {
        return TypeRefModel::Unknown;
    };
    let (name, array) = match name.strip_suffix("[]") {
        Some(head) => (head, true),
        None => (*name, false),
    };
    let extent = if indeterminate || array {
        ExtentModel::Indeterminate
    } else {
        ExtentModel::Scalar
    };
    docs_name(name, extent, cx)
}

fn docs_name(name: &str, extent: ExtentModel, cx: &TypeCx<'_>) -> TypeRefModel {
    // The arguments of a generic type are not read from a page.
    let base = name.split_once('<').map_or(name, |(head, _)| head);
    if name.contains('<') && !name.ends_with('>') || !base.split('.').all(is_identifier) {
        return TypeRefModel::Unknown;
    }
    let upper = base.to_ascii_uppercase();
    let scalar = extent == ExtentModel::Scalar;
    if upper == "VOID" && scalar {
        return TypeRefModel::Void;
    }
    if upper == "ANY" && scalar {
        return TypeRefModel::Any;
    }
    if let Some(found) = shape(&upper).filter(|_| scalar) {
        return TypeRefModel::Shape(found);
    }
    if let Some(found) = primitive(&upper) {
        return TypeRefModel::Primitive(found, extent);
    }
    if let Some(index) = cx.type_params.iter().position(|param| param == base) {
        return u8::try_from(index).map_or(TypeRefModel::Unknown, |index| {
            TypeRefModel::TypeParam(index, extent)
        });
    }
    if let Some(class) = cx.names.get(&fold(base)) {
        return TypeRefModel::Class(class.clone(), extent);
    }
    if base.contains('.') {
        return TypeRefModel::External(base.to_string(), extent);
    }
    TypeRefModel::Unknown
}
