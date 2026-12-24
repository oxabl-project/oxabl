//! The catalog text: canonical class names, sorted members, one member on one line.

use super::dump::{
    Access, Data, Extent, Flags, MemberKind, Mode, Node, Param, Reflected, Ty, fail, fold,
};
use super::merge::Release;
use oxabl_codegen::is_net_name;
use serde::Serialize;
use std::collections::{BTreeMap, HashMap};

const INDENT_ITEM: &str = "      ";
const INDENT_KEY: &str = "     ";

/// What a class name needs to be written: the catalog spelling of each type
/// (by folded name) and the names of the type parameters of the type.
pub struct Context<'a> {
    pub names: &'a HashMap<String, String>,
    pub type_params: &'a [String],
    /// The other installation that the dump is of.
    pub source: Option<&'a str>,
}

#[derive(Serialize)]
struct FlagsJson {
    #[serde(rename = "static")]
    is_static: bool,
    #[serde(rename = "abstract")]
    is_abstract: bool,
    #[serde(rename = "final")]
    is_final: bool,
    #[serde(rename = "override")]
    is_override: bool,
}

impl From<Flags> for FlagsJson {
    fn from(flags: Flags) -> Self {
        FlagsJson {
            is_static: flags.is_static,
            is_abstract: flags.is_abstract,
            is_final: flags.is_final,
            is_override: flags.is_override,
        }
    }
}

fn is_false(value: &bool) -> bool {
    !*value
}

#[derive(Serialize)]
struct ParamJson {
    mode: &'static str,
    name: String,
    #[serde(rename = "type")]
    ty: String,
    #[serde(skip_serializing_if = "is_false")]
    append: bool,
    #[serde(skip_serializing_if = "is_false")]
    bind: bool,
    #[serde(skip_serializing_if = "is_false")]
    by_reference: bool,
}

#[derive(Serialize)]
struct ConstructorJson {
    access: &'static str,
    params: Vec<ParamJson>,
}

#[derive(Serialize)]
struct MethodJson {
    name: String,
    access: &'static str,
    #[serde(flatten)]
    flags: FlagsJson,
    returns: String,
    params: Vec<ParamJson>,
}

#[derive(Serialize)]
struct PropertyJson {
    name: String,
    access: &'static str,
    #[serde(flatten)]
    flags: FlagsJson,
    #[serde(rename = "type")]
    ty: String,
    get: Option<&'static str>,
    set: Option<&'static str>,
}

#[derive(Serialize)]
struct EventJson {
    name: String,
    access: &'static str,
    #[serde(flatten)]
    flags: FlagsJson,
    params: Vec<ParamJson>,
}

#[derive(Serialize)]
struct VariableJson {
    name: String,
    access: &'static str,
    #[serde(flatten)]
    flags: FlagsJson,
    #[serde(rename = "type")]
    ty: String,
}

#[derive(Serialize)]
struct EnumJson<'a> {
    name: &'a str,
    value: i64,
}

#[derive(Serialize)]
struct HeadJson {
    name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    source: Option<String>,
    kind: &'static str,
    documented: bool,
    complete: bool,
    #[serde(rename = "abstract")]
    is_abstract: bool,
    #[serde(rename = "final")]
    is_final: bool,
    flags_enum: bool,
    inherits: Option<String>,
    implements: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    type_params: Option<Vec<String>>,
}

#[derive(Serialize)]
struct NotLoadedJson<'a> {
    name: &'a str,
    not_loaded: u32,
    complete: bool,
    #[serde(skip_serializing_if = "<[String]>::is_empty")]
    tried: &'a [String],
}

/// One item of a section with the key it sorts by.
struct Item {
    name: String,
    types: String,
    json: String,
}

/// `tried` names the other installations on which the type does not load either.
pub fn not_loaded_text(name: &str, number: u32, tried: &[String]) -> Result<String, String> {
    json(&NotLoadedJson {
        name,
        not_loaded: number,
        // The members of a type that does not load are unknown.
        complete: false,
        tried,
    })
    .map(|text| format!("    {text}"))
}

/// The two facts of a type that the filter decides.
#[derive(Clone, Copy)]
pub struct Head {
    pub documented: bool,
    pub complete: bool,
}

/// The text of one loaded type, at an indent of four spaces.
pub fn type_text(ctx: &Context, head: Head, t: &Reflected) -> Result<String, String> {
    let generic = !ctx.type_params.is_empty();
    assert_eq!(
        generic, t.flags.generic,
        "the caller reads the type parameters of a generic type"
    );
    let line = t.line;
    let head = HeadJson {
        name: spelled(ctx, line, &t.name)?,
        source: ctx.source.map(str::to_string),
        kind: t.kind.word(),
        documented: head.documented,
        complete: head.complete,
        is_abstract: t.flags.is_abstract,
        is_final: t.flags.is_final,
        flags_enum: t.flags.flags_enum,
        inherits: match &t.super_class {
            Some(parent) => Some(node_text(ctx, parent.line, &parent.value)?),
            None => None,
        },
        implements: sorted_texts(ctx, &t.implements)?,
        type_params: generic.then(|| ctx.type_params.to_vec()),
    };
    let head = json(&head)?;
    let Some(open) = head.strip_suffix('}') else {
        return fail(line, "the JSON of a type is not an object");
    };
    let sections = [
        section("constructors", constructors(ctx, t)?),
        section("methods", members(ctx, t, MemberKind::Method)?),
        section("properties", members(ctx, t, MemberKind::Property)?),
        section("events", members(ctx, t, MemberKind::Event)?),
        section("variables", members(ctx, t, MemberKind::Variable)?),
        section("enum", enum_items(t)?),
    ];
    Ok(format!("    {open},\n{}}}", sections.join(",\n")))
}

fn json<T: Serialize>(value: &T) -> Result<String, String> {
    serde_json::to_string(value).map_err(|e| e.to_string())
}

fn section(key: &str, items: Vec<String>) -> String {
    if items.is_empty() {
        return format!("{INDENT_KEY}\"{key}\": []");
    }
    let lines: Vec<String> = items
        .iter()
        .map(|item| format!("{INDENT_ITEM}{item}"))
        .collect();
    format!(
        "{INDENT_KEY}\"{key}\": [\n{}\n{INDENT_KEY}]",
        lines.join(",\n")
    )
}

/// The items in order: by folded name, then by the text of the parameter
/// types, then by the JSON, so that the order never depends on the dump.
fn ordered(mut items: Vec<Item>) -> Vec<String> {
    items.sort_by(|a, b| (&a.name, &a.types, &a.json).cmp(&(&b.name, &b.types, &b.json)));
    items.into_iter().map(|item| item.json).collect()
}

fn constructors(ctx: &Context, t: &Reflected) -> Result<Vec<String>, String> {
    let mut items = Vec::new();
    for found in t
        .members
        .iter()
        .filter(|m| m.value.kind == MemberKind::Constructor)
    {
        let (params, types) = params_json(ctx, found.line, &found.value.params)?;
        let value = ConstructorJson {
            access: found.value.access.word(),
            params,
        };
        items.push(Item {
            name: String::new(),
            types,
            json: json(&value)?,
        });
    }
    Ok(ordered(items))
}

fn members(ctx: &Context, t: &Reflected, kind: MemberKind) -> Result<Vec<String>, String> {
    let mut items = Vec::new();
    for found in t.members.iter().filter(|m| m.value.kind == kind) {
        let line = found.line;
        let m = &found.value;
        let (params, types) = params_json(ctx, line, &m.params)?;
        let ty = match &m.ty {
            Some(ty) => ty_text(ctx, line, ty)?,
            None => String::new(),
        };
        let (name, access, flags) = (m.name.clone(), m.access.word(), FlagsJson::from(m.flags));
        let text = match kind {
            MemberKind::Method => json(&MethodJson {
                name,
                access,
                flags,
                returns: ty,
                params,
            }),
            MemberKind::Property => json(&PropertyJson {
                name,
                access,
                flags,
                ty,
                get: m.getter.map(Access::word),
                set: m.setter.map(Access::word),
            }),
            MemberKind::Event => json(&EventJson {
                name,
                access,
                flags,
                params,
            }),
            _ => json(&VariableJson {
                name,
                access,
                flags,
                ty,
            }),
        }?;
        items.push(Item {
            name: fold(&m.name),
            types,
            json: text,
        });
    }
    Ok(ordered(items))
}

/// The parameters, and the text of their types for the sort key.
fn params_json(
    ctx: &Context,
    line: usize,
    params: &[Param],
) -> Result<(Vec<ParamJson>, String), String> {
    let mut out = Vec::with_capacity(params.len());
    let mut types = Vec::with_capacity(params.len());
    for param in params {
        let ty = ty_text(ctx, line, &param.ty)?;
        let Mode {
            direction,
            append,
            bind,
            by_reference,
        } = param.mode;
        types.push(ty.clone());
        out.push(ParamJson {
            mode: direction,
            name: param.name.clone(),
            ty,
            append,
            bind,
            by_reference,
        });
    }
    Ok((out, types.join(";")))
}

fn enum_items(t: &Reflected) -> Result<Vec<String>, String> {
    // The order of `GetEnumNames` stays.
    t.enum_values
        .iter()
        .map(|(name, value)| {
            json(&EnumJson {
                name,
                value: *value,
            })
        })
        .collect()
}

fn sorted_texts(
    ctx: &Context,
    nodes: &[super::dump::Located<Node>],
) -> Result<Vec<String>, String> {
    let mut texts = nodes
        .iter()
        .map(|found| node_text(ctx, found.line, &found.value))
        .collect::<Result<Vec<String>, String>>()?;
    texts.sort_by_key(|text| fold(text));
    Ok(texts)
}

/// The catalog spelling of a class name. A .NET type is not in the catalog and is written as the
/// runtime gives it; any other name with no catalog type is an error.
fn spelled(ctx: &Context, line: usize, name: &str) -> Result<String, String> {
    match ctx.names.get(&fold(name)) {
        Some(spelling) => Ok(spelling.clone()),
        None if is_net_name(name) => Ok(name.to_string()),
        None => fail(
            line,
            format!("the class name `{name}` names no catalog type"),
        ),
    }
}

fn node_text(ctx: &Context, line: usize, node: &Node) -> Result<String, String> {
    match node {
        Node::Param(index) => match ctx.type_params.get(*index) {
            Some(name) => Ok(name.clone()),
            None => fail(
                line,
                format!(
                    "type parameter {index} of a type with {}",
                    ctx.type_params.len()
                ),
            ),
        },
        Node::Class { name, args } => {
            let mut text = spelled(ctx, line, name)?;
            if !args.is_empty() {
                let args: Result<Vec<String>, String> =
                    args.iter().map(|arg| node_text(ctx, line, arg)).collect();
                text = format!("{text}<{}>", args?.join(","));
            }
            Ok(text)
        }
    }
}

fn ty_text(ctx: &Context, line: usize, ty: &Ty) -> Result<String, String> {
    let mut text = match (&ty.data, &ty.class) {
        (Data::Word(word), _) => (*word).to_string(),
        (Data::Object, Some(class)) => node_text(ctx, line, class)?,
        (Data::Object, None) => return fail(line, "an Object type without a class"),
    };
    match ty.extent {
        Extent::Scalar => {}
        Extent::Indeterminate => text.push_str(" EXTENT"),
        Extent::Fixed(size) => text.push_str(&format!(" EXTENT {size}")),
    }
    Ok(text)
}

/// The whole file.
pub fn file_text(
    openedge: &str,
    proversion: &str,
    sources: &BTreeMap<String, Release>,
    types: &[String],
) -> Result<String, String> {
    let list = if types.is_empty() {
        "[]".to_string()
    } else {
        format!("[\n{}\n  ]", types.join(",\n"))
    };
    let sources = if sources.is_empty() {
        String::new()
    } else {
        format!("\n  \"sources\": {},", json(sources)?)
    };
    Ok(format!(
        "{{\n  \"format\": 1,\n  \"openedge\": {},\n  \"proversion\": {},{sources}\n  \"types\": {list}\n}}\n",
        json(&openedge)?,
        json(&proversion)?,
    ))
}
