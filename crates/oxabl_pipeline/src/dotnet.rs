//! The project's catalog of .NET types, as the editor features read it: the
//! listing that type completion offers, and the text that completion and hover
//! show for a type and its members.
//!
//! The catalog itself is `oxabl_dotnet::DotnetCatalog`. It is read once with
//! the rest of the configuration ([`crate::PipelineConfig::dotnet`]) and shared
//! by every analysis that borrows the configuration.

use std::sync::{Arc, OnceLock};

use oxabl_dotnet::{
    CatalogError, DotnetCatalog, DotnetMember, DotnetMemberKind, DotnetParam, DotnetType,
    DotnetTypeKind,
};
use oxabl_semantic::{ClassKind, ClassListing};

/// A catalog of .NET types, with the listing of its types that type completion
/// reads. The listing is made on first use and kept: it holds one string for
/// each type, which a request must not copy again.
pub struct DotnetTypes {
    catalog: DotnetCatalog,
    listing: OnceLock<Arc<[ClassListing]>>,
    /// The hash of the text the catalog came from.
    content: OnceLock<blake3::Hash>,
}

impl DotnetTypes {
    pub fn new(catalog: DotnetCatalog) -> Self {
        DotnetTypes {
            catalog,
            listing: OnceLock::new(),
            content: OnceLock::new(),
        }
    }

    /// The catalog of the JSON text of a catalog file.
    pub fn from_json(text: &str) -> Result<Self, CatalogError> {
        let types = DotnetTypes::new(DotnetCatalog::from_json(text)?);
        types.content.get_or_init(|| blake3::hash(text.as_bytes()));
        Ok(types)
    }

    /// A hash that changes when the catalog does, for a cache of what an
    /// analysis made with it. It is the hash of the file for a catalog of a
    /// file, so two processes that read the same file have the same hash.
    pub fn content_hash(&self) -> blake3::Hash {
        *self.content.get_or_init(|| {
            let mut hasher = blake3::Hasher::new();
            let written = serde_json::to_writer(&mut hasher, &self.catalog);
            assert!(written.is_ok(), "a catalog is always JSON");
            hasher.finalize()
        })
    }

    pub fn catalog(&self) -> &DotnetCatalog {
        &self.catalog
    }

    /// The types of the catalog as the listing that type completion reads.
    pub(crate) fn class_listing(&self) -> Arc<[ClassListing]> {
        Arc::clone(self.listing.get_or_init(|| {
            self.catalog
                .types()
                .iter()
                .map(|ty| ClassListing {
                    name: ty.name.clone(),
                    kind: Some(class_kind(ty.kind)),
                    is_abstract: false,
                    is_final: ty.is_final,
                })
                .collect()
        }))
    }
}

impl std::fmt::Debug for DotnetTypes {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("DotnetTypes")
            .field("types", &self.catalog.types().len())
            .finish()
    }
}

/// A struct is a class to ABL: it is made with `NEW` and held in a variable.
fn class_kind(kind: DotnetTypeKind) -> ClassKind {
    match kind {
        DotnetTypeKind::Class | DotnetTypeKind::Struct => ClassKind::Class,
        DotnetTypeKind::Interface => ClassKind::Interface,
        DotnetTypeKind::Enum => ClassKind::Enum,
    }
}

/// The parameters of a member as ABL writes them: `INPUT name AS TYPE`.
pub(crate) fn parameters_text(params: &[DotnetParam]) -> String {
    params
        .iter()
        .map(|param| {
            format!(
                "{} {} AS {}",
                param.mode.keyword(),
                param.name,
                param.type_name
            )
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// The short text after a member's name in a completion list.
pub(crate) fn member_detail(member: &DotnetMember, overloads: usize) -> String {
    let statik = if member.is_static { "STATIC " } else { "" };
    let ty = member.return_type.as_deref().unwrap_or("?");
    match member.kind {
        DotnetMemberKind::Method | DotnetMemberKind::Constructor => {
            let more = match overloads.saturating_sub(1) {
                0 => String::new(),
                1 => " (+1 overload)".to_string(),
                n => format!(" (+{n} overloads)"),
            };
            format!(
                "METHOD {statik}{ty} ({}){more}",
                short_parameters(&member.params)
            )
        }
        DotnetMemberKind::Property => {
            let access = if member.read_only {
                ", read-only"
            } else if member.write_only {
                ", write-only"
            } else {
                ""
            };
            format!("{statik}{ty}{access}")
        }
        DotnetMemberKind::Field => format!("{statik}{ty}"),
        DotnetMemberKind::Event => format!("EVENT {ty}"),
        DotnetMemberKind::EnumValue => ty.to_string(),
    }
}

/// The parameter types only, for the narrow text of a completion item.
fn short_parameters(params: &[DotnetParam]) -> String {
    params
        .iter()
        .map(|param| param.type_name.as_str())
        .collect::<Vec<_>>()
        .join(", ")
}

/// The hover of a member: its signature in ABL's words, and where it is
/// declared. `overloads` are the other declarations of the name on the same
/// type, shown after the first.
pub(crate) fn member_hover(
    owner: &DotnetType,
    member: &DotnetMember,
    overloads: &[&DotnetMember],
) -> String {
    let mut text = String::from("```abl\n");
    for declaration in std::iter::once(member).chain(overloads.iter().copied()) {
        text.push_str(&member_signature(owner, declaration));
        text.push('\n');
    }
    text.push_str("```\n\n");
    text.push_str(&format!(
        "{} of the .NET type `{}` (assembly `{}`)",
        capitalized(member.kind.word()),
        owner.name,
        owner.assembly
    ));
    text
}

/// One declaration of a member, written as ABL would declare it.
fn member_signature(owner: &DotnetType, member: &DotnetMember) -> String {
    let statik = if member.is_static { " STATIC" } else { "" };
    let ty = member.return_type.as_deref().unwrap_or("VOID");
    match member.kind {
        DotnetMemberKind::Method => format!(
            "METHOD PUBLIC{statik} {ty} {}({})",
            member.name,
            parameters_text(&member.params)
        ),
        DotnetMemberKind::Constructor => format!(
            "CONSTRUCTOR PUBLIC {}({})",
            member.name,
            parameters_text(&member.params)
        ),
        DotnetMemberKind::Property => {
            let index = if member.params.is_empty() {
                String::new()
            } else {
                format!("[{}]", parameters_text(&member.params))
            };
            let access = if member.read_only {
                " GET"
            } else if member.write_only {
                " SET"
            } else {
                ""
            };
            format!(
                "PROPERTY PUBLIC{statik} {ty} {}{index}{access}",
                member.name
            )
        }
        DotnetMemberKind::Field => format!("FIELD PUBLIC{statik} {ty} {}", member.name),
        DotnetMemberKind::Event => format!("EVENT PUBLIC{statik} {} ({ty})", member.name),
        DotnetMemberKind::EnumValue => format!("{}:{}", owner.name, member.name),
    }
}

/// The hover of a type: its header in ABL's words, and its assembly.
pub(crate) fn type_hover(ty: &DotnetType) -> String {
    let mut header = String::new();
    if ty.is_final && ty.kind == DotnetTypeKind::Class {
        header.push_str("FINAL ");
    }
    let keyword = match ty.kind {
        DotnetTypeKind::Class | DotnetTypeKind::Struct => "CLASS",
        DotnetTypeKind::Interface => "INTERFACE",
        DotnetTypeKind::Enum => "ENUM",
    };
    header.push_str(&format!("{keyword} {}", ty.name));
    if !ty.type_params.is_empty() {
        header.push_str(&format!("<{}>", ty.type_params.join(", ")));
    }
    if let Some(base) = &ty.inherits
        && !matches!(ty.kind, DotnetTypeKind::Enum | DotnetTypeKind::Struct)
    {
        header.push_str(&format!(" INHERITS {base}"));
    }
    if !ty.implements.is_empty() {
        let word = if ty.kind == DotnetTypeKind::Interface {
            "INHERITS"
        } else {
            "IMPLEMENTS"
        };
        header.push_str(&format!(" {word} {}", ty.implements.join(", ")));
    }
    let kind = match ty.kind {
        DotnetTypeKind::Struct => "value type",
        other => other.word(),
    };
    format!(
        "```abl\n{header}\n```\n\n.NET {kind} in assembly `{}`, with {} public member{}",
        ty.assembly,
        ty.members.len(),
        if ty.members.len() == 1 { "" } else { "s" }
    )
}

fn capitalized(word: &str) -> String {
    let mut chars = word.chars();
    match chars.next() {
        Some(first) => first.to_uppercase().chain(chars).collect(),
        None => String::new(),
    }
}
