//! The two files that the join reads: the committed reflected catalog and the documentation
//! crawl. Each reader keeps only the keys that the join uses. The reflected file is read in
//! strict form (an unknown key is an error), because the join trusts every fact in it.

use std::collections::BTreeMap;

use serde::Deserialize;

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedFile {
    pub format: u32,
    pub openedge: String,
    pub proversion: String,
    /// The other installations that a type can come from, by name.
    #[serde(default)]
    pub sources: BTreeMap<String, ReflectedSource>,
    pub types: Vec<ReflectedType>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedSource {
    pub openedge: String,
    pub proversion: String,
}

impl ReflectedFile {
    /// Each source that a type names is in `sources`, of the version of the file.
    pub fn check_sources(&self) -> Result<(), String> {
        for (name, source) in &self.sources {
            if source.proversion != self.proversion
                || !source.openedge.starts_with(&source.proversion)
            {
                return Err(format!(
                    "the source `{name}` is not of the version {}",
                    self.proversion
                ));
            }
        }
        for ty in &self.types {
            let mut named = ty.source.iter().chain(&ty.tried);
            if let Some(unknown) = named.find(|name| !self.sources.contains_key(*name)) {
                return Err(format!("{}: no source `{unknown}` in the file", ty.name));
            }
        }
        Ok(())
    }
}

/// A loaded type has every list, and a type that does not load has `name`, `not_loaded` and
/// `complete` only.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedType {
    pub name: String,
    pub complete: bool,
    pub not_loaded: Option<u32>,
    /// The other installation that the facts come from.
    pub source: Option<String>,
    /// The other installations on which a type that does not load was tried too.
    #[serde(default)]
    pub tried: Vec<String>,
    pub kind: Option<String>,
    #[serde(default)]
    pub documented: bool,
    #[serde(default, rename = "abstract")]
    pub is_abstract: bool,
    #[serde(default, rename = "final")]
    pub is_final: bool,
    #[serde(default)]
    pub flags_enum: bool,
    pub inherits: Option<String>,
    #[serde(default)]
    pub implements: Vec<String>,
    #[serde(default)]
    pub type_params: Vec<String>,
    #[serde(default)]
    pub constructors: Vec<ReflectedConstructor>,
    #[serde(default)]
    pub methods: Vec<ReflectedMethod>,
    #[serde(default)]
    pub properties: Vec<ReflectedProperty>,
    #[serde(default)]
    pub events: Vec<ReflectedEvent>,
    #[serde(default)]
    pub variables: Vec<ReflectedVariable>,
    #[serde(default, rename = "enum")]
    pub enum_values: Vec<ReflectedEnumValue>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedParam {
    pub mode: String,
    pub name: String,
    #[serde(rename = "type")]
    pub ty: String,
    #[serde(default)]
    pub append: bool,
    #[serde(default)]
    pub bind: bool,
    #[serde(default)]
    pub by_reference: bool,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedConstructor {
    pub access: String,
    pub params: Vec<ReflectedParam>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedMethod {
    pub name: String,
    pub access: String,
    #[serde(rename = "static")]
    pub is_static: bool,
    #[serde(rename = "abstract")]
    pub is_abstract: bool,
    #[serde(rename = "final")]
    pub is_final: bool,
    #[serde(rename = "override")]
    pub is_override: bool,
    pub returns: String,
    pub params: Vec<ReflectedParam>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedProperty {
    pub name: String,
    pub access: String,
    #[serde(rename = "static")]
    pub is_static: bool,
    #[serde(rename = "abstract")]
    pub is_abstract: bool,
    #[serde(rename = "final")]
    pub is_final: bool,
    #[serde(rename = "override")]
    pub is_override: bool,
    #[serde(rename = "type")]
    pub ty: String,
    pub get: Option<String>,
    pub set: Option<String>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedEvent {
    pub name: String,
    pub access: String,
    #[serde(rename = "static")]
    pub is_static: bool,
    #[serde(rename = "abstract")]
    pub is_abstract: bool,
    #[serde(rename = "final")]
    pub is_final: bool,
    #[serde(rename = "override")]
    pub is_override: bool,
    pub params: Vec<ReflectedParam>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedVariable {
    pub name: String,
    pub access: String,
    #[serde(rename = "static")]
    pub is_static: bool,
    #[serde(rename = "abstract")]
    pub is_abstract: bool,
    #[serde(rename = "final")]
    pub is_final: bool,
    #[serde(rename = "override")]
    pub is_override: bool,
    #[serde(rename = "type")]
    pub ty: String,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReflectedEnumValue {
    pub name: String,
    pub value: i64,
}

/// The documentation crawl: the documented types by their name with the type parameters
/// (`Progress.Collections.List<T>`), and what each bundle of pages says about its version.
#[derive(Debug, Deserialize)]
pub struct CrawlFile {
    pub bundle_ids: Vec<String>,
    pub crawls: Vec<CrawlRecord>,
    pub types: BTreeMap<String, CrawlType>,
}

#[derive(Debug, Deserialize)]
pub struct CrawlRecord {
    pub bundle_id: String,
    #[serde(default)]
    pub docs_version: String,
    #[serde(default)]
    pub docs_last_modified: String,
    #[serde(default)]
    pub crawled_at: String,
}

impl CrawlFile {
    /// Fail unless every bundle of the index has a record with a docs version, a last modified
    /// date and a crawl time. An index that mixes crawls cannot say which docs a type comes from.
    pub fn check_crawls(&self) -> Result<(), String> {
        for bundle in &self.bundle_ids {
            let crawl = self
                .crawls
                .iter()
                .find(|record| &record.bundle_id == bundle)
                .ok_or_else(|| format!("bundle `{bundle}` has no crawl record"))?;
            for (field, value) in [
                ("docs_version", &crawl.docs_version),
                ("docs_last_modified", &crawl.docs_last_modified),
                ("crawled_at", &crawl.crawled_at),
            ] {
                if value.is_empty() {
                    return Err(format!("bundle `{bundle}` has no `{field}`"));
                }
            }
        }
        Ok(())
    }
}

#[derive(Debug, Deserialize)]
pub struct CrawlType {
    pub kind: String,
    pub page: String,
    pub inherits: Option<String>,
    #[serde(default)]
    pub implements: Vec<String>,
    #[serde(default)]
    pub is_abstract: bool,
    #[serde(default)]
    pub is_final: bool,
    #[serde(default)]
    pub constructors: Vec<CrawlMember>,
    #[serde(default)]
    pub methods: Vec<CrawlMember>,
    #[serde(default)]
    pub properties: Vec<CrawlMember>,
    #[serde(default)]
    pub events: Vec<CrawlMember>,
    #[serde(default)]
    pub enum_members: Vec<String>,
}

#[derive(Debug, Deserialize)]
pub struct CrawlMember {
    pub name: String,
    pub return_type: Option<String>,
    #[serde(default)]
    pub params: Vec<CrawlParam>,
    #[serde(default)]
    pub is_static: bool,
    #[serde(default)]
    pub is_abstract: bool,
    #[serde(default)]
    pub is_final: bool,
}

#[derive(Debug, Deserialize)]
pub struct CrawlParam {
    pub name: Option<String>,
    pub type_name: String,
}

/// The four flags of a member, which each list of members writes as keys of its own.
#[derive(Debug, Clone, Copy)]
pub struct MemberFlags {
    pub is_static: bool,
    pub is_abstract: bool,
    pub is_final: bool,
    pub is_override: bool,
}

macro_rules! flags_of {
    ($($ty:ty),*) => {$(
        impl $ty {
            pub fn flags(&self) -> MemberFlags {
                MemberFlags {
                    is_static: self.is_static,
                    is_abstract: self.is_abstract,
                    is_final: self.is_final,
                    is_override: self.is_override,
                }
            }
        }
    )*};
}

flags_of!(
    ReflectedMethod,
    ReflectedProperty,
    ReflectedEvent,
    ReflectedVariable
);
