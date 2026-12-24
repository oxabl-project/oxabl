//! The join of the reflected catalog and the documentation crawl into the model of the catalog
//! blob (`docs/design/builtin-data-layout.md`, "The join"). Reflection wins for every fact. The
//! crawl gives the page of a type, the names of its type parameters, and the documentation-only
//! rows: the members of a type that does not load, and the documented members of documentation
//! that is newer than the runtime and that the runtime does not have.
//!
//! The rule is in the data and not in a list of names. Each case of the design is one branch of
//! this code and one test of `tests/builtin_join.rs`.

mod convert;
mod docs;
mod enums;
mod input;
mod newer;
mod pages;
mod report;
mod run;
mod supers;
mod typeref;

use std::collections::HashMap;
use std::fmt;

use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::{BlobSource, Catalog};

use crate::builtin_blob::{CatalogModel, MemberModel, TypeModel, WriteError, write};
use input::{CrawlFile, CrawlType, ReflectedFile, ReflectedType};
use report::{Count, Report};
use typeref::{TypeCx, fold};

pub use report::{Count as Case, Report as JoinReport};
pub use run::run_builtin_catalog_table;

/// The root of every class, which owns the members that every surface shares.
pub const OBJECT: &str = "Progress.Lang.Object";

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct JoinError(pub String);

impl fmt::Display for JoinError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(&self.0)
    }
}

impl std::error::Error for JoinError {}

impl From<String> for JoinError {
    fn from(why: String) -> Self {
        JoinError(why)
    }
}

impl From<WriteError> for JoinError {
    fn from(why: WriteError) -> Self {
        JoinError(format!("the writer refused the model: {why}"))
    }
}

/// The model that the join made, and the report of what it did.
pub struct Joined {
    pub model: CatalogModel,
    pub report: Report,
}

/// The blob of the join, and the model and the report that it came from.
pub struct Built {
    pub bytes: Vec<u8>,
    pub model: CatalogModel,
    pub report: Report,
}

/// Join the two files and write the blob. The report holds the count of types that are not
/// complete, which only the written blob knows.
pub fn build(reflected: &str, crawl: &str) -> Result<Built, JoinError> {
    let Joined { model, mut report } = join(reflected, crawl)?;
    let bytes = write(&model)?;
    let catalog = Catalog::decode(&bytes)
        .ok_or_else(|| JoinError("the blob of the join does not decode".to_string()))?;
    let incomplete = catalog
        .types()
        .filter(|id| !catalog.ty(*id).is_complete())
        .count();
    report.set(Count::TypesNotComplete, incomplete);
    Ok(Built {
        bytes,
        model,
        report,
    })
}

/// A documented type of the crawl.
#[derive(Clone)]
struct Doc<'a> {
    /// The name as documented, with no type parameters.
    name: &'a str,
    params: Vec<String>,
    entry: &'a CrawlType,
}

struct Join<'a> {
    file: &'a ReflectedFile,
    crawl: &'a CrawlFile,
    version: (u16, u16),
    /// The folded name of each type to the name that the catalog spells.
    names: HashMap<String, String>,
    kinds: HashMap<String, ClassKind>,
    docs: HashMap<String, Doc<'a>>,
    enums: Vec<enums::EnumRows>,
    flags_enums: Vec<String>,
    report: Report,
}

/// Join the reflected catalog and the crawl, both as the text of their files.
pub fn join(reflected: &str, crawl: &str) -> Result<Joined, JoinError> {
    let file: ReflectedFile = serde_json::from_str(reflected)
        .map_err(|why| JoinError(format!("the reflected catalog: {why}")))?;
    let crawl: CrawlFile =
        serde_json::from_str(crawl).map_err(|why| JoinError(format!("the crawl: {why}")))?;
    crawl.check_crawls()?;
    if file.format != 1 {
        return Err(JoinError(format!(
            "the reflected catalog has format {}, and the join reads format 1",
            file.format
        )));
    }
    if !file.openedge.starts_with(&file.proversion) {
        return Err(JoinError(format!(
            "the release {} is not of the version {}",
            file.openedge, file.proversion
        )));
    }
    file.check_sources()?;
    let mut join = Join::new(&file, &crawl)?;
    let mut model = CatalogModel::new(join.version, BlobSource::Shipped);
    for r in &file.types {
        model.types.push(join.type_model(r)?);
    }
    join.share_enum_rows(&mut model)?;
    join.derive_unwritten(&mut model);
    join.add_newer_docs_rows(&mut model)?;
    model.object_tail = Some(join.name_of(OBJECT)?);
    Ok(Joined {
        model,
        report: join.report,
    })
}

impl<'a> Join<'a> {
    fn new(file: &'a ReflectedFile, crawl: &'a CrawlFile) -> Result<Self, JoinError> {
        let (major, minor) = pages::parse_version(&file.proversion)?;
        let version = (
            u16::try_from(major).map_err(|_| JoinError("the version is too large".into()))?,
            u16::try_from(minor).map_err(|_| JoinError("the version is too large".into()))?,
        );
        let mut join = Join {
            file,
            crawl,
            version,
            names: HashMap::new(),
            kinds: HashMap::new(),
            docs: HashMap::new(),
            enums: Vec::new(),
            flags_enums: Vec::new(),
            report: Report::default(),
        };
        join.read_docs()?;
        join.read_names()?;
        Ok(join)
    }

    fn read_docs(&mut self) -> Result<(), JoinError> {
        for (key, entry) in &self.crawl.types {
            let (name, params) = split_generic(key)?;
            let doc = Doc {
                name,
                params,
                entry,
            };
            if self.docs.insert(fold(name), doc).is_some() {
                return Err(JoinError(format!("the crawl has `{name}` twice")));
            }
        }
        Ok(())
    }

    /// The name that the catalog spells for each type, and its kind. A documented type has the
    /// spelling of its page, so that its page name is the one that the crawl has.
    fn read_names(&mut self) -> Result<(), JoinError> {
        for r in &self.file.types {
            let folded = fold(&r.name);
            let doc = self.docs.get(&folded);
            if r.documented != doc.is_some() && r.not_loaded.is_none() {
                return Err(JoinError(format!(
                    "{}: the reflected catalog and the crawl disagree on whether the type is documented",
                    r.name
                )));
            }
            let spelled = doc.map_or(r.name.as_str(), |doc| doc.name);
            let kind = match (&r.kind, doc) {
                (Some(kind), _) => kind_of(kind)?,
                (None, Some(doc)) => kind_of(&doc.entry.kind)?,
                (None, None) => {
                    return Err(JoinError(format!(
                        "{}: the type has no kind: a type that does not load needs a page of the crawl",
                        r.name
                    )));
                }
            };
            if self
                .names
                .insert(folded.clone(), spelled.to_string())
                .is_some()
            {
                return Err(JoinError(format!(
                    "{}: the type is in the file twice",
                    r.name
                )));
            }
            self.kinds.insert(folded, kind);
        }
        for folded in self.docs.keys() {
            if !self.names.contains_key(folded) {
                return Err(JoinError(format!(
                    "the crawl documents `{folded}` and the reflected catalog has no entry for it"
                )));
            }
        }
        Ok(())
    }

    fn name_of(&self, name: &str) -> Result<String, JoinError> {
        self.names
            .get(&fold(name))
            .cloned()
            .ok_or_else(|| JoinError(format!("{name}: the type is not in the catalog")))
    }

    fn type_model(&mut self, r: &ReflectedType) -> Result<TypeModel, JoinError> {
        let folded = fold(&r.name);
        let doc = self.docs.get(&folded).cloned();
        let kind = self
            .kinds
            .get(&folded)
            .copied()
            .ok_or_else(|| JoinError(format!("{}: the type has no kind", r.name)))?;
        let name = self.name_of(&r.name)?;
        if r.name != name {
            self.report.add(Count::TypesSpelledByDocs, 1);
        }
        let mut ty = TypeModel::new(&name, kind);
        if let Some(doc) = &doc {
            ty.page_form = pages::page_form(doc.name, &doc.params, &doc.entry.page)?;
            ty.type_params.clone_from(&doc.params);
        }
        match (r.not_loaded, &doc) {
            (Some(_), Some(doc)) => self.not_loaded(&mut ty, doc)?,
            _ => self.loaded(&mut ty, r, doc.as_ref())?,
        }
        Ok(ty)
    }

    /// A documented type that does not load: not reflected, with the members of its page.
    fn not_loaded(&mut self, ty: &mut TypeModel, doc: &Doc<'_>) -> Result<(), JoinError> {
        self.report.add(Count::TypesNotLoaded, 1);
        ty.is_reflected = false;
        ty.is_abstract = doc.entry.is_abstract;
        ty.is_final = doc.entry.is_final;
        let supers = supers::from_crawl(self, ty.kind, doc.entry);
        ty.parent = supers.parent;
        ty.interfaces = supers.interfaces;
        ty.external_supertype = supers.outside;
        let simple = simple_name(&ty.name);
        let target = docs::Target {
            owner: &ty.name,
            simple,
            outcome: Count::DocsOnlyNotLoaded,
            types: TypeCx {
                names: &self.names,
                type_params: &doc.params,
            },
        };
        ty.members = docs::all_rows(doc.entry, &target, &mut self.report);
        Ok(())
    }

    /// A type that loads: the facts and the members of the reflected catalog.
    fn loaded(
        &mut self,
        ty: &mut TypeModel,
        r: &ReflectedType,
        doc: Option<&Doc<'_>>,
    ) -> Result<(), JoinError> {
        if doc.is_some() {
            self.report.add(Count::TypesReflected, 1);
        } else {
            self.report.add(Count::TypesNotDocumented, 1);
            ty.type_params.clone_from(&r.type_params);
        }
        if doc.is_some() && !r.type_params.is_empty() && r.type_params != ty.type_params {
            return Err(JoinError(format!(
                "{}: the type parameters of the reflected catalog and of the page differ",
                r.name
            )));
        }
        ty.is_documented = doc.is_some();
        ty.is_abstract = r.is_abstract;
        ty.is_final = r.is_final;
        ty.is_flags_enum = r.flags_enum;
        let parent: Vec<String> = r.inherits.iter().cloned().collect();
        let mut outside = false;
        ty.parent = supers::from_reflection(self, &ty.name, &parent, &mut outside)?
            .into_iter()
            .next();
        ty.interfaces = supers::from_reflection(self, &ty.name, &r.implements, &mut outside)?;
        ty.external_supertype = outside;
        if r.source.is_some() {
            self.report.add(Count::TypesOfAnotherSource, 1);
        }
        let simple = simple_name(&ty.name);
        let cx = convert::Cx {
            types: TypeCx {
                names: &self.names,
                type_params: &ty.type_params,
            },
            owner: &ty.name,
            simple,
        };
        let converted = convert::members(r, &cx, &mut self.report)?;
        ty.members = self.sort_rows(ty, r, converted);
        self.count_rows(&ty.members);
        Ok(())
    }

    fn count_rows(&mut self, members: &[MemberModel]) {
        use oxabl_semantic::builtin::BuiltinMemberKind as Kind;
        for row in members {
            let case = match row.kind {
                Kind::Constructor => Count::ConstructorsReflected,
                Kind::EnumValue => Count::EnumValuesReflected,
                _ => Count::MembersReflected,
            };
            self.report.add(case, 1);
        }
    }

    /// The rows of the type. The implicit rows of an enum leave for the shared rows.
    fn sort_rows(
        &mut self,
        ty: &TypeModel,
        r: &ReflectedType,
        converted: convert::Converted,
    ) -> Vec<MemberModel> {
        let mut rows = converted.constructors;
        let mut implicit = Vec::new();
        for mut method in converted.methods {
            let group = (ty.kind == ClassKind::Enum)
                .then(|| enums::group_of(r.flags_enum, &method.name))
                .flatten();
            match group {
                Some(group) => {
                    enums::as_self(&mut method, &ty.name);
                    implicit.push((group, method));
                }
                None => rows.push(method),
            }
        }
        rows.extend(converted.others);
        // A .NET enum has no implicit member: the shared rows are those of an ABL enum.
        if ty.kind == ClassKind::Enum && !ty.external_supertype {
            if r.flags_enum {
                self.flags_enums.push(ty.name.clone());
            }
            self.enums.push(enums::EnumRows {
                owner: ty.name.clone(),
                rows: implicit,
            });
        }
        rows
    }

    fn share_enum_rows(&mut self, model: &mut CatalogModel) -> Result<(), JoinError> {
        let enums = std::mem::take(&mut self.enums);
        let (enum_tail, flags_tail) =
            enums::share(enums, &self.flags_enums, model, &mut self.report)?;
        model.enum_tail = enum_tail;
        model.flags_enum_tail = flags_tail;
        Ok(())
    }

    /// `unwritten_members`: a type of the catalog that the import knows to have lost a public or
    /// protected member. The reflected file has one flag for the type and its supertypes, so the
    /// join sets it for a type that no one of its supertypes explains: a type that no page
    /// documents, or a documented type that is not complete while every direct supertype is.
    fn derive_unwritten(&self, model: &mut CatalogModel) {
        let complete: HashMap<String, bool> = self
            .file
            .types
            .iter()
            .map(|r| (fold(&r.name), r.complete))
            .collect();
        for (r, ty) in self.file.types.iter().zip(&mut model.types) {
            if r.not_loaded.is_some() || r.complete || ty.external_supertype {
                continue;
            }
            let supers_complete = ty
                .parent
                .iter()
                .chain(&ty.interfaces)
                .all(|name| complete.get(&fold(name)).copied().unwrap_or(false));
            ty.unwritten_members = !r.documented || supers_complete;
        }
    }
}

fn kind_of(text: &str) -> Result<ClassKind, JoinError> {
    match text {
        "class" => Ok(ClassKind::Class),
        "interface" => Ok(ClassKind::Interface),
        "enum" => Ok(ClassKind::Enum),
        other => Err(JoinError(format!("`{other}` is not a kind of type"))),
    }
}

/// `Progress.Collections.HashMap<K,V>` is `Progress.Collections.HashMap` and `["K", "V"]`.
fn split_generic(key: &str) -> Result<(&str, Vec<String>), JoinError> {
    let Some((name, rest)) = key.split_once('<') else {
        return Ok((key, Vec::new()));
    };
    let inner = rest
        .strip_suffix('>')
        .ok_or_else(|| JoinError(format!("{key}: the type parameters do not end with `>`")))?;
    let params: Vec<String> = inner
        .split(',')
        .map(|part| part.trim().to_string())
        .collect();
    if params.iter().any(|param| !typeref::is_identifier(param)) {
        return Err(JoinError(format!("{key}: a type parameter is not a name")));
    }
    Ok((name, params))
}

fn simple_name(qualified: &str) -> &str {
    qualified.rsplit('.').next().unwrap_or(qualified)
}
