//! The documented members that the runtime does not have. A page of documentation that is newer
//! than the runtime can list a member that a type of the runtime lacks: a documentation-only row.
//! A page of the same version as the runtime cannot, so a documented member that the catalog
//! lacks there is private or package at runtime, and is not written.

use std::collections::{HashMap, HashSet};

use super::docs::{self, Section, Target};
use super::pages::{ABL_REFERENCE_BUNDLE_ID, API_REFERENCE_BUNDLE_ID, docs_version};
use super::report::Count;
use super::typeref::{TypeCx, fold};
use super::{Join, JoinError, simple_name};
use crate::builtin_blob::{CatalogModel, MemberModel};
use oxabl_semantic::builtin::PageForm;

impl Join<'_> {
    /// Whether the pages of a type are newer than the runtime.
    fn docs_are_newer(&self, in_abl_reference: bool) -> Result<bool, JoinError> {
        let bundle = if in_abl_reference {
            ABL_REFERENCE_BUNDLE_ID
        } else {
            API_REFERENCE_BUNDLE_ID
        };
        let docs = docs_version(self.crawl, bundle)?;
        let runtime = (u32::from(self.version.0), u32::from(self.version.1));
        Ok(docs > runtime)
    }

    pub(super) fn add_newer_docs_rows(
        &mut self,
        model: &mut CatalogModel,
    ) -> Result<(), JoinError> {
        let index: HashMap<String, usize> = model
            .types
            .iter()
            .enumerate()
            .map(|(at, ty)| (fold(&ty.name), at))
            .collect();
        let own: Vec<HashSet<String>> = model
            .types
            .iter()
            .map(|ty| ty.members.iter().map(|row| fold(&row.name)).collect())
            .collect();
        let mut added: Vec<(usize, Vec<MemberModel>)> = Vec::new();
        for (at, ty) in model.types.iter().enumerate() {
            let Some(doc) = self.docs.get(&fold(&ty.name)).cloned() else {
                continue;
            };
            if !ty.is_reflected || !self.docs_are_newer(ty.page_form != PageForm::Plain)? {
                continue;
            }
            let have = names_with_supertypes(model, &index, &own, at);
            let target = Target {
                owner: &ty.name,
                simple: simple_name(&ty.name),
                outcome: Count::DocsOnlyNewerDocs,
                types: TypeCx {
                    names: &self.names,
                    type_params: &ty.type_params,
                },
            };
            let mut rows = Vec::new();
            for (section, list) in [
                (Section::Methods, &doc.entry.methods),
                (Section::Properties, &doc.entry.properties),
                (Section::Events, &doc.entry.events),
            ] {
                let wanted = |name: &str| !have.contains(&fold(name));
                rows.extend(docs::rows_of(
                    section,
                    list,
                    &target,
                    &mut self.report,
                    wanted,
                ));
            }
            added.push((at, rows));
        }
        for (at, rows) in added {
            model.types[at].members.extend(rows);
        }
        Ok(())
    }
}

/// The folded names of the members of a type and of every supertype of it in the model.
fn names_with_supertypes(
    model: &CatalogModel,
    index: &HashMap<String, usize>,
    own: &[HashSet<String>],
    start: usize,
) -> HashSet<String> {
    let mut seen: HashSet<usize> = HashSet::from([start]);
    let mut pending = vec![start];
    let mut names: HashSet<String> = HashSet::new();
    // Each type enters `seen` once, so the walk ends within `model.types.len()` steps.
    while let Some(at) = pending.pop() {
        names.extend(own[at].iter().cloned());
        let ty = &model.types[at];
        for name in ty.parent.iter().chain(&ty.interfaces) {
            if let Some(&next) = index.get(&fold(name))
                && seen.insert(next)
            {
                pending.push(next);
            }
        }
    }
    names
}
