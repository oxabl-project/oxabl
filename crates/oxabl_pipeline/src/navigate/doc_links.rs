//! Where a link of a doc comment goes. The rules are those of the model
//! (`oxabl_apimodel::link_target`); the types that a link can name are read
//! from the index and the outlines, only those that a shown doc asks for.

use std::cell::RefCell;
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use oxabl_apimodel::{Doc, LinkScope, LinkTypes, LinkedType, link_target};
use oxabl_ast::{AstPools, StatementKind, StmtList};
use oxabl_semantic::{ClassResolution, ImportContext, IndexAnswer, IndexName};

use super::{Navigation, names_a_member};
use crate::outline::{OutlineKind, OutlineSymbol};

/// The URI of each link of a doc that has a place, by the text of the link.
pub(crate) type Places = HashMap<String, String>;

/// The file that a doc is written in.
pub(super) struct Declaring<'t> {
    pub path: PathBuf,
    pub statements: StmtList,
    pub pools: &'t AstPools,
}

/// The types that the links of one declaring file ask for.
struct Types<'n, 'a, 's> {
    nav: &'n Navigation<'a, 's>,
    /// The class of the declaring file, which the index does not give.
    own: Option<Rc<LinkedType>>,
    /// Each name that was asked, as spelled.
    known: RefCell<HashMap<String, Option<Rc<LinkedType>>>>,
    /// The file of each type that was read, by its lower-case name.
    paths: RefCell<HashMap<String, PathBuf>>,
}

impl Types<'_, '_, '_> {
    fn read(&self, name: &str) -> Option<LinkedType> {
        let answer = self
            .nav
            .run
            .with_run_index(|index| index.class(&IndexName::new(name)));
        let IndexAnswer::Found(class) = answer else {
            return None;
        };
        let path = self.nav.path_of(class.file)?;
        let written = class.inherits.iter().chain(&class.implements);
        let parents = self.resolved(&class.imports, written.map(IndexName::as_written));
        self.linked(&path, parents)
    }

    /// Read the class that `declaring` declares from its own header, because
    /// the index does not give the file that is analysed. Its name, if the
    /// file is a class.
    fn declare_own(
        &mut self,
        declaring: &Declaring<'_>,
        imports: &ImportContext,
    ) -> Option<String> {
        let pools = declaring.pools;
        let (name, written) = pools
            .stmt_iter(declaring.statements)
            .find_map(|statement| match &statement.kind {
                StatementKind::Class {
                    name,
                    inherits,
                    implements,
                    ..
                } => {
                    let written = inherits.iter().chain(implements);
                    Some((*name, written.copied().collect::<Vec<_>>()))
                }
                StatementKind::Interface { name, inherits, .. } => Some((*name, inherits.clone())),
                _ => None,
            })?;
        let written = written.iter().map(|&w| pools.ident(w));
        let parents = self.resolved(imports, written);
        self.own = self.linked(&declaring.path, parents).map(Rc::new);
        Some(pools.ident(name).to_string())
    }

    /// The file that declares the type `name`, once it was read.
    fn path(&self, name: &str) -> Option<PathBuf> {
        self.paths.borrow().get(&name.to_ascii_lowercase()).cloned()
    }

    /// The full names of the classes that `written` names.
    fn resolved<'w>(
        &self,
        imports: &ImportContext,
        written: impl Iterator<Item = &'w str>,
    ) -> Vec<String> {
        written
            .filter_map(|name| {
                let resolved = self
                    .nav
                    .run
                    .with_run_index(|index| imports.resolve_class(name, index));
                match resolved {
                    ClassResolution::Class(class) => Some(class.name.as_written().to_string()),
                    _ => None,
                }
            })
            .collect()
    }

    /// The class that the file at `path` declares.
    fn linked(&self, path: &Path, parents: Vec<String>) -> Option<LinkedType> {
        let outline = self.nav.outline_of(path)?;
        let class = outline.iter().find(|symbol| is_type(symbol))?;
        let own = class
            .children
            .iter()
            .filter(|member| names_a_member(member.kind))
            .map(|member| (member.name.to_ascii_lowercase(), member.name.clone()))
            .collect();
        self.paths
            .borrow_mut()
            .insert(class.name.to_ascii_lowercase(), path.to_path_buf());
        Some(LinkedType {
            name: class.name.clone(),
            own,
            parents,
            // The editor reports no broken link.
            whole: false,
        })
    }
}

impl LinkTypes for Types<'_, '_, '_> {
    fn linked_type(&self, name: &str) -> Option<Rc<LinkedType>> {
        if let Some(own) = &self.own
            && own.name.eq_ignore_ascii_case(name)
        {
            return Some(Rc::clone(own));
        }
        if let Some(known) = self.known.borrow().get(name) {
            return known.clone();
        }
        let found = self.read(name).map(Rc::new);
        self.known
            .borrow_mut()
            .insert(name.to_string(), found.clone());
        found
    }
}

fn is_type(symbol: &OutlineSymbol) -> bool {
    matches!(
        symbol.kind,
        OutlineKind::Class | OutlineKind::Interface | OutlineKind::Enum
    )
}

impl Navigation<'_, '_> {
    /// The places of the links of each of `docs`, which `declaring` holds.
    pub(super) fn placed(&self, docs: Vec<Doc>, declaring: &Declaring<'_>) -> Vec<(Doc, Places)> {
        if docs.iter().all(|doc| doc.links.is_empty()) {
            return docs.into_iter().map(|doc| (doc, Places::new())).collect();
        }
        let mut types = Types {
            nav: self,
            own: None,
            known: RefCell::default(),
            paths: RefCell::default(),
        };
        let imports = ImportContext::from_statements(declaring.statements, declaring.pools);
        let own_type = types.declare_own(declaring, &imports);
        let outline = self.outline_of(&declaring.path);
        let routines: BTreeMap<String, String> = outline
            .iter()
            .flat_map(|symbols| symbols.iter())
            .filter(|symbol| !is_type(symbol))
            .map(|symbol| (symbol.name.to_ascii_lowercase(), symbol.name.clone()))
            .collect();
        let scope = match &own_type {
            Some(name) => LinkScope::Type(name),
            None => LinkScope::Program(&routines, false),
        };
        docs.into_iter()
            .map(|mut doc| {
                let places = doc
                    .links
                    .iter_mut()
                    .filter_map(|link| {
                        self.run.with_run_index(|index| {
                            link_target(link, &types, &imports, index, &scope);
                        });
                        let (path, span) = match (&link.ty, &link.member) {
                            (Some(ty), member) => {
                                // A member that was not found is no link to its type.
                                if member.is_none() && link.text.contains([':', '#']) {
                                    return None;
                                }
                                let path = types.path(ty)?;
                                let span = match member {
                                    Some(m) => self.member_spans(&path, m).first().copied(),
                                    None => self.class_span(&path),
                                };
                                (path, span?)
                            }
                            (None, Some(member)) => {
                                let symbol = outline
                                    .iter()
                                    .flat_map(|symbols| symbols.iter())
                                    .find(|s| s.name.eq_ignore_ascii_case(member))?;
                                (declaring.path.clone(), symbol.selection_span)
                            }
                            (None, None) => return None,
                        };
                        Some((link.text.clone(), self.line_uri(&path, span.start)?))
                    })
                    .collect();
                (doc, places)
            })
            .collect()
    }

    /// The URI of the line of byte `at` of the file at `path`.
    fn line_uri(&self, path: &Path, at: u32) -> Option<String> {
        let text = self.run.file_system().read(path).ok()?;
        let before = text.as_bytes().get(..at as usize)?;
        let line = before.iter().filter(|&&b| b == b'\n').count() + 1;
        Some(format!("{}#L{line}", oxabl_common::file_uri(path)?))
    }
}
