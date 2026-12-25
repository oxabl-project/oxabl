//! The doc of a completion item, read when the client resolves the item.

use std::path::Path;

use oxabl_semantic::{IndexAnswer, IndexName, SymbolId};

use super::Navigation;
use super::comments::DocSubject;
use crate::completion::member_kind;

/// What the doc comments add to a completion item.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ItemDoc {
    pub markdown: Option<String>,
    /// Every declaration of the name says that it is deprecated.
    pub deprecated: bool,
}

impl Navigation<'_, '_> {
    /// The doc of symbol `symbol` of the unit, by its raw id.
    #[must_use]
    pub fn symbol_item_doc(&self, symbol: u32) -> ItemDoc {
        if symbol as usize >= self.model.semantic.symbols.len() {
            return ItemDoc::default();
        }
        self.item_doc(self.symbol_doc(SymbolId::new(symbol)))
    }

    /// The doc of the member `name` (of `kind`, a code of
    /// `ItemData::Member`) that the class `class` declares.
    #[must_use]
    pub fn member_item_doc(&self, class: &str, kind: &str, name: &str) -> ItemDoc {
        let subject = member_kind(kind).zip(self.class_file_of(class));
        self.item_doc(subject.map(|(kind, path)| DocSubject::Member {
            path,
            kind,
            name: name.to_string(),
        }))
    }

    /// The doc of the class `class`; none for a built-in class.
    #[must_use]
    pub fn class_item_doc(&self, class: &str) -> ItemDoc {
        self.item_doc(self.class_file_of(class).map(DocSubject::Class))
    }

    /// The doc of the header of the program or include file at `path`.
    #[must_use]
    pub fn program_item_doc(&self, path: &Path) -> ItemDoc {
        self.item_doc(Some(DocSubject::Program(path.to_path_buf())))
    }

    fn class_file_of(&self, class: &str) -> Option<std::path::PathBuf> {
        let file = self
            .run
            .with_run_index(|index| match index.class(&IndexName::new(class)) {
                IndexAnswer::Found(descriptor) => Some(descriptor.file),
                _ => None,
            })?;
        self.path_of(file)
    }

    fn item_doc(&self, subject: Option<DocSubject>) -> ItemDoc {
        let Some(subject) = subject else {
            return ItemDoc::default();
        };
        let docs = self.docs_of(&subject);
        ItemDoc {
            deprecated: !docs.is_empty() && docs.iter().all(|shown| shown.deprecated),
            markdown: super::comments::markdown_of(&docs),
        }
    }
}
