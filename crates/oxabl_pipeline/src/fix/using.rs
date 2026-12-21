//! The `USING` fix: the edit that adds `USING pkg.Name.` for a class that a
//! file writes by its simple name (`docs/design/quick-fixes.md`, "Add a
//! `USING`").
//!
//! The rule cannot list the classes of the workspace, so it makes a deferred
//! fix (`Deferred::AddUsing`) and the pipeline fills it here, from a class
//! listing and the root's own text. The edit is the one that type completion
//! makes (`completion::types`), so the two never disagree.

use std::path::PathBuf;

use oxabl_lexer::Lexer;
use oxabl_semantic::builtin::Catalog;

use crate::completion::ClassCatalog;
use crate::completion::case::Case;
use crate::completion::types::Preamble;

/// The class listing that fills a `USING` fix: a catalog and the include
/// path entries to list.
#[derive(Clone, Copy)]
pub struct UsingLookup<'a> {
    pub catalog: &'a dyn ClassCatalog,
    pub entries: &'a [PathBuf],
}

/// A `USING` edit for one class.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UsingEdit {
    /// The qualified name, as the class header spells it.
    pub qualified: String,
    /// The byte of the text where the edit writes.
    pub at: u32,
    /// The text that it writes, with the keyword in upper case and `\n` for a
    /// line break.
    pub text: String,
}

/// The `USING` that makes the simple name `name` mean its one class in the
/// file `text`, or `None` when it is not certain:
///
/// - the listing is not whole, or no class or more than one has the name across
///   the workspace listing and the built-in class catalog;
/// - a `USING` of the file already names a class of that name;
/// - oxabl cannot tell where a `USING` is valid in the text (an include or a
///   directive comes before the first statement).
pub fn using_for(text: &str, name: &str, lookup: UsingLookup<'_>) -> Option<UsingEdit> {
    if name.contains('.') {
        return None;
    }
    let listed = lookup.catalog.classes(lookup.entries);
    if !listed.complete {
        return None;
    }
    let workspace = listed
        .lists
        .iter()
        .flat_map(|list| list.iter())
        .map(|class| class.name.as_str());
    let catalog = Catalog::shipped();
    let builtins = catalog.types().map(|id| catalog.ty(id).name());
    let mut found: Option<&str> = None;
    for candidate in workspace.chain(builtins) {
        let simple = candidate.rsplit('.').next().unwrap_or(candidate);
        if !simple.eq_ignore_ascii_case(name) {
            continue;
        }
        match found {
            // The first entry that holds a name wins, so a later entry or the
            // built-in catalog can list the same qualified class again.
            Some(earlier) if earlier.eq_ignore_ascii_case(candidate) => {}
            Some(_) => return None,
            None => found = Some(candidate),
        }
    }
    let qualified = found.filter(|qualified| qualified.contains('.'))?;
    let preamble = Preamble::read(text, Lexer::new(text));
    if preamble.names_class(name) {
        return None;
    }
    let insertion = preamble.insertion(text, Case::Upper, qualified)?;
    Some(UsingEdit {
        qualified: qualified.to_string(),
        at: insertion.at,
        // The placing step writes the line break of the file.
        text: insertion.text.replace("\r\n", "\n"),
    })
}
