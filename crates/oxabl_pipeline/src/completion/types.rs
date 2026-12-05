//! Types: the classes, interfaces and enums of the include paths, and the data
//! types where the position takes them. See `docs/design/completion.md`,
//! "Types" and "The `USING` edit".
//!
//! A types request reads the text and the class listing, never an analysis:
//! the `USING` statements and the class of the file come from the tokens of
//! the current text, so a stale base cannot place an edit wrong.

use std::collections::HashSet;
use std::sync::{Arc, OnceLock};

use oxabl_lexer::{Kind, Lexer, Token};
use oxabl_semantic::builtin::Catalog;
use oxabl_semantic::{ClassKind, ClassListing};

use super::case::Case;
use super::context::{TypeSlot, is_directive, is_word_byte};
use super::header::{ends_statement, kind_of, read_header};
use super::rank::{self, Quality, fit, nearness};
use super::{Candidate, Engine, Insertion, ItemData, ItemKind, LIMIT, ListedClasses};

/// The documented built-in classes, interfaces and enums, as one list. A
/// class that `NEW` cannot make (abstract, or with no public constructor)
/// reads `is_abstract`, so a `NEW` does not offer it.
pub(crate) fn builtin_listing() -> Arc<[ClassListing]> {
    static LIST: OnceLock<Arc<[ClassListing]>> = OnceLock::new();
    LIST.get_or_init(|| {
        let catalog = Catalog::shipped();
        catalog
            .types()
            .map(|id| {
                let class = catalog.ty(id);
                ClassListing {
                    name: class.name().to_string(),
                    kind: Some(class.kind()),
                    is_abstract: class.kind() == ClassKind::Class && !class.can_new(),
                    is_final: class.is_final(),
                }
            })
            .collect()
    })
    .clone()
}

/// The package that every file imports with no `USING`.
const IMPLICIT_PACKAGE: &str = "Progress.Lang.";

/// The data types that a declaration takes after `AS`.
const DATA_TYPES: [&str; 15] = [
    "CHARACTER",
    "INTEGER",
    "INT64",
    "DECIMAL",
    "LOGICAL",
    "DATE",
    "DATETIME",
    "DATETIME-TZ",
    "HANDLE",
    "ROWID",
    "RECID",
    "LONGCHAR",
    "MEMPTR",
    "RAW",
    "COM-HANDLE",
];

/// Where the `USING` edit goes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum EditAt {
    /// After the last `USING` statement, which ends at this byte.
    After(u32),
    /// At the start of the line that holds the first statement, at this byte.
    BeforeLine(u32),
}

/// The `USING` statements at the top of the current text.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Preamble {
    /// `USING pkg.Name`: the qualified names.
    explicit: Vec<String>,
    /// `USING pkg.*`: the packages, each with its last `.`.
    packages: Vec<String>,
    /// `None` when an include reference or a directive comes before the first
    /// statement: oxabl cannot tell where a `USING` is valid.
    edit: Option<EditAt>,
}

impl Preamble {
    /// The `USING` statements at the top of `text`, from its `tokens`, which
    /// start at its first byte.
    pub(crate) fn read(text: &str, tokens: impl Iterator<Item = Token>) -> Preamble {
        let mut tokens = tokens.filter(|token| token.kind != Kind::Comment);
        let mut preamble = Preamble::default();
        let mut last_end = None;
        let mut blocked = false;
        let mut first = None;
        while let Some(token) = tokens.next() {
            match token.kind {
                Kind::Eof => break,
                Kind::Using => match using_statement(text, &mut tokens) {
                    Some((import, end)) => {
                        last_end = Some(end);
                        match import {
                            Import::Explicit(name) => preamble.explicit.push(name),
                            Import::Package(name) => preamble.packages.push(name),
                            Import::Other => {}
                        }
                    }
                    // The statement of the cursor, which has no end yet.
                    None => break,
                },
                Kind::IncludeReference | Kind::IncludeArgReference | Kind::Preprop => {
                    blocked = true;
                    break;
                }
                kind if is_directive(kind) => {
                    blocked = true;
                    break;
                }
                // The compiler takes these before or after the `USING`
                // statements.
                Kind::BlockLevel | Kind::RoutineLevel => {
                    first.get_or_insert(token.start);
                    if !skip_statement(text, &mut tokens) {
                        break;
                    }
                }
                _ => {
                    first.get_or_insert(token.start);
                    break;
                }
            }
        }
        preamble.edit = match (last_end, blocked, first) {
            (Some(end), _, _) => Some(EditAt::After(end)),
            (None, false, Some(at)) => line_start(text, at).map(EditAt::BeforeLine),
            _ => None,
        };
        preamble
    }

    /// The edit that adds `USING qualified.` to `text`, in the keyword case
    /// `case` and the line break of the text. `None` when oxabl cannot tell
    /// where a `USING` is valid.
    pub(crate) fn insertion(&self, text: &str, case: Case, qualified: &str) -> Option<Insertion> {
        let newline = if text.contains("\r\n") { "\r\n" } else { "\n" };
        let using = case.apply("USING");
        Some(match self.edit? {
            EditAt::After(at) => Insertion {
                at,
                text: format!("{newline}{using} {qualified}."),
            },
            EditAt::BeforeLine(at) => Insertion {
                at,
                text: format!("{using} {qualified}.{newline}"),
            },
        })
    }

    /// Whether a `USING` names a class of the simple name `name`.
    pub(crate) fn names_class(&self, name: &str) -> bool {
        self.explicit
            .iter()
            .any(|qualified| simple_name(qualified).eq_ignore_ascii_case(name))
    }

    /// Whether a type named `qualified` is written by its simple name with no
    /// `USING` of its own: a type of the root of the include paths, or one
    /// that a `USING` imports.
    fn imports(&self, qualified: &str) -> bool {
        let Some(at) = qualified.rfind('.') else {
            return true;
        };
        qualified[..=at].eq_ignore_ascii_case(IMPLICIT_PACKAGE)
            || self
                .packages
                .iter()
                .any(|package| package.eq_ignore_ascii_case(&qualified[..=at]))
            || self
                .explicit
                .iter()
                .any(|name| name.eq_ignore_ascii_case(qualified))
    }
}

/// The class, interface or enum that the open file declares.
struct Own {
    name: String,
    kind: ClassKind,
    is_abstract: bool,
    is_final: bool,
}

impl Engine<'_, '_, '_, '_> {
    /// The types of a type position `slot`, and whether the list can miss
    /// items. It always can: a .NET type the catalog lacks is not listed.
    pub(super) fn types(&self, slot: TypeSlot) -> Option<(Vec<Candidate>, bool)> {
        let text = self.request.text;
        let cursor = (self.request.offset as usize).min(text.len());
        let word = &text[self.found.word_start as usize..cursor];
        let listed = self.listed_classes();
        let mut items = Vec::new();
        if let Some(dot) = word.rfind('.') {
            dotted(slot, word, &word[..=dot], &listed, &mut items);
            // A prefix that no package or type has, such as `CHARACTER.` at the
            // end of a statement. A listing that is not whole may still hold
            // it: the answer is then an incomplete list, never `null`.
            if items.is_empty() && listed.complete {
                return None;
            }
        } else {
            items.extend(self.data_types(slot));
            if slot == TypeSlot::Using {
                using_roots(word, &listed, &mut items);
            } else {
                self.plain_types(slot, word, &listed, &mut items);
            }
        }
        Some((items, true))
    }

    /// The classes of the include paths, then the documented built-in
    /// classes as the last list: a class of the workspace with the name of a
    /// built-in class hides it.
    fn listed_classes(&self) -> ListedClasses {
        let request = self.request;
        let mut listed = match request.classes {
            Some(catalog) => {
                let entries = request
                    .config
                    .class_listing_paths_for(Some(request.path), request.text);
                catalog.classes(&entries)
            }
            None => ListedClasses::default(),
        };
        listed.lists.push(builtin_listing());
        // The .NET types of the project's catalog, last: a class of the
        // workspace or a built-in class of the same name hides them.
        if let Some(types) = &request.config.dotnet {
            listed.lists.push(types.class_listing());
        }
        listed
    }

    /// The data types, `BLOB` and `CLOB` of a field, and `VOID` of a method
    /// header.
    fn data_types(&self, slot: TypeSlot) -> Vec<Candidate> {
        let (field, void) = match slot {
            TypeSlot::Declared { field } => (field, false),
            TypeSlot::MethodReturn => (false, true),
            _ => return Vec::new(),
        };
        let words = DATA_TYPES
            .into_iter()
            .chain(field.then_some(["BLOB", "CLOB"]).into_iter().flatten())
            .chain(void.then_some("VOID"));
        words
            .map(|word| {
                let label = self.case.apply(word);
                Candidate {
                    insert: label.clone(),
                    label,
                    kind: ItemKind::Keyword,
                    detail: Some("data type".to_string()),
                    snippet: false,
                    data: ItemData::None,
                    fit: fit::OTHER,
                    nearness: nearness::SCOPE,
                }
            })
            .collect()
    }

    /// A word with no `.`: the class of the file, the types the file writes
    /// with their simple names, and, once the word has a character, the types
    /// of any package, which add a `USING`.
    fn plain_types(
        &self,
        slot: TypeSlot,
        word: &str,
        listed: &ListedClasses,
        items: &mut Vec<Candidate>,
    ) {
        let preamble = self.preamble();
        let own = self.own_class().map(|own| ClassListing {
            name: own.name,
            kind: Some(own.kind),
            is_abstract: own.is_abstract,
            is_final: own.is_final,
        });
        let is_own = |class: &ClassListing| {
            own.as_ref()
                .is_some_and(|own| own.name.eq_ignore_ascii_case(&class.name))
        };
        if let Some(own) = &own {
            let name = simple_name(&own.name);
            // No class is its own parent.
            let parent = matches!(slot, TypeSlot::Inherits { .. } | TypeSlot::Implements);
            if !parent && rank::quality(word, name).is_some() && takes(slot, own) {
                items.push(class_item(own, name, name, nearness::SCOPE, None));
            }
        }
        let imported = matching(listed, word, slot, |class| {
            (preamble.imports(&class.name) && !is_own(class)).then(|| simple_name(&class.name))
        });
        for (class, name) in imported {
            items.push(class_item(class, name, name, nearness::TYPE, None));
        }
        if word.is_empty() {
            return;
        }
        // The simple names that mean a type with no `USING` of its own.
        let simple: HashSet<String> = own
            .iter()
            .chain(all(listed).filter(|class| preamble.imports(&class.name)))
            .map(|class| class.name.as_str())
            .chain(preamble.explicit.iter().map(String::as_str))
            .map(|name| simple_name(name).to_ascii_lowercase())
            .collect();
        let elsewhere = matching(listed, word, slot, |class| {
            (!preamble.imports(&class.name) && !is_own(class)).then(|| simple_name(&class.name))
        });
        for (class, name) in elsewhere {
            // The simple name of another type is taken: write this one qualified.
            let edit = (!simple.contains(&name.to_ascii_lowercase()))
                .then(|| self.using_edit(&preamble, &class.name))
                .flatten();
            let insert = if edit.is_some() { name } else { &class.name };
            let near = nearness::TYPE_ELSEWHERE;
            items.push(class_item(class, name, insert, near, edit));
        }
    }

    /// The edit that adds `USING qualified.`, or `None` where the type is
    /// written qualified instead: in an include file, and when oxabl cannot
    /// tell where a `USING` is valid.
    fn using_edit(&self, preamble: &Preamble, qualified: &str) -> Option<Insertion> {
        if super::is_include(self.request.path) {
            return None;
        }
        preamble.insertion(self.request.text, self.case, qualified)
    }

    /// The `USING` statements at the top of the current text.
    fn preamble(&self) -> Preamble {
        Preamble::read(self.request.text, self.head_tokens())
    }

    /// The tokens of the current text from its start: those the request has,
    /// then the rest, lexed as they are read.
    fn head_tokens(&self) -> impl Iterator<Item = Token> + '_ {
        let tokens = self.tokens;
        let text = self.request.text;
        let more = match tokens.len().checked_sub(1).map(|at| tokens[at]) {
            Some(last) if last.kind == Kind::Eof => None,
            Some(last) => Some(last.end as usize),
            None => Some(0),
        };
        tokens.iter_to(tokens.len()).copied().chain(
            more.into_iter()
                .flat_map(move |from| Lexer::starting_at(text, from)),
        )
    }

    /// The class, interface or enum that the file declares, from the tokens
    /// before the word.
    fn own_class(&self) -> Option<Own> {
        let text = self.request.text;
        let mut tokens = self
            .tokens
            .iter_to(self.found.before)
            .filter(|token| token.kind != Kind::Comment);
        let mut previous = None;
        let header = loop {
            let token = tokens.next()?;
            if matches!(token.kind, Kind::Class | Kind::Interface | Kind::KwEnum)
                && previous.is_none_or(|kind| kind == Kind::Period)
            {
                break token;
            }
            previous = Some(token.kind);
        };
        let read = read_header(text, &mut tokens.copied());
        let (from, to) = read.name?;
        Some(Own {
            name: text[from as usize..to as usize].to_string(),
            kind: kind_of(header.kind),
            is_abstract: read.is_abstract,
            is_final: read.is_final,
        })
    }
}

/// A word with a `.`: the packages and types under the part before its last
/// `.`, `dir`, written qualified. In `USING` a package also gives `pkg.*`.
fn dotted(
    slot: TypeSlot,
    word: &str,
    dir: &str,
    listed: &ListedClasses,
    items: &mut Vec<Candidate>,
) {
    let types = matching(listed, word, slot, |class| {
        after_dir(&class.name, dir)
            .filter(|rest| !rest.is_empty() && !rest.contains('.'))
            .map(|_| class.name.as_str())
    });
    let mut under = !types.is_empty();
    for (class, name) in types {
        items.push(class_item(class, name, name, nearness::TYPE, None));
    }
    let mut packages: HashSet<&str> = HashSet::new();
    for class in all(listed) {
        let Some((segment, _)) = after_dir(&class.name, dir).and_then(|rest| rest.split_once('.'))
        else {
            continue;
        };
        under = true;
        if !segment.is_empty() && packages.insert(segment) {
            let label = &class.name[..dir.len() + segment.len()];
            if rank::quality(word, label).is_some() {
                items.push(package_item(label));
            }
        }
    }
    if slot == TypeSlot::Using && under {
        let mut star = package_item(&format!("{dir}*"));
        star.insert = star.label.clone();
        items.push(star);
    }
}

/// `USING` and a word with no `.`: the first part of each package, and the
/// types of the root of the include paths. A word of one character or more
/// also gives the types of any package, written qualified.
fn using_roots(word: &str, listed: &ListedClasses, items: &mut Vec<Candidate>) {
    let types = matching(listed, word, TypeSlot::Using, |class| {
        (!word.is_empty() || !class.name.contains('.')).then_some(class.name.as_str())
    });
    for (class, name) in types {
        let near = if class.name.contains('.') {
            nearness::TYPE_ELSEWHERE
        } else {
            nearness::TYPE
        };
        items.push(class_item(class, name, name, near, None));
    }
    let mut packages: HashSet<&str> = HashSet::new();
    for class in all(listed) {
        if let Some((segment, _)) = class.name.split_once('.')
            && packages.insert(segment)
            && rank::quality(word, segment).is_some()
        {
            items.push(package_item(segment));
        }
    }
}

/// Every class of every list, the first list first.
fn all(listed: &ListedClasses) -> impl Iterator<Item = &ClassListing> {
    listed.lists.iter().flat_map(|list| list.iter())
}

/// The classes that a position takes and whose label matches `word`, once
/// each, with that label. `label` gives the label of a class, `None` for a
/// class that does not count. A name that two lists hold counts once, in the
/// first list; a longer answer than [`LIMIT`] holds the best matches only,
/// as the ranking of the answer would cut it.
fn matching<'a>(
    listed: &'a ListedClasses,
    word: &str,
    slot: TypeSlot,
    label: impl Fn(&'a ClassListing) -> Option<&'a str>,
) -> Vec<(&'a ClassListing, &'a str)> {
    let mut seen: HashSet<&str> = HashSet::new();
    let mut found: Vec<(Quality, &ClassListing, &str)> = Vec::new();
    for class in all(listed) {
        let Some(label) = label(class) else { continue };
        let Some(quality) = rank::quality(word, label) else {
            continue;
        };
        if listed.lists.len() > 1 && !seen.insert(&class.name) {
            continue;
        }
        if takes(slot, class) {
            found.push((quality, class, label));
        }
    }
    let order = |a: &(Quality, &ClassListing, &str), b: &(Quality, &ClassListing, &str)| {
        a.0.cmp(&b.0).then_with(|| folded(a.2).cmp(folded(b.2)))
    };
    if found.len() > LIMIT {
        found.select_nth_unstable_by(LIMIT - 1, order);
        found.truncate(LIMIT);
    }
    found
        .into_iter()
        .map(|(_, class, label)| (class, label))
        .collect()
}

/// Whether a position of `slot` takes `class`. A class with no known kind is
/// offered everywhere.
fn takes(slot: TypeSlot, class: &ClassListing) -> bool {
    let Some(kind) = class.kind else {
        return true;
    };
    match slot {
        TypeSlot::New => kind == ClassKind::Class && !class.is_abstract,
        TypeSlot::Inherits { interface: false } => kind == ClassKind::Class && !class.is_final,
        TypeSlot::Catch => kind != ClassKind::Enum,
        TypeSlot::Inherits { interface: true } | TypeSlot::Implements => {
            kind == ClassKind::Interface
        }
        TypeSlot::Declared { .. } | TypeSlot::MethodReturn | TypeSlot::Any | TypeSlot::Using => {
            true
        }
    }
}

/// The item of a class: `label` is what the list shows and `insert` what it
/// writes.
fn class_item(
    class: &ClassListing,
    label: &str,
    insert: &str,
    nearness: u8,
    edit: Option<Insertion>,
) -> Candidate {
    let (kind, detail) = match class.kind {
        Some(ClassKind::Class) => (ItemKind::Class, class.name.clone()),
        Some(ClassKind::Interface) => (ItemKind::Interface, class.name.clone()),
        Some(ClassKind::Enum) => (ItemKind::Enum, class.name.clone()),
        None => (ItemKind::Class, "kind not known".to_string()),
    };
    Candidate {
        label: label.to_string(),
        kind,
        detail: Some(detail),
        insert: insert.to_string(),
        snippet: false,
        data: edit.map_or(ItemData::None, |edit| ItemData::Using(Box::new(edit))),
        fit: fit::OTHER,
        nearness,
    }
}

/// A package: it writes its name and a `.`, and asks for the next list.
fn package_item(name: &str) -> Candidate {
    Candidate {
        label: name.to_string(),
        kind: ItemKind::Module,
        detail: Some("package".to_string()),
        insert: format!("{name}."),
        snippet: false,
        data: ItemData::None,
        fit: fit::OTHER,
        nearness: nearness::PACKAGE,
    }
}

/// The bytes of `text` in lower case: the order of labels in a ranked answer.
fn folded(text: &str) -> impl Iterator<Item = u8> + '_ {
    text.bytes().map(|b| b.to_ascii_lowercase())
}

/// What follows `dir` in `name`, when `name` starts with it, without case.
fn after_dir<'a>(name: &'a str, dir: &str) -> Option<&'a str> {
    let head = name.get(..dir.len())?;
    head.eq_ignore_ascii_case(dir).then(|| &name[dir.len()..])
}

fn simple_name(qualified: &str) -> &str {
    qualified
        .rsplit_once('.')
        .map_or(qualified, |(_, name)| name)
}

/// The byte at which the line that holds `at` starts.
pub(crate) fn line_start(text: &str, at: u32) -> Option<u32> {
    let line = text[..at as usize].rfind('\n').map_or(0, |line| line + 1);
    u32::try_from(line).ok()
}

/// Read `tokens` up to the end of the statement that is open. `false` when
/// they end first, a reference interrupts it or the text before the cursor
/// ends in it.
pub(crate) fn skip_statement(text: &str, tokens: &mut impl Iterator<Item = Token>) -> bool {
    for token in tokens {
        match token.kind {
            Kind::Eof => return false,
            Kind::IncludeReference | Kind::IncludeArgReference | Kind::Preprop => return false,
            kind if is_directive(kind) => return false,
            Kind::Period if ends_statement(text.as_bytes(), token) => return true,
            _ => {}
        }
    }
    false
}

/// What a `USING` statement imports.
enum Import {
    /// `USING pkg.Name`.
    Explicit(String),
    /// `USING pkg.*`, as `pkg.`.
    Package(String),
    /// `USING ... FROM ASSEMBLY`, whose types the ABL class files do not hold.
    Other,
}

/// The `FROM` clause of a `USING` statement.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum UsingFrom {
    /// No clause: the type comes from the include paths.
    Unspecified,
    /// `FROM PROPATH`.
    Propath,
    /// `FROM ASSEMBLY`: a .NET type.
    Assembly,
}

/// One `USING` statement as the tokens spell it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct UsingRead {
    /// The bytes of the name (`pkg.Name` or `pkg.*`).
    pub name: (u32, u32),
    /// The byte after the period that ends the statement.
    pub end: u32,
    pub from: UsingFrom,
}

/// The rest of the `USING` statement whose keyword was read, from `tokens`:
/// what it imports and the byte at which it ends. `None` when the tokens end
/// before the period of the statement.
fn using_statement(text: &str, tokens: &mut impl Iterator<Item = Token>) -> Option<(Import, u32)> {
    let read = read_using(text, tokens)?;
    let spelled = &text[read.name.0 as usize..read.name.1 as usize];
    let import = if read.from == UsingFrom::Assembly {
        Import::Other
    } else if let Some(package) = spelled.strip_suffix('*') {
        Import::Package(package.to_string())
    } else {
        Import::Explicit(spelled.to_string())
    };
    Some((import, read.end))
}

/// [`using_statement`] with the bytes of the name and the `FROM` clause.
pub(crate) fn read_using(
    text: &str,
    tokens: &mut impl Iterator<Item = Token>,
) -> Option<UsingRead> {
    let bytes = text.as_bytes();
    // The name is the tokens that touch each other.
    let mut name: Option<(u32, u32)> = None;
    let mut open = true;
    let mut from = UsingFrom::Unspecified;
    for token in tokens {
        match token.kind {
            Kind::Eof => return None,
            // A period that no name part follows ends the statement.
            Kind::Period
                if bytes
                    .get(token.end as usize)
                    .is_none_or(|b| !is_word_byte(*b) && *b != b'*') =>
            {
                return Some(UsingRead {
                    name: name?,
                    end: token.end,
                    from,
                });
            }
            _ => {}
        }
        match name {
            None => name = Some((token.start, token.end)),
            Some((start, to)) if open && token.start == to => name = Some((start, token.end)),
            Some(_) => {
                open = false;
                let word = token.slice(text);
                if word.eq_ignore_ascii_case("ASSEMBLY") {
                    from = UsingFrom::Assembly;
                } else if token.kind == Kind::Propath || word.eq_ignore_ascii_case("PROPATH") {
                    from = UsingFrom::Propath;
                }
            }
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    fn using(text: &str) -> Option<(Import, u32)> {
        let tokens = oxabl_lexer::tokenize(text);
        let mut tokens = tokens.into_iter().filter(|t| t.kind != Kind::Comment);
        assert_eq!(tokens.next()?.kind, Kind::Using);
        using_statement(text, &mut tokens)
    }

    #[test]
    fn a_using_statement_names_a_type_or_a_package() {
        let name = |text| match using(text) {
            Some((Import::Explicit(name), _)) => format!("type {name}"),
            Some((Import::Package(name), _)) => format!("package {name}"),
            Some((Import::Other, _)) => "other".to_string(),
            None => "none".to_string(),
        };
        assert_eq!(name("USING app.Util.\n"), "type app.Util");
        assert_eq!(name("USING app.shapes.*.\n"), "package app.shapes.");
        assert_eq!(name("using Progress.Lang.*."), "package Progress.Lang.");
        assert_eq!(name("USING Foo FROM PROPATH.\n"), "type Foo");
        assert_eq!(name("USING System.* FROM ASSEMBLY.\n"), "other");
        assert_eq!(name("USING app.Util"), "none");
        assert_eq!(name("USING app.Util FROM"), "none");
    }

    #[test]
    fn a_using_statement_ends_at_its_period() {
        let text = "USING app.Util.\nUSING b.C.\n";
        assert_eq!(using(text).map(|(_, end)| end), Some(15));
    }

    #[test]
    fn a_type_is_imported_by_its_name_or_its_package() {
        let preamble = Preamble {
            explicit: vec!["app.Util".to_string()],
            packages: vec!["app.shapes.".to_string()],
            edit: None,
        };
        assert!(preamble.imports("APP.util"));
        assert!(preamble.imports("app.shapes.Circle"));
        assert!(preamble.imports("Root"), "a root type needs no import");
        assert!(!preamble.imports("app.Part"));
        assert!(!preamble.imports("app.shapes.deep.Hexagon"));
    }

    #[test]
    fn the_line_of_a_byte_starts_after_the_line_break_before_it() {
        assert_eq!(line_start("a\nbc\nd", 3), Some(2));
        assert_eq!(line_start("abc", 2), Some(0));
    }
}
