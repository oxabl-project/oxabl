//! The plan of a list of edits: each edit becomes text edits over the bytes of
//! the tree's text, and the plan is checked, sorted and given the trailer
//! count.
//!
//! The places that a rename edits are the table `roles` of `index.rs`; the
//! text that it only reports is in the words of that index.

use oxabl_ast::Span;
use oxabl_common::FileId;

use super::index::{Key, ObjectIndex, fold};
use super::text::{
    directive_removal, end_of_line_after, file_line_end, quote, removal, with_line_end,
};
use super::{DfEdit, EDITS_MAX, EditError, EditPlan, ObjectRef, TextEdit, Untouched};
use crate::diagnostics::SCHEMA0001;
use crate::loader::schema_from_source;
use crate::names::{SchemaNameKind, check_schema_name};
use crate::print::{AttrText, trailer_count};
use crate::token::to_u32;
use crate::tree::{Attribute, DfTree, Directive, ObjectKind, TreeTokenKind, Verb, parse_df_tree};

/// Two spellings of one attribute: the keyword that sets a flag and the one
/// that clears it. An edit of either replaces the other.
const ALIASES: &[(ObjectKind, &str, &str)] = &[
    (ObjectKind::Field, "MANDATORY", "NULL-ALLOWED"),
    (ObjectKind::Field, "CASE-SENSITIVE", "NOT-CASE-SENSITIVE"),
];

/// The keywords that may occur many times in one directive.
/// The ranks of the edits that insert at one place.
const ATTRIBUTE: u8 = 0;
const EDIT: u8 = 1;
const DIRECTIVE: u8 = 2;
const COUNT: u8 = 3;

const REPEATING: &[&str] = &["INDEX-FIELD", "TABLE-TRIGGER", "FIELD-TRIGGER"];

/// Plans `edits` over the text of `tree`. See [`DfEdit`] for each edit. The
/// plan is sorted and has no overlap; a count in the trailer that was right for
/// the text is made right for the new text.
///
/// # Errors
///
/// An [`EditError`] when an object is not found, a name or an attribute is not
/// valid, two edits change one byte, or the text does not parse.
pub fn plan_edits(tree: &DfTree, edits: &[DfEdit]) -> Result<EditPlan, EditError> {
    if edits.len() > EDITS_MAX {
        return Err(EditError::TooMany);
    }
    if tree
        .outcome()
        .diagnostics
        .iter()
        .any(|diagnostic| diagnostic.code.0 == SCHEMA0001)
    {
        return Err(EditError::Unparsed);
    }
    let index = ObjectIndex::build(tree);
    let mut collector = Collector {
        tree,
        index: &index,
        line_end: file_line_end(tree.text()),
        edits: Vec::new(),
        untouched: Vec::new(),
    };
    for edit in edits {
        collector.edit(edit)?;
        if collector.edits.len() > EDITS_MAX {
            return Err(EditError::TooMany);
        }
    }
    let plan = collector.finish()?;
    if edits.iter().any(|e| matches!(e, DfEdit::Rename { .. })) {
        loads_as_before(tree.text(), &apply_text(tree.text(), &plan))?;
    }
    Ok(plan)
}

/// The loader must say nothing about `after` that it did not say about
/// `before`, counted by code. A rename edits the names of the directives that
/// the index of the objects links to the object; a `RENAME` or an `UPDATE`
/// that names the object through another name is not one of them, and the
/// loader is what knows the names in turn.
fn loads_as_before(before: &str, after: &str) -> Result<(), EditError> {
    let file = FileId::new(1);
    let (_, old) = schema_from_source(before, file);
    let (_, new) = schema_from_source(after, file);
    let count = |list: &[oxabl_common::Diagnostic], code: &str| {
        list.iter().filter(|d| d.code.0 == code).count()
    };
    for diagnostic in &new {
        if count(&new, diagnostic.code.0) > count(&old, diagnostic.code.0) {
            return Err(EditError::ChangesTheLoad(format!(
                "{} ({})",
                diagnostic.message, diagnostic.code.0
            )));
        }
    }
    Ok(())
}

/// The places of the tree's text that the engine never edits and that can
/// name the object: a `VALEXP`, a `VALMSG`, a trigger procedure name or an
/// annotation. It reads any tree, also one that has no directive of the object,
/// so a file that only holds an expression that names it is found.
#[must_use]
pub fn untouched_names(tree: &DfTree, object: &ObjectRef) -> Vec<Untouched> {
    let Some(key) = Key::of(object) else {
        return Vec::new();
    };
    let mut places = ObjectIndex::build(tree).names(&key.name);
    places.sort_by_key(|u| (u.span.start, u.span.end));
    places.dedup();
    places
}

/// The new text: `text` with each edit of `plan` made. `plan` must be the plan
/// of the tree that `text` was read from; an edit that does not fit `text`
/// (out of range, or inside a character, or out of order) is not made.
#[must_use]
pub fn apply_text(text: &str, plan: &EditPlan) -> String {
    let mut out = String::with_capacity(text.len());
    let mut at = 0usize;
    for edit in &plan.edits {
        let (start, end) = (edit.span.start as usize, edit.span.end as usize);
        let fits = at <= start
            && start <= end
            && text.is_char_boundary(start)
            && text.is_char_boundary(end);
        if !fits {
            continue;
        }
        out.push_str(&text[at..start]);
        out.push_str(&edit.new_text);
        at = end;
    }
    out.push_str(&text[at..]);
    out
}

struct Collector<'t> {
    tree: &'t DfTree,
    index: &'t ObjectIndex<'t>,
    line_end: &'static str,
    /// Each edit with its rank: of two insertions at one place, the lower
    /// rank goes first, so that a line added to a directive comes before a
    /// directive added after it.
    edits: Vec<(u8, TextEdit)>,
    untouched: Vec<Untouched>,
}

impl<'t> Collector<'t> {
    fn edit(&mut self, edit: &DfEdit) -> Result<(), EditError> {
        match edit {
            DfEdit::SetAttribute { object, attribute } => self.set(object, attribute),
            DfEdit::RemoveAttribute { object, keyword } => self.remove_attribute(object, keyword),
            DfEdit::AddDirective { after, directive } => self.add(after.as_ref(), directive),
            DfEdit::RemoveDirective { object } => self.remove_directive(object),
            DfEdit::Rename { object, new_name } => self.rename(object, new_name),
        }
    }

    /// The one `ADD` directive of the object, as its index in the tree.
    fn add_of(&self, object: &ObjectRef) -> Result<(Key, &'t Directive), EditError> {
        let key = Key::of(object).ok_or_else(|| EditError::NotFound(object.clone()))?;
        let adds = self.index.adds(&key);
        let tree: &'t DfTree = self.tree;
        match adds.as_slice() {
            [] => Err(EditError::NotFound(object.clone())),
            [only] => Ok((key, &tree.directives()[*only as usize])),
            many => Err(EditError::Ambiguous(
                object.clone(),
                u32::try_from(many.len()).unwrap_or(u32::MAX),
            )),
        }
    }

    fn push(&mut self, rank: u8, start: u32, end: u32, new_text: String) {
        let span = Span { start, end };
        self.edits.push((rank, TextEdit { span, new_text }));
    }

    fn set(&mut self, object: &ObjectRef, attribute: &AttrText) -> Result<(), EditError> {
        let (_, directive) = self.add_of(object)?;
        check_attribute(object.kind, attribute)?;
        if REPEATING
            .iter()
            .any(|keyword| keyword.eq_ignore_ascii_case(&attribute.keyword))
        {
            return Err(EditError::RepeatedKeyword(attribute.keyword.clone()));
        }
        let text = attribute_line(attribute);
        let found = self.matching(directive, &attribute.keyword);
        match found.as_slice() {
            [] => {
                let last = directive
                    .attributes
                    .last()
                    .map_or(directive.tokens.end - 1, |a| a.tokens.end - 1);
                let at = end_of_line_after(self.tree, last);
                self.push(ATTRIBUTE, at, at, format!("{}  {text}", self.line_end));
            }
            [one] => {
                if self.tree.attribute_text(one) != text {
                    self.push(EDIT, one.span.start, one.span.end, text);
                }
            }
            _ => return Err(EditError::RepeatedKeyword(attribute.keyword.clone())),
        }
        Ok(())
    }

    fn remove_attribute(&mut self, object: &ObjectRef, keyword: &str) -> Result<(), EditError> {
        let (_, directive) = self.add_of(object)?;
        let found = self.matching(directive, keyword);
        if found.is_empty() {
            return Err(EditError::NoSuchAttribute {
                object: object.clone(),
                keyword: keyword.to_string(),
            });
        }
        for attribute in found {
            let span = removal(self.tree, attribute.tokens.start, attribute.tokens.end - 1);
            self.push(EDIT, span.start, span.end, String::new());
        }
        Ok(())
    }

    /// The attributes of `directive` that are the attribute `keyword`.
    fn matching(&self, directive: &'t Directive, keyword: &str) -> Vec<&'t Attribute> {
        directive
            .attributes
            .iter()
            .filter(|attribute| {
                same_attribute(directive.object, attribute.name(self.tree), keyword)
            })
            .collect()
    }

    fn add(&mut self, after: Option<&ObjectRef>, directive: &str) -> Result<(), EditError> {
        check_directives(directive)?;
        let body = with_line_end(directive.trim_end(), self.line_end);
        let nl = self.line_end;
        match after {
            Some(object) => {
                let (_, anchor) = self.add_of(object)?;
                let at = end_of_line_after(self.tree, anchor.tokens.end - 1);
                self.push(DIRECTIVE, at, at, format!("{nl}{nl}{body}"));
            }
            None => {
                let at = self
                    .tree
                    .trailer()
                    .map_or(to_u32(self.tree.text().len()), |t| t.span.start);
                let before = &self.tree.text()[..at as usize];
                let gap = blank_lines_missing(before, nl);
                self.push(DIRECTIVE, at, at, format!("{gap}{body}{nl}{nl}"));
            }
        }
        Ok(())
    }

    fn remove_directive(&mut self, object: &ObjectRef) -> Result<(), EditError> {
        let (key, _) = self.add_of(object)?;
        let tree = self.tree;
        let mut gone: Vec<u32> = Vec::new();
        for &at in self.index.subjects(&key) {
            if tree.directives()[at as usize].verb != Verb::Rename {
                gone.push(at);
            }
        }
        if key.kind == ObjectKind::Table {
            gone.extend_from_slice(self.index.children(&key.name));
        }
        gone.sort_unstable();
        gone.dedup();
        for &at in &gone {
            let target = &tree.directives()[at as usize];
            let span = directive_removal(tree, target.tokens.start, target.tokens.end - 1);
            self.push(EDIT, span.start, span.end, String::new());
        }
        for occurrence in self.index.occurrences(&key) {
            if gone.binary_search(&occurrence.directive).is_err() {
                let span = tree.tokens()[occurrence.token as usize].span;
                self.untouched.push(Untouched {
                    span,
                    reason: "another place names the removed object",
                });
            }
        }
        self.untouched.extend(self.index.names(&key.name));
        Ok(())
    }

    fn rename(&mut self, object: &ObjectRef, new_name: &str) -> Result<(), EditError> {
        let (key, _) = self.add_of(object)?;
        check_schema_name(schema_name_kind(object.kind), new_name)
            .map_err(EditError::InvalidName)?;
        let new_key = Key {
            name: fold(new_name),
            ..key.clone()
        };
        if new_key != key && !self.index.subjects(&new_key).is_empty() {
            return Err(EditError::NameTaken(ObjectRef {
                name: new_name.to_string(),
                ..object.clone()
            }));
        }
        let new_text = quote(new_name);
        for occurrence in self.index.occurrences(&key) {
            let span = self.tree.tokens()[occurrence.token as usize].span;
            if self.tree.token_text(occurrence.token) != new_text {
                self.push(EDIT, span.start, span.end, new_text.clone());
            }
        }
        self.untouched.extend(self.index.names(&key.name));
        Ok(())
    }

    /// Sorts the edits, refuses two that change one byte, and corrects the
    /// count of the trailer.
    fn finish(mut self) -> Result<EditPlan, EditError> {
        self.sort();
        let mut reach = 0u32;
        for (_, edit) in &self.edits {
            if edit.span.start < reach {
                return Err(EditError::Overlap(edit.span));
            }
            reach = reach.max(edit.span.end);
        }
        self.correct_trailer();
        self.untouched.sort_by_key(|u| (u.span.start, u.span.end));
        self.untouched.dedup();
        Ok(EditPlan {
            edits: self.edits.into_iter().map(|(_, edit)| edit).collect(),
            untouched: self.untouched,
        })
    }

    /// The count of the trailer, when it was right for the text before the
    /// edits: the count of `trailer_count`, made again. A count that was
    /// already wrong stays as it is and is listed; OpenEdge loads such a file
    /// (it does not read the count), so leaving it loses nothing.
    fn correct_trailer(&mut self) {
        let Some(trailer) = self.tree.trailer() else {
            return;
        };
        if self.edits.is_empty() {
            return;
        }
        let tokens = self.tree.tokens();
        let count = (trailer.tokens.start..trailer.tokens.end)
            .rev()
            .find(|&at| !tokens[at as usize].kind.is_trivia());
        let Some(count) = count else { return };
        let span = tokens[count as usize].span;
        let digits = self.tree.token_text(count);
        let before = &self.tree.text()[..trailer.span.start as usize];
        let correct = tokens[count as usize].kind == TreeTokenKind::Word
            && digits.bytes().all(|b| b.is_ascii_digit())
            && digits.parse::<u64>().ok() == Some(trailer_count(before));
        if !correct {
            self.untouched.push(Untouched {
                span,
                reason: "the trailer count was already wrong and is left as it is",
            });
            return;
        }
        let delta: i64 = self
            .edits
            .iter()
            .map(|(_, edit)| {
                let old = i64::from(edit.span.end - edit.span.start);
                i64::try_from(edit.new_text.len()).unwrap_or(i64::MAX) - old
            })
            .sum();
        if delta == 0 {
            return;
        }
        let new = u64::try_from(i64::try_from(trailer_count(before)).unwrap_or(i64::MAX) + delta)
            .unwrap_or(0);
        let width = digits.len();
        self.push(COUNT, span.start, span.end, format!("{new:0width$}"));
    }

    fn sort(&mut self) {
        self.edits
            .sort_by_key(|(rank, edit)| (edit.span.start, edit.span.end, *rank));
    }
}

/// The line break that makes `before` end with a blank line.
fn blank_lines_missing(before: &str, nl: &str) -> String {
    let trimmed = before.trim_end_matches(['\r', ' ', '\t']);
    let line_feeds = trimmed
        .bytes()
        .rev()
        .take_while(|&b| b == b'\n' || b == b'\r')
        .filter(|&b| b == b'\n')
        .count();
    match (before.is_empty(), line_feeds) {
        (true, _) | (_, 2..) => String::new(),
        (false, 1) => nl.to_string(),
        (false, 0) => format!("{nl}{nl}"),
    }
}

fn schema_name_kind(kind: ObjectKind) -> SchemaNameKind {
    match kind {
        ObjectKind::Field => SchemaNameKind::Field,
        ObjectKind::Index => SchemaNameKind::Index,
        ObjectKind::Sequence => SchemaNameKind::Sequence,
        _ => SchemaNameKind::Table,
    }
}

/// Whether `written` and `wanted` are one attribute of `kind`: the same
/// keyword in any case, or the two keywords of one of the `ALIASES`.
fn same_attribute(kind: ObjectKind, written: &str, wanted: &str) -> bool {
    written.eq_ignore_ascii_case(wanted)
        || ALIASES.iter().any(|&(k, a, b)| {
            k == kind
                && ((written.eq_ignore_ascii_case(a) && wanted.eq_ignore_ascii_case(b))
                    || (written.eq_ignore_ascii_case(b) && wanted.eq_ignore_ascii_case(a)))
        })
}

/// The text of an attribute line after the indent.
fn attribute_line(attribute: &AttrText) -> String {
    match &attribute.value {
        Some(value) => format!("{} {value}", attribute.keyword),
        None => attribute.keyword.clone(),
    }
}

/// Checks that the keyword is one of the kind and that the text is one
/// attribute: read after the header of an object of the kind, it gives one
/// attribute that covers the whole text.
fn check_attribute(kind: ObjectKind, attribute: &AttrText) -> Result<(), EditError> {
    let invalid = || EditError::InvalidAttribute(attribute.keyword.clone());
    if kind.attribute(&attribute.keyword).is_none() {
        return Err(invalid());
    }
    let header = match kind {
        ObjectKind::Table => "ADD TABLE \"x\"",
        ObjectKind::Field => "ADD FIELD \"x\" OF \"t\" AS integer",
        ObjectKind::Index => "ADD INDEX \"x\" ON \"t\"",
        _ => "ADD SEQUENCE \"x\"",
    };
    let line = attribute_line(attribute);
    let text = format!("{header}\n  {line}\n");
    let tree = parse_df_tree(&text, FileId::UNKNOWN);
    let clean = !tree
        .outcome()
        .diagnostics
        .iter()
        .any(|diagnostic| diagnostic.code.0 == SCHEMA0001);
    let whole = match tree.directives() {
        [directive] => match directive.attributes.as_slice() {
            [one] => {
                tree.attribute_text(one) == line
                    && one.name(&tree).eq_ignore_ascii_case(&attribute.keyword)
            }
            _ => false,
        },
        _ => false,
    };
    if clean && whole && tree.trailer().is_none() {
        Ok(())
    } else {
        Err(invalid())
    }
}

/// Checks that `text` is whole directives with no trailer.
fn check_directives(text: &str) -> Result<(), EditError> {
    let tree = parse_df_tree(text, FileId::UNKNOWN);
    let clean = !tree
        .outcome()
        .diagnostics
        .iter()
        .any(|diagnostic| diagnostic.code.0 == SCHEMA0001);
    if !clean {
        return Err(EditError::InvalidDirective("the text has a parse error"));
    }
    if tree.directives().is_empty() || tree.trailer().is_some() {
        return Err(EditError::InvalidDirective(
            "the text is not whole directives",
        ));
    }
    let first = tree.directives()[0].span.start as usize;
    let only_trivia = tree
        .tokens()
        .iter()
        .take_while(|token| (token.span.start as usize) < first)
        .all(|token| token.kind.is_trivia());
    let known = tree.directives().iter().all(has_header);
    if only_trivia && known {
        Ok(())
    } else {
        Err(EditError::InvalidDirective(
            "the text is not whole directives",
        ))
    }
}

/// Whether a directive is an annotation, or has a verb, an object and the names
/// that its form needs.
fn has_header(directive: &Directive) -> bool {
    let needed = match (directive.verb, directive.object) {
        (Verb::Annotation, _) => 0,
        (Verb::Unknown, _) | (_, ObjectKind::Unknown) => return false,
        (Verb::Rename, _) => 2,
        (_, ObjectKind::Field | ObjectKind::Index) => 2,
        _ => 1,
    };
    directive.names.len() >= needed
}
