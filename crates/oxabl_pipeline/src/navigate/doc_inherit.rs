//! The doc that a method or property with none of its own takes from the member
//! that it overrides or implements: the nearest one that has a doc, the base
//! class before the interfaces at each level.

use std::collections::VecDeque;
use std::path::Path;
use std::sync::Arc;

use oxabl_apimodel::DocFile;
use oxabl_ast::{AccessModifier, Statement, StatementKind, StmtList, declared_name};
use oxabl_index::hierarchy::{Declaring as Within, RecordNames, SameSignature, same_signature};
use oxabl_index::{class_of, method_member};
use oxabl_lexer::Token;
use oxabl_parser::Program;
use oxabl_semantic::{ClassDescriptor, ClassResolution, IndexAnswer, MemberDescriptor, SymbolKind};

use super::Navigation;
use super::comments::Shown;
use super::doc_links::Declaring;
use super::hover::{Source, member_named};

/// The supertypes of one class that are read for a doc.
const MAX_TYPES: usize = 64;

/// A text with its tokens and tree.
pub(super) struct Text<'t> {
    pub text: &'t str,
    pub tokens: &'t [Token],
    pub program: &'t Program,
}

impl<'t> Text<'t> {
    pub(super) fn source(&self) -> Source<'t> {
        Source::new(self.text, self.tokens, &self.program.pools)
    }

    /// The statement and the body of the class or interface of the text.
    pub(super) fn class(&self) -> Option<(&'t Statement, StmtList)> {
        self.program
            .top_level()
            .find_map(|statement| match statement.kind {
                StatementKind::Class { body, .. } | StatementKind::Interface { body, .. } => {
                    Some((statement, body))
                }
                _ => None,
            })
    }
}

/// A method or property that looks for the member of a supertype.
pub(super) struct Member {
    class: Arc<ClassDescriptor>,
    own: MemberDescriptor,
}

impl Member {
    /// The member that `statement` of the class of `text` declares; `None` when
    /// no member of a supertype can be in its place.
    pub(super) fn of(text: &Text<'_>, statement: &Statement) -> Option<Member> {
        let (class, _) = text.class()?;
        let pools = &text.program.pools;
        let (class, members) = class_of(
            text.program.statements,
            class,
            pools,
            text.tokens,
            text.text,
        )?;
        let own = match &statement.kind {
            StatementKind::Method { .. } => {
                method_member(statement, pools, text.tokens, text.text)?
            }
            StatementKind::Property(_) => {
                let name = text.source().name(declared_name(&statement.kind)?);
                let name = name.to_ascii_lowercase();
                let found = members
                    .named(&name)
                    .find(|member| member.kind == SymbolKind::Property);
                found?.clone()
            }
            _ => return None,
        };
        inheritable(&own).then_some(Member { class, own })
    }
}

fn inheritable(member: &MemberDescriptor) -> bool {
    !member.is_static && member.access != AccessModifier::Private
}

impl Navigation<'_, '_> {
    /// The doc that `member` takes from a supertype.
    pub(super) fn inherited_doc(&self, member: &Member) -> Option<Shown> {
        let mut seen = vec![member.class.name.clone()];
        let mut below = VecDeque::from([Arc::clone(&member.class)]);
        while let Some(class) = below.pop_front() {
            for written in class.inherits.iter().chain(&class.implements) {
                let parent = self.run.with_run_index(|index| {
                    let ClassResolution::Class(found) =
                        class.imports.resolve_class(written.as_written(), index)
                    else {
                        return None;
                    };
                    let (IndexAnswer::Found(parent), IndexAnswer::Found(members)) =
                        (index.class(&found.name), index.class_members(&found.name))
                    else {
                        return None;
                    };
                    let has = members.named(member.own.name.as_str()).next().is_some();
                    Some((parent, has))
                });
                let Some((parent, has)) = parent else {
                    continue;
                };
                if seen.len() >= MAX_TYPES || seen.contains(&parent.name) {
                    continue;
                }
                seen.push(parent.name.clone());
                if has
                    && let Some(path) = self.path_of(parent.file)
                    && let Some(doc) = self.doc_in_parent(member, &parent, &path)
                {
                    return Some(doc);
                }
                below.push_back(parent);
            }
        }
        None
    }

    /// The doc of the member of `parent`, the class of the file at `path`, that
    /// `member` is in the place of.
    fn doc_in_parent(
        &self,
        member: &Member,
        parent: &ClassDescriptor,
        path: &Path,
    ) -> Option<Shown> {
        let text = self.run.file_system().read(path).ok()?;
        let file = DocFile::read(path, &text, &self.run.index_includes());
        let parsed = Text {
            text: file.text(),
            tokens: file.tokens(),
            program: file.program(),
        };
        let statement = self.matching(member, parent, &parsed)?;
        let name = declared_name(&statement.kind)?.span;
        let doc = file.reader().declaration(name)?;
        let declaring = Declaring {
            path: path.to_path_buf(),
            statements: parsed.program.statements,
            pools: &parsed.program.pools,
        };
        let (doc, places) = self.placed(vec![doc], &declaring).pop()?;
        let (class, _) = parsed.class()?;
        let from = parsed
            .source()
            .name(declared_name(&class.kind)?)
            .to_string();
        Some(Shown {
            doc,
            places,
            from: Some(from),
            deprecated: false,
        })
    }

    /// The statement of `text`, the file of `parent`, that declares what
    /// `member` overrides or implements. Of overloads that oxabl cannot tell
    /// apart there is none.
    fn matching<'t>(
        &self,
        member: &Member,
        parent: &ClassDescriptor,
        text: &Text<'t>,
    ) -> Option<&'t Statement> {
        let (_, body) = text.class()?;
        let source = text.source();
        let pools = &text.program.pools;
        let name = member.own.name.as_str();
        let named = pools
            .stmt_iter(body)
            .filter(|statement| member_named(&source, statement, member.own.kind, name));
        let records = RecordNames::unknown();
        let mut unsettled = Vec::new();
        for statement in named {
            if member.own.kind == SymbolKind::Property {
                return Some(statement);
            }
            let Some(theirs) = method_member(statement, pools, text.tokens, text.text) else {
                continue;
            };
            if !inheritable(&theirs) {
                continue;
            }
            let same = self.run.with_run_index(|index| {
                same_signature(
                    &member.own,
                    &Within::new(&member.class.imports, index, &records),
                    &theirs,
                    &Within::new(&parent.imports, index, &records),
                )
            });
            match same {
                SameSignature::Yes => return Some(statement),
                SameSignature::Unknown => unsettled.push(statement),
                SameSignature::No => {}
            }
        }
        match unsettled.as_slice() {
            [only] => Some(only),
            _ => None,
        }
    }
}
