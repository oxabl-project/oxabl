//! The doc of the routine of a signature and of each of its parameters, read
//! when a client asks for signature help.

use std::path::PathBuf;

use oxabl_apimodel::DocReader;
use oxabl_ast::{Span, Statement, StatementKind, StmtList, declared_name};
use oxabl_common::VirtualSpan;

use super::Navigation;
use super::comments::{Docs, Read, markdown_of};
use super::doc_inherit::Text;
use super::hover::{Source, find_declaration, parameters_of};
use super::signature::{SignatureHelp, class_of, function_parameters, label_of, param_name};

/// The declaration that one signature is of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum RoutineAt {
    /// A declaration of the unit, by the span of its name in the expanded
    /// text; a constructor by the empty span at its start.
    Local(VirtualSpan),
    /// A method of the class of a file.
    Method { path: PathBuf, name: String },
    /// A constructor of the class of a file.
    Constructor { path: PathBuf },
    /// The program of a procedure file.
    Program(PathBuf),
    /// An internal procedure of another file.
    Procedure { path: PathBuf, name: String },
}

impl RoutineAt {
    pub(super) fn constructor_of_unit(start: u32) -> RoutineAt {
        RoutineAt::Local(VirtualSpan::new(start, start))
    }
}

/// Where the docs of one signature are.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SignatureDocAt {
    at: RoutineAt,
    /// The name of each entry of the parameter list.
    parameters: Vec<Option<String>>,
}

impl SignatureDocAt {
    pub(super) fn new(at: RoutineAt, parameters: Vec<Option<String>>) -> Self {
        SignatureDocAt { at, parameters }
    }
}

impl Navigation<'_, '_> {
    /// Add the doc comments to each signature of `help`: that of the routine,
    /// and that of each parameter. A comment is read here only.
    pub fn add_signature_docs(&self, help: &mut SignatureHelp) {
        for signature in &mut help.signatures {
            let Some(found) = &signature.doc else {
                continue;
            };
            let docs = self.routine_docs(&found.at, &signature.label);
            if let Some(markdown) = markdown_of(&docs.docs) {
                signature.documentation = Some(match signature.documentation.take() {
                    Some(said) => format!("{said}\n\n---\n\n{markdown}"),
                    None => markdown,
                });
            }
            signature.parameter_docs = found
                .parameters
                .iter()
                .map(|name| parameter_markdown(&docs, name.as_deref()?))
                .collect();
        }
    }

    /// The docs of the routine at `at` whose signature reads `label`.
    fn routine_docs(&self, at: &RoutineAt, label: &str) -> Docs {
        match at {
            RoutineAt::Local(name) => {
                let name = Span {
                    start: name.start,
                    end: name.end,
                };
                self.in_unit(|reader, text| local_routine(reader, &text, name))
            }
            RoutineAt::Method { path, name } => self.in_file(path, |reader, file| {
                let source = file.source();
                let found = one_of(&file, &source, label, None, |member| {
                    matches!(&member.kind, StatementKind::Method { name: own, .. }
                        if source.name(own).eq_ignore_ascii_case(name))
                });
                routine(reader, &file, found, true)
            }),
            RoutineAt::Constructor { path } => self.in_file(path, |reader, file| {
                let source = file.source();
                let Some((_, class, _)) = class_of(&source, file.program.statements) else {
                    return Read::default();
                };
                let short = class.rsplit('.').next().unwrap_or(&class);
                let found = one_of(&file, &source, label, Some(short), |member| {
                    matches!(
                        member.kind,
                        StatementKind::Constructor {
                            is_static: false,
                            ..
                        }
                    )
                });
                routine(reader, &file, found, false)
            }),
            RoutineAt::Program(path) => self.in_file(path, |reader, file| {
                let mut read = Read::one(reader.program_doc());
                let statements = file.program.statements;
                let parameters = parameters_of(&file.program.pools, statements);
                add_parameters(reader, &file.source(), &parameters, &mut read);
                read
            }),
            RoutineAt::Procedure { path, name } => self.in_file(path, |reader, file| {
                let source = file.source();
                let found = file.program.top_level().find(|statement| {
                    matches!(&statement.kind, StatementKind::Procedure { name: own, .. }
                        if source.name(own).eq_ignore_ascii_case(name))
                });
                routine(reader, &file, found, false)
            }),
        }
    }
}

/// The doc of the parameter `name`: its own comment or the `@param` of its
/// routine, else the `@param` of the doc that the routine shows.
fn parameter_markdown(docs: &Docs, name: &str) -> Option<String> {
    let own = docs
        .params
        .iter()
        .find(|(own, _)| own.eq_ignore_ascii_case(name));
    if let Some((_, shown)) = own {
        return crate::doc_render::markdown(&shown.doc, &shown.places);
    }
    docs.docs.iter().find_map(|shown| {
        let said = shown
            .doc
            .params
            .iter()
            .find(|p| p.name.eq_ignore_ascii_case(name) && !p.text.is_empty())?;
        let mut only = oxabl_apimodel::Doc::default();
        only.body = Some(said.text.clone());
        crate::doc_render::markdown(&only, &shown.places)
    })
}

/// The one member of the class that `wanted` takes: the only one, or of
/// several the one whose signature reads `label`.
fn one_of<'s>(
    file: &Text<'s>,
    source: &Source<'s>,
    label: &str,
    class: Option<&str>,
    wanted: impl Fn(&Statement) -> bool,
) -> Option<&'s Statement> {
    let (_, body) = file.class()?;
    let found: Vec<&'s Statement> = file
        .program
        .pools
        .stmt_iter(body)
        .filter(|member| wanted(member))
        .collect();
    match found.as_slice() {
        [one] => Some(one),
        several => several
            .iter()
            .copied()
            .find(|member| label_of(source, member, class).as_deref() == Some(label)),
    }
}

/// The routine of the unit whose name is at `name`.
fn local_routine(reader: &DocReader<'_>, text: &Text<'_>, name: Span) -> Read {
    let member = text.class().and_then(|(_, body)| {
        text.program
            .pools
            .stmt_iter(body)
            .find(|statement| declared_name(&statement.kind).is_some_and(|own| own.span == name))
    });
    let statement = member.or_else(|| {
        let found = find_declaration(
            &text.program.pools,
            text.program.statements,
            VirtualSpan::new(name.start, name.end),
        )?;
        Some(found.statement)
    });
    let mut read = Read::default();
    read.declaration(reader, text, name, member);
    if let Some(statement) = statement {
        let source = text.source();
        let parameters = routine_parameters(&source, statement, text.program.statements);
        add_parameters(reader, &source, &parameters, &mut read);
    }
    read
}

/// The docs of the routine `statement` of `file` and of its parameters.
/// `inherits` says that a member with no doc takes that of a supertype.
fn routine(
    reader: &DocReader<'_>,
    file: &Text<'_>,
    statement: Option<&Statement>,
    inherits: bool,
) -> Read {
    let mut read = Read::default();
    let Some(statement) = statement else {
        return read;
    };
    let name = match declared_name(&statement.kind) {
        Some(own) => own.span,
        None => Span {
            start: statement.span.start,
            end: statement.span.start,
        },
    };
    read.declaration(reader, file, name, inherits.then_some(statement));
    let source = file.source();
    let parameters = routine_parameters(&source, statement, file.program.statements);
    add_parameters(reader, &source, &parameters, &mut read);
    read
}

fn routine_parameters<'a>(
    source: &Source<'a>,
    statement: &Statement,
    scope: StmtList,
) -> Vec<&'a Statement> {
    let pools = source.pools();
    match &statement.kind {
        StatementKind::Method { parameters, .. }
        | StatementKind::Constructor { parameters, .. } => parameters_of(pools, *parameters),
        StatementKind::Function { .. } => function_parameters(source, statement, scope),
        StatementKind::Procedure { body, .. } => parameters_of(pools, *body),
        _ => Vec::new(),
    }
}

fn add_parameters(
    reader: &DocReader<'_>,
    source: &Source<'_>,
    parameters: &[&Statement],
    read: &mut Read,
) {
    for statement in parameters {
        let Some(name) = param_name(source, statement) else {
            continue;
        };
        let doc = declared_name(&statement.kind).and_then(|own| reader.declaration(own.span));
        if let Some(doc) = doc {
            read.params.push((name, doc));
        }
    }
}
