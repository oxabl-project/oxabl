//! One file of the input, read into its items.

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_ast::{Span, Statement, StatementKind, StmtList};
use oxabl_index::{BatchIndex, IncludeContext};
use oxabl_lexer::{Kind, Token, tokenize};
use oxabl_parser::{Parser, Program};
use oxabl_semantic::{ClassResolution, ImportContext};
use oxabl_workspace::is_encrypted;
use rustc_hash::FxHashMap;

use crate::Input;
use crate::condition::{Conditions, Varying, conditions, has_conditional_parameter};
use crate::declaration::Tree;
use crate::include::include_item;
use crate::links;
use crate::model::{Include, ParseState, ProgramItem, Reason, TypeItem, TypeKind, Unit, UnitKind};
use crate::paths::Paths;
use crate::program::program;
use crate::tables::Scope;
use crate::types::types;
use crate::view::View;

/// What one file gives.
pub(crate) struct Read {
    pub unit: Unit,
    pub include: Option<Include>,
    /// `resolved` holds the folded name that the index gave.
    pub types: Vec<TypeItem>,
    pub program: Option<ProgramItem>,
    /// Each include of the file's expansion, as the model writes the paths:
    /// (the file that names it, the file).
    pub includes: Vec<(String, String)>,
}

fn kind_by_extension(path: &Path) -> UnitKind {
    let is = |wanted: &str| {
        path.extension()
            .is_some_and(|e| e.eq_ignore_ascii_case(wanted))
    };
    if is("i") {
        UnitKind::Include
    } else if is("cls") {
        UnitKind::Class
    } else if is("w") {
        UnitKind::Window
    } else {
        UnitKind::Procedure
    }
}

/// A unit that gives no items.
pub(crate) fn empty(path: &Path, paths: &Paths, parse: ParseState) -> Read {
    Read {
        unit: Unit {
            path: paths.relative(path),
            kind: kind_by_extension(path),
            parse,
        },
        include: None,
        types: Vec::new(),
        program: None,
        includes: Vec::new(),
    }
}

pub(crate) fn read(path: &Path, input: &Input<'_>, paths: &Paths, index: &BatchIndex<'_>) -> Read {
    let source = match input.fs.read(path) {
        Ok(source) => source,
        Err(error) if is_encrypted(&error) => return empty(path, paths, ParseState::Encrypted),
        Err(_) => return empty(path, paths, ParseState::Unreadable),
    };
    if kind_by_extension(path) == UnitKind::Include {
        return include_unit(path, &source, paths);
    }
    let context = IncludeContext {
        fs: input.fs,
        include_paths: input.include_paths,
        root_relative_paths: input.root_relative_paths,
        predefined: input.predefined,
    };
    let view = View::read(path, &source, &context, paths);
    let tree = Tree::new(&view);
    let parsed = if view.program.errors.is_empty() {
        ParseState::Parsed
    } else {
        ParseState::Errors
    };
    let is_procedure = matches!(
        kind_by_extension(path),
        UnitKind::Procedure | UnitKind::Window
    );
    let (reasons, conditional) = unit_reasons(tree, &source, input, is_procedure);
    let unit_path = paths.relative(path);
    let mut types = types(tree, input.schema, &unit_path, &reasons);
    let mut program = (is_procedure && types.is_empty()).then(|| {
        let mut scope = Scope::new(tree, input.schema, false);
        program(&mut scope, &unit_path, &reasons, &conditional.routines)
    });
    resolve(&view, &mut types, program.as_mut(), index);
    let kind = match types.first() {
        Some(first) => match first.kind {
            TypeKind::Class => UnitKind::Class,
            TypeKind::Interface => UnitKind::Interface,
            TypeKind::Enum => UnitKind::Enum,
        },
        None => kind_by_extension(path),
    };
    let includes = view
        .includes
        .iter()
        .map(|(by, file)| (paths.relative(by), paths.relative(file)))
        .collect();
    Read {
        unit: Unit {
            path: unit_path,
            kind,
            parse: parsed,
        },
        include: None,
        types,
        program,
        includes,
    }
}

fn include_unit(path: &Path, source: &Arc<str>, paths: &Paths) -> Read {
    let relative = paths.relative(path);
    let mut read = empty(path, paths, ParseState::Parsed);
    if !parse(&tokenize(source), source).errors.is_empty() {
        read.unit.parse = ParseState::Errors;
    }
    read.include = Some(include_item(&relative, source));
    read
}

fn parse(tokens: &[Token], source: &str) -> Program {
    Parser::new(tokens, source).parse_program()
}

/// The bodies of routines: what they hold is not part of the surface.
fn bodies(tree: Tree<'_>, list: StmtList, out: &mut Vec<Span>) {
    for stmt in tree.pools.stmt_iter(list) {
        match &stmt.kind {
            StatementKind::Class { body, .. } | StatementKind::Interface { body, .. } => {
                bodies(tree, *body, out);
            }
            StatementKind::Block(inner) => bodies(tree, *inner, out),
            StatementKind::Method { name, .. }
            | StatementKind::Procedure { name, .. }
            | StatementKind::Function { name, .. } => body_after(tree, stmt, name.span.end, out),
            StatementKind::Constructor { .. } | StatementKind::Destructor { .. } => {
                body_after(tree, stmt, stmt.span.start, out);
            }
            StatementKind::Property(def) => {
                out.extend([def.get_span, def.set_span].into_iter().flatten());
            }
            _ => {}
        }
    }
}

fn body_after(tree: Tree<'_>, stmt: &Statement, after: u32, out: &mut Vec<Span>) {
    let header = tree.header(stmt, after);
    out.push(Span {
        start: header.end,
        end: stmt.span.end,
    });
}

/// The reasons that hold for every item of the file, and what an `&IF` is
/// around.
fn unit_reasons(
    tree: Tree<'_>,
    source: &Arc<str>,
    input: &Input<'_>,
    is_procedure: bool,
) -> (BTreeSet<Reason>, Conditions) {
    let view = tree.view;
    let mut reasons = BTreeSet::new();
    if !view.program.errors.is_empty() {
        reasons.insert(Reason::ParseErrors);
    }
    let mut routine_bodies = Vec::new();
    bodies(tree, view.program.statements, &mut routine_bodies);
    let hidden = view.hidden_outside(&routine_bodies);
    if hidden.include || view.not_expanded {
        reasons.insert(Reason::IncludeNotRead);
    }
    if hidden.undefined {
        reasons.insert(Reason::UndefinedReference);
    }
    let mut conditional = written_conditions(source, is_procedure, view.varying());
    conditional.unit |= hidden.varying;
    conditional.add(included_conditions(
        tree,
        &routine_bodies,
        input,
        is_procedure,
    ));
    if conditional.unit {
        reasons.insert(Reason::ConditionalMember);
    }
    (reasons, conditional)
}

/// What a varying branch of the text as written is around.
fn written_conditions(source: &str, is_procedure: bool, varying: Option<&Varying>) -> Conditions {
    let Some(varying) = varying.filter(|v| !v.is_empty()) else {
        return Conditions::default();
    };
    let tokens = tokenize(source);
    conditions(&parse(&tokens, source), &tokens, is_procedure, varying)
}

/// Whether a varying branch of a fragment could be around a declaration: a
/// word that declares, or a reference, in its body.
fn condition_can_declare(tokens: &[Token], source: &str, varying: &Varying) -> bool {
    tokens
        .iter()
        .filter(|t| varying.contains(t.start))
        .any(|t| {
            matches!(
                t.kind,
                Kind::Define
                    | Kind::Variable
                    | Kind::Procedure
                    | Kind::Function
                    | Kind::Method
                    | Kind::Constructor
                    | Kind::Destructor
                    | Kind::Field
                    | Kind::Index
                    | Kind::Class
                    | Kind::Interface
            ) || t.slice(source).starts_with('{')
        })
}

/// [`written_conditions`] of each include. One outside every body counts for
/// the file, and so does one that does not parse alone and whose varying branch
/// could be around a declaration. One in the body of an internal procedure
/// counts for that procedure, when a varying branch is around a parameter of
/// it, or when another compile could include another file there.
fn included_conditions(
    tree: Tree<'_>,
    routine_bodies: &[Span],
    input: &Input<'_>,
    is_procedure: bool,
) -> Conditions {
    let mut procedures = Vec::new();
    procedure_bodies(tree, tree.view.program.statements, &mut procedures);
    let routine_bodies = Varying::new(routine_bodies.to_vec());
    let mut seen: FxHashMap<PathBuf, (Conditions, bool)> = FxHashMap::default();
    let mut found = Conditions::default();
    for (at, path, renamed) in tree.view.included() {
        let in_body = routine_bodies.contains(at);
        // The procedures of a file are in order and apart.
        let next = procedures.partition_point(|(_, b)| b.start <= at);
        let procedure = procedures[..next].last().filter(|(_, b)| at < b.end);
        if in_body && procedure.is_none() {
            continue;
        }
        if let Some((name, _)) = procedure
            && renamed
        {
            found.routines.insert(name.to_ascii_lowercase());
        }
        let Some(varying) = tree.view.varying_in(path) else {
            continue;
        };
        let (unit, parameter) = seen.entry(path.to_path_buf()).or_insert_with(|| {
            let Ok(source) = input.fs.read(path) else {
                return (Conditions::default(), false);
            };
            let tokens = tokenize(&source);
            let program = parse(&tokens, &source);
            let broken =
                !program.errors.is_empty() && condition_can_declare(&tokens, &source, varying);
            let mut found = conditions(&program, &tokens, is_procedure, varying);
            found.unit |= broken;
            (
                found,
                broken || has_conditional_parameter(&program, varying),
            )
        });
        match procedure {
            Some((name, _)) if *parameter => {
                found.routines.insert(name.to_ascii_lowercase());
            }
            Some(_) => {}
            None => {
                found.unit |= unit.unit;
                found.routines.extend(unit.routines.iter().cloned());
            }
        }
    }
    found
}

/// Each internal procedure of the main block with the range of its body.
fn procedure_bodies(tree: Tree<'_>, list: StmtList, out: &mut Vec<(String, Span)>) {
    for stmt in tree.pools.stmt_iter(list) {
        match &stmt.kind {
            StatementKind::Block(inner) => procedure_bodies(tree, *inner, out),
            StatementKind::Procedure { name, .. } => {
                let header = tree.header(stmt, name.span.end);
                out.push((
                    tree.name(*name),
                    Span {
                        start: header.end,
                        end: stmt.span.end,
                    },
                ));
            }
            _ => {}
        }
    }
}

/// Put the folded name that the index resolves each supertype to in
/// `resolved`, and name the types of the links.
fn resolve(
    view: &View,
    types: &mut [TypeItem],
    program: Option<&mut ProgramItem>,
    index: &BatchIndex<'_>,
) {
    let has_supertypes = types
        .iter()
        .any(|t| !t.inherits.is_empty() || !t.implements.is_empty());
    // A link has a `[` or a `{@link`, so most files need no import list.
    let may_link = view.text.contains('[') || view.text.contains("{@link");
    if !has_supertypes && !may_link {
        return;
    }
    let imports = ImportContext::from_statements(view.program.statements, &view.program.pools);
    links::name_types(&imports, index, types, program);
    for item in types {
        for supertype in item.inherits.iter_mut().chain(&mut item.implements) {
            if let ClassResolution::Class(class) = imports.resolve_class(&supertype.name, index) {
                supertype.resolved = Some(class.name.as_str().to_string());
            }
        }
    }
}
