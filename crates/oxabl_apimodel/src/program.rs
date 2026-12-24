//! A procedure or window file: its parameters, routines and shared
//! definitions.

use std::collections::BTreeSet;

use oxabl_ast::{
    Annotation, BufferTarget, Span, Statement, StatementKind, StmtList, associate_annotations,
};
use oxabl_lexer::{Kind, Token};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::comment::{finish, pick};
use crate::declaration::Tree;
use crate::members::{body_doc, data_member};
use crate::model::{
    Access, Doc, External, Parameter, ProgramItem, Reason, Routine, RoutineKind, Shared,
    SharedKind, SharedScope, TypeRef,
};
use crate::tables::Scope;

/// The item of the file `unit`. `unit_reasons` hold for the whole file, and
/// `conditional` names the procedures with a parameter in an `&IF`.
pub(crate) fn program(
    scope: &mut Scope<'_>,
    unit: &str,
    unit_reasons: &BTreeSet<Reason>,
    conditional: &FxHashSet<String>,
) -> ProgramItem {
    let tree = scope.tree;
    let list = tree.view.program.statements;
    let mut main = Vec::new();
    main_block(tree, list, &mut main);
    let annotated = associate_annotations(&tree.pools.stmts, list);
    let annotations: FxHashMap<u32, &[&Annotation]> = annotated
        .iter()
        .filter_map(|a| Some((a.target?.span.start, a.annotations.as_slice())))
        .collect();
    let mut item = ProgramItem {
        unit: unit.to_string(),
        doc: None,
        parameters: Vec::new(),
        routines: Vec::new(),
        shared: Vec::new(),
        data: Vec::new(),
        annotations: Vec::new(),
        complete: false,
        incomplete: Vec::new(),
    };
    let mut reasons = unit_reasons.clone();
    let mut taken = FxHashSet::default();
    let mut routines = Routines::default();
    for stmt in main {
        let here = annotations.get(&stmt.span.start).copied().unwrap_or(&[]);
        let mut data = matches!(
            stmt.kind,
            StatementKind::DefineTempTable(_) | StatementKind::DefineDataset(_)
        )
        .then(|| data_member(tree, stmt))
        .flatten();
        scope.declare(stmt, data.as_mut());
        let first = here.first().map(|a| a.name.span);
        let above = || tree.comments().declaration(first, stmt.span.start);
        if let Some(mut data) = data {
            data.annotations = tree.annotations(here);
            data.doc = finish(above(), &data.annotations, Some(&[]), false);
            item.data.push(data);
        }
        if let Some(mut routine) = routine(tree, stmt, conditional) {
            routine.annotations = tree.annotations(here);
            let body = routine_body(tree, stmt);
            routine.doc = pick(above(), body).map(Box::new);
            routines.add(routine);
        } else if let Some(mut shared) = shared(tree, stmt) {
            shared.annotations = tree.annotations(here);
            shared.doc = finish(above(), &shared.annotations, Some(&[]), false);
            item.shared.push(shared);
        } else {
            if let Some(parameter) = tree.parameter(stmt) {
                reasons.extend(tree.reasons(stmt.span));
                item.parameters.push(parameter);
            }
            continue;
        }
        taken.insert(stmt.span.start);
    }
    item.routines = routines.list.into_iter().flatten().collect();
    for entry in &annotated {
        if entry.target.is_none_or(|t| !taken.contains(&t.span.start)) {
            item.annotations
                .extend(tree.annotations(&entry.annotations));
        }
    }
    item.complete = reasons.is_empty();
    item.incomplete = reasons.into_iter().collect();
    finish_docs(tree, &mut item);
    item
}

/// The doc first in the body of the procedure or function `stmt`.
fn routine_body(tree: Tree<'_>, stmt: &Statement) -> Option<Doc> {
    match &stmt.kind {
        StatementKind::Procedure { name, .. } | StatementKind::Function { name, .. } => {
            body_doc(tree, tree.header(stmt, name.span.end))
        }
        _ => None,
    }
}

/// The doc of the file, and what each routine says about its doc, once a
/// `FORWARD` declaration and its definition are one.
fn finish_docs(tree: Tree<'_>, item: &mut ProgramItem) {
    let header = tree.view.header.as_ref().and_then(|(_, doc)| doc.clone());
    let parameters = item.complete.then_some(item.parameters.as_slice());
    item.doc = finish(header, &item.annotations, parameters, false);
    for routine in &mut item.routines {
        let doc = routine.doc.take().map(|d| *d);
        let parameters = routine.complete.then_some(routine.parameters.as_slice());
        routine.doc = finish(doc, &routine.annotations, parameters, false);
    }
}

/// Every statement of the main block, in order, those in blocks included.
/// Recursion is bounded by the nesting limit of the parser.
fn main_block<'a>(tree: Tree<'a>, list: StmtList, out: &mut Vec<&'a Statement>) {
    for stmt in tree.pools.stmt_iter(list) {
        descend(tree, stmt, out);
    }
}

fn descend<'a>(tree: Tree<'a>, stmt: &'a Statement, out: &mut Vec<&'a Statement>) {
    match &stmt.kind {
        StatementKind::Block(body) | StatementKind::VariableDeclarationList(body) => {
            main_block(tree, *body, out);
        }
        StatementKind::Do { body, .. }
        | StatementKind::Repeat { body, .. }
        | StatementKind::ForEach { body, .. } => main_block(tree, *body, out),
        StatementKind::If {
            then_branch,
            else_branch,
            ..
        } => {
            for id in std::iter::once(*then_branch).chain(*else_branch) {
                descend(tree, tree.pools.stmts.get(id), out);
            }
        }
        StatementKind::Case {
            when_branches,
            otherwise,
            ..
        } => {
            for body in when_branches.iter().map(|w| w.body).chain(*otherwise) {
                main_block(tree, body, out);
            }
        }
        StatementKind::Label { body, .. } => descend(tree, tree.pools.stmts.get(*body), out),
        _ => out.push(stmt),
    }
}

/// The routines of a file in order. A `FORWARD` declaration and the
/// definition of a function are one item, at the place of the definition.
#[derive(Default)]
struct Routines {
    /// `None` where a declaration was before it moved to its definition.
    list: Vec<Option<Routine>>,
    /// The place in `list` of each function, by name in lower case.
    functions: FxHashMap<String, usize>,
}

impl Routines {
    /// Add `routine`. The definition of a function may leave the parameters to
    /// its declaration.
    fn add(&mut self, mut routine: Routine) {
        if routine.kind == RoutineKind::Function {
            let name = routine.name.to_ascii_lowercase();
            let earlier = self.functions.insert(name, self.list.len());
            if let Some(first) = earlier.and_then(|at| self.list[at].take()) {
                merge_declaration(&mut routine, first);
            }
        }
        self.list.push(Some(routine));
    }
}

/// Give `routine` what the earlier declaration `first` of it says.
fn merge_declaration(routine: &mut Routine, first: Routine) {
    if routine.parameters.is_empty() {
        routine.parameters = first.parameters;
    }
    routine.extent = routine.extent.take().or(first.extent);
    let own = routine.doc.take().map(|d| *d);
    routine.doc = pick(first.doc.map(|d| *d), own).map(Box::new);
    if first.access == Access::Private {
        routine.access = Access::Private;
    }
}

fn routine(tree: Tree<'_>, stmt: &Statement, conditional: &FxHashSet<String>) -> Option<Routine> {
    match &stmt.kind {
        StatementKind::Procedure { .. } => procedure(tree, stmt, conditional),
        StatementKind::Function {
            name,
            return_type,
            body,
            prototype_parameters,
        } => {
            let header = tree.header(stmt, name.span.end);
            let mut r = blank(tree, RoutineKind::Function, *name, header);
            // A definition has its parameters at the start of its body.
            let parameters: Vec<&Statement> = tree
                .pools
                .stmt_iter(*prototype_parameters)
                .chain(
                    tree.pools
                        .stmt_iter(*body)
                        .filter(|s| s.span.start < header.end),
                )
                .collect();
            r.parameters = parameters
                .iter()
                .filter_map(|s| tree.parameter(s))
                .collect();
            r.ty = tree.data_type(return_type);
            function_words(tree, header, &mut r);
            Some(r)
        }
        _ => None,
    }
}

fn blank(tree: Tree<'_>, kind: RoutineKind, name: oxabl_ast::Identifier, header: Span) -> Routine {
    let reasons = tree.reasons(header);
    let at = if tree.view.is_built_from_reference(name.span) {
        header.start
    } else {
        name.span.start
    };
    Routine {
        kind,
        name: tree.name(name),
        access: Access::Public,
        ty: None,
        extent: None,
        parameters: Vec::new(),
        external: None,
        declared_in: None,
        maps_to: None,
        doc: None,
        annotations: Vec::new(),
        place: tree.view.place(at),
        complete: reasons.is_empty(),
        incomplete: reasons.into_iter().collect(),
    }
}

fn procedure(tree: Tree<'_>, stmt: &Statement, conditional: &FxHashSet<String>) -> Option<Routine> {
    let StatementKind::Procedure {
        name,
        body,
        is_external,
        ..
    } = &stmt.kind
    else {
        return None;
    };
    let (name, body, is_external) = (*name, *body, *is_external);
    let header = tree.header(stmt, name.span.end);
    let mut r = blank(tree, RoutineKind::Procedure, name, header);
    let words: Vec<&Token> = tree
        .view
        .tokens_in(Span {
            start: name.span.end,
            end: header.end,
        })
        .collect();
    if words.iter().any(|t| t.kind == Kind::Private) {
        r.access = Access::Private;
    }
    r.declared_in = word_after(tree, &words, Kind::KwIn);
    if is_external {
        r.external = word_after(tree, &words, Kind::External).map(|library| External {
            library: library.trim_matches(['"', '\'']).to_string(),
            ordinal: word_after(tree, &words, Kind::Ordinal).and_then(|w| w.parse().ok()),
        });
    }
    let mut reasons: BTreeSet<Reason> = r.incomplete.iter().copied().collect();
    let mut statements = Vec::new();
    main_block(tree, body, &mut statements);
    for s in statements {
        let Some(mut parameter) = tree.parameter(s) else {
            continue;
        };
        if is_external {
            external_type(&mut parameter);
        }
        reasons.extend(tree.reasons(s.span));
        r.parameters.push(parameter);
    }
    // An include that was not read may hold parameters.
    let whole = Span {
        start: header.start,
        end: stmt.span.end,
    };
    if tree.view.elided_in(whole).0 {
        reasons.insert(Reason::IncludeNotRead);
    }
    if conditional.contains(&r.name.to_ascii_lowercase()) {
        reasons.insert(Reason::ConditionalMember);
    }
    r.complete = reasons.is_empty();
    r.incomplete = reasons.into_iter().collect();
    Some(r)
}

/// `LONG`, `DOUBLE` and the other types of a library are not classes.
fn external_type(parameter: &mut Parameter) {
    if let Some(ty) = &mut parameter.ty
        && let Some(name) = ty.class.take()
    {
        ty.data_type = Some(name.to_ascii_uppercase());
    }
}

/// The word that follows the first token of `kind`.
fn word_after(tree: Tree<'_>, words: &[&Token], kind: Kind) -> Option<String> {
    let at = words.iter().position(|t| t.kind == kind)?;
    let next = words.get(at + 1)?;
    Some(next.slice(&tree.view.text).to_string())
}

/// The words of a function header that the tree does not keep.
fn function_words(tree: Tree<'_>, header: Span, r: &mut Routine) {
    let words: Vec<&Token> = tree.view.tokens_in(header).collect();
    let open = words.iter().position(|t| t.kind == Kind::LeftParen);
    let before = &words[..open.unwrap_or(words.len())];
    if before.iter().any(|t| t.kind == Kind::Private) {
        r.access = Access::Private;
    }
    if before.iter().any(|t| t.kind == Kind::Extent) {
        let size = word_after(tree, before, Kind::Extent).and_then(|w| w.parse().ok());
        r.extent = Some(crate::model::Extent { size });
    }
    let after = &words[closing(&words, open)..];
    r.declared_in = word_after(tree, after, Kind::KwIn);
    if after.first().is_some_and(|t| t.kind == Kind::Map) {
        // `MAP [TO] name`
        let to = after.get(1).is_some_and(|t| t.kind == Kind::To);
        let name = after.get(if to { 2 } else { 1 });
        r.maps_to = name.map(|t| t.slice(&tree.view.text).to_string());
    }
}

/// The index after the parenthesis that closes the one at `open`; the end of
/// the words before `FORWARD`, `IN` or `MAP` when there is none.
fn closing(words: &[&Token], open: Option<usize>) -> usize {
    let Some(open) = open else {
        let tail = words
            .iter()
            .position(|t| matches!(t.kind, Kind::KwIn | Kind::Map));
        return tail.unwrap_or(words.len());
    };
    let mut depth = 0u32;
    for (i, t) in words.iter().enumerate().skip(open) {
        match t.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return i + 1;
                }
            }
            _ => {}
        }
    }
    words.len()
}

/// The kind of object that a `DEFINE ... SHARED` word names.
fn shared_kind(kind: Kind) -> Option<SharedKind> {
    Some(match kind {
        Kind::Variable => SharedKind::Variable,
        Kind::Buffer => SharedKind::Buffer,
        Kind::TempTable => SharedKind::TempTable,
        Kind::WorkTable | Kind::Workfile => SharedKind::WorkTable,
        Kind::Dataset => SharedKind::Dataset,
        Kind::DataSource => SharedKind::DataSource,
        Kind::Stream => SharedKind::Stream,
        Kind::Query => SharedKind::Query,
        Kind::Browse => SharedKind::Browse,
        Kind::Frame => SharedKind::Frame,
        _ => return None,
    })
}

/// `DEFINE [NEW [GLOBAL]] SHARED <kind> name`, read from the tokens: the tree
/// does not keep the word for a stream, a query or a frame.
fn shared(tree: Tree<'_>, stmt: &Statement) -> Option<Shared> {
    let mut words = tree.view.tokens_in(stmt.span);
    let first = words.next()?;
    // A statement of a list has no `DEFINE` of its own.
    let is_variable = matches!(
        &stmt.kind,
        StatementKind::VariableDeclaration {
            is_shared,
            is_new_shared,
            is_new_global_shared,
            ..
        } if *is_shared || *is_new_shared || *is_new_global_shared
    );
    if first.kind != Kind::Define && !is_variable {
        return None;
    }
    let mut scope = SharedScope::Shared;
    let mut word = words.next()?;
    if word.kind == Kind::New {
        scope = SharedScope::New;
        word = words.next()?;
    }
    if word.kind == Kind::Global {
        scope = SharedScope::NewGlobal;
        word = words.next()?;
    }
    if word.kind != Kind::Shared {
        return None;
    }
    let kind = shared_kind(words.next()?.kind)?;
    let name = words.next()?;
    let at = Span {
        start: name.start,
        end: name.end,
    };
    let reasons = tree.reasons(stmt.span);
    let mut shared = Shared {
        kind,
        name: name.slice(&tree.view.text).to_string(),
        scope,
        ty: None,
        extent: None,
        buffer_for: None,
        doc: None,
        annotations: Vec::new(),
        place: tree.view.place(at.start),
        complete: reasons.is_empty(),
        incomplete: reasons.into_iter().collect(),
    };
    declared_type(tree, stmt, &mut shared);
    Some(shared)
}

fn declared_type(tree: Tree<'_>, stmt: &Statement, shared: &mut Shared) {
    match &stmt.kind {
        StatementKind::VariableDeclaration {
            type_source,
            extent,
            ..
        } => {
            shared.ty = tree.type_source(type_source);
            shared.extent = tree.extent_word(stmt.span, *extent);
        }
        StatementKind::DefineBuffer { target, .. } => {
            let (BufferTarget::Table(table) | BufferTarget::TempTable(table)) = target;
            shared.buffer_for = Some(tree.name(*table));
        }
        _ => shared.ty = None::<TypeRef>,
    }
}
