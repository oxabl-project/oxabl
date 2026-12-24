//! The members of a class or an interface.

use oxabl_ast::{
    AccessModifier, Annotation, BufferTarget, PropertyDef, Span, Statement, StatementKind,
    StmtList, associate_annotations,
};
use oxabl_lexer::Kind;

use crate::comment::{finish, pick};
use crate::declaration::{Tree, access, extent_of};
use crate::model::{Access, Accessor, Doc, Member, MemberKind};
use crate::tables::Scope;

/// The members that `body` declares, in declaration order. `class` is the
/// name that the constructors take.
pub(crate) fn members(
    tree: Tree<'_>,
    body: StmtList,
    class: &str,
    scope: &mut Scope<'_>,
) -> Vec<Member> {
    let annotated = associate_annotations(&tree.pools.stmts, body);
    let mut out = Vec::new();
    for stmt in tree.pools.stmt_iter(body) {
        let annotations = annotated
            .iter()
            .find(|a| a.target.is_some_and(|t| t.id == stmt.id))
            .map_or(&[][..], |a| &a.annotations);
        let first = annotations.first().map(|a| a.name.span);
        let above = tree.comments().declaration(first, stmt.span.start);
        add(scope, stmt, (annotations, above), class, &mut out);
    }
    out
}

/// Recursion is bounded by the nesting limit of the parser.
fn add(
    scope: &mut Scope<'_>,
    stmt: &Statement,
    before: (&[&Annotation], Option<Doc>),
    class: &str,
    out: &mut Vec<Member>,
) {
    let tree = scope.tree;
    match &stmt.kind {
        StatementKind::Block(inner) | StatementKind::VariableDeclarationList(inner) => {
            for child in tree.pools.stmt_iter(*inner) {
                add(scope, child, before.clone(), class, out);
            }
        }
        _ => {
            let (annotations, above) = before;
            let mut member = member(tree, stmt, class);
            scope.declare(stmt, member.as_mut());
            if let Some(mut member) = member {
                member.annotations = tree.annotations(annotations);
                member.doc = member_doc(tree, stmt, above, &member);
                out.push(member);
            }
        }
    }
}

/// The doc of `member`, which `stmt` declares; `above` stands before it.
fn member_doc(
    tree: Tree<'_>,
    stmt: &Statement,
    above: Option<Doc>,
    member: &Member,
) -> Option<Box<Doc>> {
    let other = match &stmt.kind {
        StatementKind::Method { name, .. } => body_doc(tree, tree.header(stmt, name.span.end)),
        StatementKind::Constructor { .. } => body_doc(tree, tree.header(stmt, stmt.span.start)),
        StatementKind::Property(def) => tree.comments().trailing(def.name.span),
        _ => None,
    };
    let is_void = member.kind == MemberKind::Method && member.ty.is_none();
    let parameters = member.complete.then_some(member.parameters.as_slice());
    finish(pick(above, other), &member.annotations, parameters, is_void)
}

/// The doc first in the body after `header`; a header that ends with `.` has
/// no body.
pub(crate) fn body_doc(tree: Tree<'_>, header: Span) -> Option<Doc> {
    let has_body = tree.text(header).ends_with(':');
    has_body.then(|| tree.comments().body(header.end))?
}

/// A member with the given name, kind and header, and nothing else. `at` is
/// where its name is.
fn blank(tree: Tree<'_>, kind: MemberKind, name: String, at: Span, header: Span) -> Member {
    let reasons = tree.reasons(header);
    // A name from a `{...}` reference maps to the reference, not to the file
    // that declares the member.
    let at = if tree.view.is_built_from_reference(at) {
        header.start
    } else {
        at.start
    };
    Member {
        kind,
        name,
        access: Access::Private,
        is_static: false,
        is_abstract: false,
        is_override: false,
        is_final: false,
        ty: None,
        extent: None,
        parameters: Vec::new(),
        get: None,
        set: None,
        delegate: None,
        buffer_for: None,
        table: None,
        dataset: None,
        doc: None,
        annotations: Vec::new(),
        place: tree.view.place(at),
        complete: reasons.is_empty(),
        incomplete: reasons.into_iter().collect(),
    }
}

fn declared_access(modifier: Option<AccessModifier>) -> Access {
    modifier.map_or(Access::Private, access)
}

fn member(tree: Tree<'_>, stmt: &Statement, class: &str) -> Option<Member> {
    match &stmt.kind {
        StatementKind::Method { .. } | StatementKind::Constructor { .. } => {
            routine(tree, stmt, class)
        }
        StatementKind::Property(def) => Some(property(tree, stmt, def)),
        StatementKind::DefineEvent { .. } => event(tree, stmt),
        _ => data_member(tree, stmt),
    }
}

/// A method or a constructor.
fn routine(tree: Tree<'_>, stmt: &Statement, class: &str) -> Option<Member> {
    match &stmt.kind {
        StatementKind::Method {
            access: modifier,
            is_static,
            is_abstract,
            is_override,
            is_final,
            return_type,
            extent,
            name,
            parameters,
            ..
        } => {
            let header = tree.header(stmt, name.span.end);
            let mut m = blank(
                tree,
                MemberKind::Method,
                tree.name(*name),
                name.span,
                header,
            );
            m.access = access(*modifier);
            m.is_static = *is_static;
            m.is_abstract = *is_abstract;
            m.is_override = *is_override;
            m.is_final = *is_final;
            m.ty = return_type.as_ref().and_then(|t| tree.data_type(t));
            m.extent = extent.as_ref().map(extent_of);
            m.parameters = tree.parameters(*parameters);
            Some(m)
        }
        StatementKind::Constructor {
            access: modifier,
            is_static,
            parameters,
            ..
        } => {
            let header = tree.header(stmt, stmt.span.start);
            let name = class.rsplit('.').next().unwrap_or(class).to_string();
            let mut m = blank(
                tree,
                MemberKind::Constructor,
                name,
                Span {
                    start: stmt.span.start,
                    end: stmt.span.start,
                },
                header,
            );
            m.access = access(*modifier);
            m.is_static = *is_static;
            m.parameters = tree.parameters(*parameters);
            Some(m)
        }
        _ => None,
    }
}

fn property(tree: Tree<'_>, stmt: &Statement, def: &PropertyDef) -> Member {
    let first = [def.get_span, def.set_span]
        .into_iter()
        .flatten()
        .map(|s| s.start)
        .min();
    let header = Span {
        start: stmt.span.start,
        end: first.unwrap_or(stmt.span.end),
    };
    let mut m = blank(
        tree,
        MemberKind::Property,
        tree.name(def.name),
        def.name.span,
        header,
    );
    m.access = access(def.access);
    m.is_static = def.is_static;
    m.is_abstract = def.is_abstract;
    m.is_override = tree.has_word(header, Kind::Override);
    m.ty = tree.data_type(&def.data_type);
    m.extent = def.extent.as_ref().map(extent_of);
    m.get = def.get_span.map(|s| accessor(tree, stmt, s, m.access));
    m.set = def.set_span.map(|s| accessor(tree, stmt, s, m.access));
    m
}

/// The access of the `GET` or `SET` at `span`: the word before it, which the
/// tree does not keep, or else the access of the property.
fn accessor(tree: Tree<'_>, stmt: &Statement, span: Span, property: Access) -> Accessor {
    let before = Span {
        start: stmt.span.start,
        end: span.start,
    };
    let word = tree.view.tokens_in(before).last();
    let access = match word.map(|t| t.kind) {
        Some(Kind::Public) => Access::Public,
        Some(Kind::Protected) => Access::Protected,
        Some(Kind::Private) => Access::Private,
        _ => property,
    };
    Accessor { access }
}

fn event(tree: Tree<'_>, stmt: &Statement) -> Option<Member> {
    let StatementKind::DefineEvent {
        access: modifier,
        is_static,
        is_abstract,
        is_override,
        name,
        delegate,
        parameters,
    } = &stmt.kind
    else {
        return None;
    };
    let mut m = blank(
        tree,
        MemberKind::Event,
        tree.name(*name),
        name.span,
        stmt.span,
    );
    m.access = access(*modifier);
    m.is_static = *is_static;
    m.is_abstract = *is_abstract;
    m.is_override = *is_override;
    m.delegate = delegate.map(|d| tree.name(d));
    m.parameters = tree.parameters(*parameters);
    Some(m)
}

/// A variable, buffer, temp-table or dataset of the class.
pub(crate) fn data_member(tree: Tree<'_>, stmt: &Statement) -> Option<Member> {
    let new = |kind, name: oxabl_ast::Identifier, modifier, is_static| {
        let mut m = blank(tree, kind, tree.name(name), name.span, stmt.span);
        m.access = declared_access(modifier);
        m.is_static = is_static;
        m
    };
    Some(match &stmt.kind {
        StatementKind::VariableDeclaration {
            name,
            type_source,
            extent,
            access,
            is_static,
            ..
        } => {
            let mut m = new(MemberKind::Variable, *name, *access, *is_static);
            m.ty = tree.type_source(type_source);
            m.extent = tree.extent_word(stmt.span, *extent);
            m
        }
        StatementKind::DefineBuffer {
            name,
            target,
            access,
            is_static,
            ..
        } => {
            let mut m = new(MemberKind::Buffer, *name, *access, *is_static);
            let (BufferTarget::Table(table) | BufferTarget::TempTable(table)) = target;
            m.buffer_for = Some(tree.name(*table));
            m
        }
        StatementKind::DefineTempTable(def) => {
            new(MemberKind::TempTable, def.name, def.access, def.is_static)
        }
        StatementKind::DefineDataset(def) => {
            new(MemberKind::Dataset, def.name, def.access, def.is_static)
        }
        _ => return None,
    })
}
