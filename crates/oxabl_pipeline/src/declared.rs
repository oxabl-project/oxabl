//! The routines and members a compilation unit declares, for the report of
//! those that nothing calls (`docs/design/references.md`, "Members that
//! nothing calls").

use oxabl_ast::{AccessModifier, AstPools, Identifier, Span, Statement, StatementKind, StmtList};

use crate::references::virtual_span;
use crate::{Navigation, Target};

/// What a [`Declared`] is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeclaredKind {
    /// An internal procedure with a body.
    Procedure,
    /// A user-defined function with a body.
    Function,
    Method,
    Property,
    /// A data member of a class.
    Variable,
}

impl DeclaredKind {
    pub fn as_str(self) -> &'static str {
        match self {
            DeclaredKind::Procedure => "procedure",
            DeclaredKind::Function => "function",
            DeclaredKind::Method => "method",
            DeclaredKind::Property => "property",
            DeclaredKind::Variable => "variable",
        }
    }
}

/// One routine, or one public or protected member of a class.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Declared {
    pub name: String,
    pub kind: DeclaredKind,
    /// The class that declares a member, as written.
    pub class: Option<String>,
    /// The name, in the file that writes it.
    pub selection: Target,
    /// The whole declaration, when one file holds it.
    pub whole: Option<Target>,
    /// Whether an annotation stands before it.
    pub annotated: bool,
    /// A method written `OVERRIDE`.
    pub is_override: bool,
    /// A method written `ABSTRACT`.
    pub is_abstract: bool,
}

impl Navigation<'_, '_> {
    /// Every internal procedure and function with a body, and every public or
    /// protected method, property and data member of a class, that the
    /// expanded unit declares. Each is placed in the file that writes its
    /// name. A declaration with no such place is left out.
    pub fn declarations(&self) -> Vec<Declared> {
        let parsed = self.parsed();
        let walk = Walk {
            navigation: self,
            pools: &parsed.program.pools,
        };
        let mut found = Vec::new();
        walk.statements(parsed.program.statements, None, &mut found);
        found
    }
}

struct Walk<'n, 's, 'a, 'p> {
    navigation: &'n Navigation<'s, 'a>,
    pools: &'p AstPools,
}

impl Walk<'_, '_, '_, '_> {
    /// The declarations among `statements`: those of a program, or the body of
    /// the class `class`.
    fn statements(&self, statements: StmtList, class: Option<&str>, found: &mut Vec<Declared>) {
        let mut annotated = false;
        for &id in self.pools.stmts(statements) {
            let statement = self.pools.stmt(id);
            if let StatementKind::Annotation(_) = statement.kind {
                annotated = true;
                continue;
            }
            self.statement(statement, class, annotated, found);
            annotated = false;
        }
    }

    fn statement(
        &self,
        statement: &Statement,
        class: Option<&str>,
        annotated: bool,
        found: &mut Vec<Declared>,
    ) {
        let visible = |access: AccessModifier| access != AccessModifier::Private;
        let mut add = |name: &Identifier, kind| {
            let Some(selection) = self.navigation.place(virtual_span(name.span)) else {
                return;
            };
            let (is_override, is_abstract) = match statement.kind {
                StatementKind::Method {
                    is_override,
                    is_abstract,
                    ..
                } => (is_override, is_abstract),
                _ => (false, false),
            };
            found.push(Declared {
                name: self.pools.name(name.name).to_string(),
                kind,
                class: class.map(str::to_string),
                selection,
                whole: self.navigation.place(virtual_span(statement.span)),
                annotated,
                is_override,
                is_abstract,
            });
        };
        match &statement.kind {
            StatementKind::Procedure {
                name,
                is_prototype: false,
                ..
            } if class.is_none() => add(name, DeclaredKind::Procedure),
            StatementKind::Function { name, .. }
                if class.is_none() && self.is_definition(statement.span) =>
            {
                add(name, DeclaredKind::Function)
            }
            StatementKind::Method { name, access, .. } if visible(*access) => {
                add(name, DeclaredKind::Method)
            }
            StatementKind::Property(property) if visible(property.access) => {
                add(&property.name, DeclaredKind::Property)
            }
            // A data member with no access modifier is private.
            StatementKind::VariableDeclaration {
                name,
                access: Some(access),
                ..
            } if class.is_some() && visible(*access) => add(name, DeclaredKind::Variable),
            StatementKind::VariableDeclarationList(list) if class.is_some() => {
                for &child in self.pools.stmts(*list) {
                    self.statement(self.pools.stmt(child), class, annotated, found);
                }
            }
            StatementKind::Class { name, body, .. } => {
                let name = self.pools.name(name.name);
                self.statements(*body, Some(name), found);
            }
            _ => {}
        }
    }

    /// Whether the `FUNCTION` statement at `span` has a body. A `FORWARD`,
    /// `IN` or `MAP TO` prototype ends with no `END`.
    fn is_definition(&self, span: Span) -> bool {
        let text = self.navigation.text(virtual_span(span)).unwrap_or_default();
        let text = text.trim_end().trim_end_matches(['.', ':']).trim_end();
        let last = text
            .rsplit(|c: char| c.is_whitespace() || c == '.')
            .next()
            .unwrap_or_default();
        last.eq_ignore_ascii_case("END") || last.eq_ignore_ascii_case("FUNCTION")
    }
}
