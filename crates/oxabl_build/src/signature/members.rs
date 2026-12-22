//! The bodies and the private members of a class, from its tree.

use std::ops::Range;

use oxabl_ast::{AccessModifier, Statement, StatementKind, StmtList};
use oxabl_lexer::{Kind, Token};
use oxabl_parser::Program;
use oxabl_pipeline::ExpandedUnit;
use rustc_hash::FxHashSet;

use super::{NoSignature, covers};

/// What the signature of a class can leave out. Both lists are sorted, and the
/// ranges of one list are apart.
#[derive(Default)]
pub(super) struct Members {
    /// The statements of each method, constructor, destructor and accessor.
    pub bodies: Vec<Range<u32>>,
    private: Vec<Private>,
}

/// A private variable, method or property.
#[derive(Debug, Clone)]
pub(super) struct Private {
    /// The names it declares, in the expanded text.
    names: Vec<Range<u32>>,
    pub span: Range<u32>,
    /// Text that stays names it, so it stays too: `LIKE` of a public member
    /// reads the type of a private one.
    pub kept: bool,
}

impl Members {
    /// The members of the one class or interface of `unit`. An enum has none:
    /// its whole text is its signature.
    pub(super) fn of(unit: &ExpandedUnit) -> Result<Members, NoSignature> {
        let program = unit.program();
        let mut types = 0;
        let mut members = Members::default();
        for statement in program.top_level() {
            match &statement.kind {
                StatementKind::Class { body, .. } | StatementKind::Interface { body, .. } => {
                    types += 1;
                    members.read(program, *body)?;
                }
                StatementKind::Empty if is_enum(unit, statement) => types += 1,
                StatementKind::Skipped { .. } => return Err(NoSignature::Unparsed),
                _ => {}
            }
        }
        if types != 1 {
            return Err(NoSignature::NotAClass);
        }
        Ok(members)
    }

    fn read(&mut self, program: &Program, body: StmtList) -> Result<(), NoSignature> {
        for statement in program.stmt_iter(body) {
            match &statement.kind {
                StatementKind::Skipped { .. } => return Err(NoSignature::Unparsed),
                StatementKind::Method {
                    access, name, body, ..
                } => {
                    self.body(program, *body)?;
                    self.private_if(*access, [name], statement);
                }
                StatementKind::Constructor { body, .. } | StatementKind::Destructor { body } => {
                    self.body(program, *body)?;
                }
                StatementKind::Property(property) => {
                    for accessor in [property.get_body, property.set_body].into_iter().flatten() {
                        self.body(program, accessor)?;
                    }
                    self.private_if(property.access, [&property.name], statement);
                }
                StatementKind::VariableDeclaration { access, name, .. } => {
                    let access = access.unwrap_or(AccessModifier::Private);
                    self.private_if(access, [name], statement);
                }
                StatementKind::VariableDeclarationList(list) => {
                    self.variables(program, statement, *list);
                }
                _ => {}
            }
        }
        Ok(())
    }

    /// `VAR PRIVATE INTEGER a, b.`: one statement, private when each name is.
    fn variables(&mut self, program: &Program, statement: &Statement, list: StmtList) {
        let mut names = Vec::new();
        for declaration in program.stmt_iter(list) {
            let StatementKind::VariableDeclaration { access, name, .. } = &declaration.kind else {
                return;
            };
            if access.is_some_and(|access| access != AccessModifier::Private) {
                return;
            }
            names.push(name);
        }
        self.private_if(AccessModifier::Private, names, statement);
    }

    fn private_if<'a>(
        &mut self,
        access: AccessModifier,
        names: impl IntoIterator<Item = &'a oxabl_ast::Identifier>,
        statement: &Statement,
    ) {
        if access != AccessModifier::Private {
            return;
        }
        self.private.push(Private {
            names: names
                .into_iter()
                .map(|name| name.span.start..name.span.end)
                .collect(),
            span: statement.span.start..statement.span.end,
            kept: false,
        });
    }

    /// The range from the first statement of `body` to its last one.
    fn body(&mut self, program: &Program, body: StmtList) -> Result<(), NoSignature> {
        let mut statements = program.stmts(body).iter();
        let Some(first) = statements.next() else {
            return Ok(());
        };
        let last = statements.next_back().unwrap_or(first);
        let (first, last) = (
            program.pools.stmts.get(*first),
            program.pools.stmts.get(*last),
        );
        let range = first.span.start..last.span.end;
        let after = self.bodies.last().map_or(0, |body| body.end);
        if range.start < after || range.is_empty() {
            return Err(NoSignature::Unparsed);
        }
        self.bodies.push(range);
        Ok(())
    }
}

fn is_enum(unit: &ExpandedUnit, statement: &Statement) -> bool {
    let tokens = unit.tokens();
    let first = tokens.partition_point(|token| token.start < statement.span.start);
    tokens[first..]
        .iter()
        .take_while(|token| token.start < statement.span.end)
        .any(|token| token.kind == Kind::KwEnum)
}

/// The private members of `members`, with `kept` set on each one that the kept
/// text names, also through another kept member.
pub(super) fn referenced(text: &str, tokens: &[Token], members: &Members) -> Vec<Private> {
    let mut private = members.private.clone();
    let spans: Vec<Range<u32>> = private.iter().map(|member| member.span.clone()).collect();
    let mut words = FxHashSet::default();
    let outside = |token: &&Token| !covers(&members.bodies, token);
    for token in tokens.iter().filter(outside) {
        if !covers(&spans, token) {
            add_words(&mut words, text, token);
        }
    }
    let mut found = true;
    // Each round keeps a member or ends the loop.
    while found {
        found = false;
        for member in private.iter_mut().filter(|member| !member.kept) {
            let named = member.names.iter().any(|name| {
                let name = &text[name.start as usize..name.end as usize];
                words.contains(&name.to_ascii_lowercase())
            });
            if !named {
                continue;
            }
            member.kept = true;
            found = true;
            let first = tokens.partition_point(|token| token.start < member.span.start);
            let own = tokens[first..]
                .iter()
                .take_while(|token| token.start < member.span.end);
            for token in own.filter(outside) {
                // Its own name is no reference to another member.
                if !member.names.iter().any(|name| name.start == token.start) {
                    add_words(&mut words, text, token);
                }
            }
        }
    }
    private
}

/// The names a token can refer to: `tt.field` and `obj:member` name each part.
fn add_words(words: &mut FxHashSet<String>, text: &str, token: &Token) {
    let written = &text[token.start as usize..token.end as usize];
    for part in written.split(['.', ':']).filter(|part| !part.is_empty()) {
        words.insert(part.to_ascii_lowercase());
    }
}
