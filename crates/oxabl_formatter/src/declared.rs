//! The names that a file declares, for the keyword pass.
//!
//! A variable, a field, a parameter, a buffer, a stream, a frame, a procedure, a
//! function, a method, a property or a label can be spelled like a keyword
//! (`DEFINE VARIABLE procedure AS CHARACTER`). The compiler keeps the spelling
//! of such a name at run time (the name of a widget, a default label), so a
//! keyword pass must not recase it, at the declaration or at any use.
//!
//! Two sources give the names, and both fail closed:
//!
//! - the tree: each statement that declares a name, in every block (the parser
//!   records the name of a declaration even when it is spelled like a keyword);
//! - the tokens: the word after the object of each `DEFINE` (`DEFINE QUERY q`),
//!   and a word before `AS` or `LIKE`, which cover a declaration that the parser
//!   read without modelling it.
//!
//! A use is then any token spelled like a declared name. A word that is both a
//! keyword and a declared name stays as written everywhere in the file.

use oxabl_ast::{AstPools, FoldedNames, Identifier, ParameterType, Statement, StatementKind};
use oxabl_lexer::{Kind, Token};
use oxabl_parser::Program;

use crate::tree::block_children;

/// The case-folded names a file declares.
pub(crate) struct Declared {
    names: FoldedNames,
}

impl Declared {
    pub(crate) fn new(source: &str, toks: &[Token], program: &Program) -> Self {
        let mut declared = Declared {
            names: FoldedNames::new(),
        };
        declared.collect_tree(program);
        declared.collect_tokens(source, toks);
        declared
    }

    /// Whether `word` is spelled like a name that the file declares.
    pub(crate) fn contains(&self, word: &str) -> bool {
        self.names.lookup(word).is_some()
    }

    fn add(&mut self, text: &str) {
        self.names.intern(text);
    }

    fn add_ident(&mut self, pools: &AstPools, ident: Identifier) {
        self.add(pools.ident(ident));
    }

    fn collect_tree(&mut self, program: &Program) {
        let pools = &program.pools;
        let mut work: Vec<&Statement> = program.top_level().collect();
        while let Some(stmt) = work.pop() {
            self.statement(pools, &stmt.kind);
            children(pools, &stmt.kind, &mut work);
        }
    }

    fn statement(&mut self, pools: &AstPools, kind: &StatementKind) {
        match kind {
            StatementKind::VariableDeclaration { name, .. }
            | StatementKind::Procedure { name, .. }
            | StatementKind::Function { name, .. }
            | StatementKind::Method { name, .. }
            | StatementKind::DefineBuffer { name, .. }
            | StatementKind::DefineStream { name }
            | StatementKind::DefineFrame { name, .. }
            | StatementKind::DefineWidget { name }
            | StatementKind::DefineDataSource { name, .. }
            | StatementKind::DefineEvent { name, .. }
            | StatementKind::Catch {
                error_var: name, ..
            } => self.add_ident(pools, *name),
            StatementKind::Do {
                loop_var: Some(name),
                ..
            } => self.add_ident(pools, *name),
            StatementKind::DefineParameter { param_type, .. } => match param_type {
                ParameterType::Variable { name, .. }
                | ParameterType::Handle { name, .. }
                | ParameterType::Buffer { name, .. } => self.add_ident(pools, *name),
            },
            StatementKind::DefineTempTable(def) => {
                self.add_ident(pools, def.name);
                for field in &def.fields {
                    self.add_ident(pools, field.name);
                }
                for index in &def.indexes {
                    self.add_ident(pools, index.name);
                }
            }
            StatementKind::DefineDataset(def) => self.add_ident(pools, def.name),
            StatementKind::Property(def) => self.add_ident(pools, def.name),
            StatementKind::Update { fields, .. }
            | StatementKind::Set { fields, .. }
            | StatementKind::Form { fields, .. }
            | StatementKind::PromptFor { fields, .. }
            | StatementKind::Message { fields, .. } => {
                for field in fields {
                    self.add_ident(pools, field.name);
                }
            }
            StatementKind::Label { name, .. } => self.add(name),
            _ => {}
        }
    }

    /// The names that the tokens show: the word after the object kind of each
    /// `DEFINE` (`DEFINE [modifiers] object [BUFFER | TABLE | ... | FOR] name`),
    /// and a word before `AS` or `LIKE`.
    fn collect_tokens(&mut self, source: &str, toks: &[Token]) {
        let sig: Vec<&Token> = toks
            .iter()
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
            .collect();
        for (p, tok) in sig.iter().enumerate() {
            // `name AS type` and `name LIKE field` declare `name`, also in a
            // statement the parser skipped (`UPDATE name AS CHARACTER`).
            if is_word(source, tok)
                && sig
                    .get(p + 1)
                    .is_some_and(|n| matches!(n.kind, Kind::KwAs | Kind::Like))
            {
                self.add(tok.slice(source));
            }
            if tok.kind != Kind::Define {
                continue;
            }
            let mut rest = sig[p + 1..].iter().take(8);
            // The object kind comes after the modifiers. A macro reference in its
            // place (`DEF{&x} var b`) makes the next word a keyword, not a name.
            let object = rest.find(|t| !is_modifier(t.kind));
            if object.is_none_or(|t| !is_word(source, t)) {
                continue;
            }
            let name = rest.find(|t| !is_object_word(t.kind));
            if let Some(name) = name.filter(|t| is_word(source, t)) {
                self.add(name.slice(source));
            }
        }
    }
}

/// The statements that a statement holds, for the walk of the tree. A function's
/// parameters are statements of its body that `block_children` leaves out.
fn children<'a>(pools: &'a AstPools, kind: &'a StatementKind, work: &mut Vec<&'a Statement>) {
    match kind {
        StatementKind::Function { body, .. } | StatementKind::VariableDeclarationList(body) => {
            work.extend(pools.stmt_iter(*body));
        }
        _ => {
            if let Some(children) = block_children(pools, kind) {
                work.extend(children);
            }
        }
    }
}

fn is_word(source: &str, tok: &Token) -> bool {
    tok.slice(source)
        .chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}

pub(crate) fn is_modifier(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::New
            | Kind::Shared
            | Kind::Global
            | Kind::Private
            | Kind::Public
            | Kind::Protected
            | Kind::KwStatic
            | Kind::Abstract
            | Kind::Override
            | Kind::Final
            | Kind::Input
            | Kind::Output
            | Kind::InputOutput
            | Kind::Serializable
            | Kind::NonSerializable
    )
}

/// A word between the object kind and the declared name (`DEFINE PARAMETER
/// BUFFER b FOR t`, `DEFINE INPUT PARAMETER TABLE FOR t`).
fn is_object_word(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Buffer
            | Kind::Table
            | Kind::TableHandle
            | Kind::Dataset
            | Kind::DatasetHandle
            | Kind::KwFor
    )
}

#[cfg(test)]
mod tests {
    use oxabl_lexer::tokenize;

    use super::*;

    fn declared(source: &str) -> Declared {
        let tokens = tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        Declared::new(source, &tokens, &program)
    }

    #[test]
    fn each_kind_of_declaration_gives_its_name() {
        let source = "\
def var v1 as char no-undo.
def input param p1 as int no-undo.
def temp-table tt1 field f1 as char index i1 f1.
def buffer b1 for tt1.
def stream s1.
def frame fr1 v1 with 1 down.
procedure pr1:
  def var inner1 as int no-undo.
end.
function fn1 returns int (input a1 as int):
  return 1.
end.
";
        let names = declared(source);
        for word in [
            "v1", "p1", "tt1", "f1", "i1", "b1", "s1", "fr1", "pr1", "inner1", "fn1", "a1",
        ] {
            assert!(names.contains(word), "{word}");
            assert!(names.contains(&word.to_uppercase()), "{word}");
        }
        for word in ["def", "var", "char", "tt", "v"] {
            assert!(!names.contains(word), "{word}");
        }
    }

    #[test]
    fn a_name_spelled_like_a_keyword_is_declared() {
        let names = declared(
            "def var procedure as char no-undo.\ndef input param term as int no-undo.\n\
             procedure input:\nend.\n",
        );
        assert!(names.contains("Procedure"));
        assert!(names.contains("term"));
        assert!(names.contains("INPUT"));
        assert!(!names.contains("char"));
    }
}
