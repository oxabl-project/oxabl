//! The type names that a text writes: the places where a class name goes, and
//! the words before `:` that can be a class.
//!
//! A wildcard `USING` can supply a class that the class listing does not show
//! (r-code, a library, an undocumented class). The listing therefore cannot say
//! that a wildcard is unused. The organize action reads these names to see
//! whether every one resolves without the wildcard. Each rule reads more than
//! it must: a word that is no type only keeps a wildcard.

use std::collections::{HashMap, HashSet};

use oxabl_common::SYSTEM_HANDLES;
use oxabl_lexer::{Kind, Token, tokenize};

use super::scopes::{Scope, Scopes};

/// What a text writes.
#[derive(Debug, Default)]
pub(super) struct Types {
    /// The names in a type position, in lower case: after `AS`, `RETURNS`, `NEW`,
    /// `INHERITS`, `IMPLEMENTS`, in `CAST` and `TYPE-OF`, a method's return
    /// type, a `VAR` type, and generic arguments.
    pub written: HashSet<String>,
    /// The names before `:` or `::` that are not a member, in lower case, each
    /// with the scope of its use.
    pub receivers: HashSet<(String, Scope)>,
    /// The names that a declaration gives, in lower case, each with the scope
    /// where the declaration is visible.
    pub declared: HashMap<String, Vec<Scope>>,
    /// The class, interface or enum that the text declares, as written.
    pub own: Option<String>,
}

fn is_word_char(c: char) -> bool {
    c.is_alphanumeric() || matches!(c, '_' | '-' | '$' | '#' | '%')
}

fn starts_name(c: char) -> bool {
    c.is_alphabetic() || c == '_'
}

/// Keywords that follow `AS` and are not a class.
fn is_data_keyword(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Integer
            | Kind::Int64
            | Kind::Decimal
            | Kind::Character
            | Kind::Logical
            | Kind::Date
            | Kind::Datetime
            | Kind::DatetimeTz
            | Kind::Handle
            | Kind::Rowid
            | Kind::Recid
            | Kind::Raw
            | Kind::Memptr
            | Kind::Longchar
            | Kind::Clob
            | Kind::Blob
            | Kind::ComHandle
            | Kind::Class
            | Kind::Buffer
            | Kind::TempTable
            | Kind::Table
            | Kind::TableHandle
            | Kind::Dataset
            | Kind::DatasetHandle
            | Kind::Void
            | Kind::Extent
            | Kind::Primary
            | Kind::Unique
            | Kind::Shared
            | Kind::Global
            | Kind::Value
            | Kind::NoUndo
            | Kind::Public
            | Kind::Private
            | Kind::Protected
            | Kind::KwStatic
            | Kind::KwIn
            | Kind::KwFor
            | Kind::Like
            | Kind::With
    )
}

/// Keywords that start a statement that gives a name to the word after it.
fn declares_next(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Parameter
            | Kind::Buffer
            | Kind::Stream
            | Kind::Query
            | Kind::TempTable
            | Kind::Dataset
            | Kind::Frame
            | Kind::Browse
            | Kind::Button
            | Kind::Menu
            | Kind::SubMenu
            | Kind::MenuItem
            | Kind::Rectangle
            | Kind::Image
            | Kind::Property
            | Kind::WorkTable
            | Kind::DataSource
            | Kind::FillIn
            | Kind::ToggleBox
            | Kind::RadioSet
            | Kind::ComboBox
            | Kind::Editor
            | Kind::SelectionList
            | Kind::Slider
            | Kind::Event
    )
}

fn is_modifier(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Public
            | Kind::Private
            | Kind::Protected
            | Kind::KwStatic
            | Kind::Abstract
            | Kind::Final
            | Kind::Override
            | Kind::New
            | Kind::Shared
            | Kind::Global
    )
}

struct Reader<'a> {
    text: &'a str,
    tokens: &'a [Token],
    /// The indexes of the tokens that are not comments.
    sig: Vec<usize>,
    scopes: &'a Scopes,
    out: Types,
}

/// The type names of the `tokens` of `text` that start where `reads` says.
pub(super) fn collect(
    text: &str,
    tokens: &[Token],
    scopes: &Scopes,
    reads: impl Fn(usize) -> bool,
) -> Types {
    let sig = (0..tokens.len())
        .filter(|&i| !matches!(tokens[i].kind, Kind::Comment | Kind::Eof))
        .collect();
    let mut reader = Reader {
        text,
        tokens,
        sig,
        scopes,
        out: Types::default(),
    };
    for p in 0..reader.sig.len() {
        if reads(reader.token(p).start as usize) {
            reader.at(p);
        }
    }
    reader.out
}

impl Reader<'_> {
    fn token(&self, p: usize) -> Token {
        self.tokens[self.sig[p]]
    }

    fn kind(&self, p: usize) -> Option<Kind> {
        self.sig.get(p).map(|&i| self.tokens[i].kind)
    }

    fn at(&mut self, p: usize) {
        self.declaration(p);
        match self.token(p).kind {
            Kind::KwAs | Kind::Returns | Kind::New => {
                self.type_after(p + 1, true);
            }
            Kind::Inherits | Kind::Implements => self.type_list(p + 1),
            Kind::Cast | Kind::TypeOf => self.second_argument(p),
            Kind::Method => self.method_type(p),
            Kind::Variable => self.variable(p),
            Kind::Class | Kind::Interface | Kind::KwEnum => self.own_type(p),
            Kind::Colon | Kind::DoubleColon => self.receiver(p),
            _ if self.is_get_class(p) => {
                self.type_after(p + 2, false);
            }
            _ => {}
        }
    }

    /// `GET-CLASS(Name)`: the argument is a type name.
    fn is_get_class(&self, p: usize) -> bool {
        self.token(p)
            .slice(self.text)
            .eq_ignore_ascii_case("get-class")
            && self.kind(p + 1) == Some(Kind::LeftParen)
    }

    /// Note that the word at the token `p` is a declared name, visible in the
    /// routine that holds it. A text with no usable tree notes nothing.
    fn declare(&mut self, word: &str, p: usize) {
        if !word.chars().next().is_some_and(starts_name) {
            return;
        }
        if let Some(scope) = self.scopes.declared_at(self.token(p).start as usize) {
            let scopes = self.out.declared.entry(word.to_lowercase()).or_default();
            if !scopes.contains(&scope) {
                scopes.push(scope);
            }
        }
    }

    /// Note the names that the word at `p` declares: the word before `AS` or
    /// `LIKE`, and the word after a keyword that introduces an object.
    fn declaration(&mut self, p: usize) {
        let kind = self.token(p).kind;
        // A temp-table field is no variable: a record may be out of scope where
        // the class is meant.
        let field = p > 0 && self.kind(p - 1) == Some(Kind::Field);
        if matches!(self.kind(p + 1), Some(Kind::KwAs | Kind::Like)) && !field {
            let word = self.token(p).slice(self.text);
            self.declare(word, p);
        }
        if declares_next(kind) && p + 1 < self.sig.len() {
            let word = self.token(p + 1).slice(self.text);
            self.declare(word, p + 1);
        }
    }

    /// The dotted name that starts at the token `p`, with the index of the token
    /// after it. A generic argument list that follows it is read too.
    fn name_at(&mut self, p: usize) -> Option<(String, usize)> {
        if p >= self.sig.len() {
            return None;
        }
        let start = self.token(p).start as usize;
        let rest = &self.text[start..];
        if !rest.chars().next().is_some_and(starts_name) {
            return None;
        }
        let mut end = 0;
        let mut chars = rest.char_indices().peekable();
        while let Some((at, c)) = chars.next() {
            let joins = c == '.' && chars.peek().is_some_and(|&(_, n)| starts_name(n));
            if !(is_word_char(c) || joins) {
                break;
            }
            end = at + c.len_utf8();
        }
        let name = rest[..end].to_string();
        let mut stop = start + end;
        if self.text[stop..].starts_with('<') {
            stop = self.generic_arguments(stop);
        }
        let next = (p..self.sig.len())
            .find(|&q| self.token(q).start as usize >= stop)
            .unwrap_or(self.sig.len());
        Some((name, next))
    }

    /// Note the names inside the `<...>` that starts at `open`, and give the end
    /// of the list.
    fn generic_arguments(&mut self, open: usize) -> usize {
        let mut depth = 0u32;
        let mut end = self.text.len();
        for (at, c) in self.text[open..].char_indices() {
            match c {
                '<' => depth += 1,
                '>' => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        end = open + at + 1;
                        break;
                    }
                }
                _ => {}
            }
        }
        let inner = self.text[open + 1..end.saturating_sub(1).max(open + 1)].to_string();
        for word in inner
            .split(|c: char| !(is_word_char(c) || c == '.'))
            .filter(|w| w.chars().next().is_some_and(starts_name))
        {
            self.add_written(word);
        }
        end
    }

    fn add_written(&mut self, name: &str) {
        if self.is_class_name(name) {
            self.out.written.insert(name.to_lowercase());
        }
    }

    /// Whether `name` can be a class: not a data type or a word of a definition.
    fn is_class_name(&self, name: &str) -> bool {
        if name.contains('.') {
            return true;
        }
        match tokenize(name).first().map(|t| t.kind) {
            Some(Kind::Identifier) => true,
            Some(kind) => !is_data_keyword(kind),
            None => false,
        }
    }

    /// The type name that starts at `p`, after an optional `CLASS`. Gives the
    /// index of the token after it.
    fn type_after(&mut self, mut p: usize, skip_class: bool) -> Option<usize> {
        if skip_class && self.kind(p) == Some(Kind::Class) {
            p += 1;
        }
        let (name, next) = self.name_at(p)?;
        self.add_written(&name);
        Some(next)
    }

    /// `INHERITS a.B` and `IMPLEMENTS a.B, a.C`.
    fn type_list(&mut self, p: usize) {
        let mut at = p;
        while let Some(next) = self.type_after(at, false) {
            if self.kind(next) != Some(Kind::Comma) {
                break;
            }
            at = next + 1;
        }
    }

    /// The second argument of `CAST(x, Type)` and `TYPE-OF(x, Type)`.
    fn second_argument(&mut self, p: usize) {
        let mut depth = 0u32;
        for q in p + 1..self.sig.len() {
            match self.kind(q) {
                Some(Kind::LeftParen) => depth += 1,
                Some(Kind::RightParen) => match depth.checked_sub(1) {
                    Some(0) | None => return,
                    Some(rest) => depth = rest,
                },
                Some(Kind::Comma) if depth == 1 => {
                    self.type_after(q + 1, false);
                    return;
                }
                _ => {}
            }
        }
    }

    /// The return type in `METHOD PUBLIC Type Name(`.
    fn method_type(&mut self, p: usize) {
        let mut runs = Vec::new();
        let mut q = p + 1;
        while let Some(kind) = self.kind(q) {
            if kind == Kind::LeftParen {
                break;
            }
            if is_modifier(kind) || self.is_member_modifier(q) {
                q += 1;
                continue;
            }
            let Some((name, next)) = self.name_at(q) else {
                break;
            };
            runs.push(name);
            q = next;
        }
        if let [first, _, ..] = runs.as_slice() {
            let first = first.clone();
            self.add_written(&first);
        }
    }

    fn is_member_modifier(&self, p: usize) -> bool {
        let word = self.token(p).slice(self.text);
        ["package-private", "package-protected"]
            .iter()
            .any(|m| word.eq_ignore_ascii_case(m))
    }

    /// `DEFINE VARIABLE x`, or the `VAR Type x` statement.
    fn variable(&mut self, p: usize) {
        let mut before = p;
        while before > 0 && self.kind(before - 1).is_some_and(is_modifier) {
            before -= 1;
        }
        if before > 0 && self.kind(before - 1) == Some(Kind::Define) {
            return;
        }
        let mut at = p + 1;
        while self.kind(at).is_some_and(is_modifier) {
            at += 1;
        }
        if let Some(next) = self.type_after(at, false)
            && let Some((name, _)) = self.name_at(next)
        {
            self.declare(&name, next);
        }
    }

    /// `CLASS a.B`, not `AS CLASS a.B`.
    fn own_type(&mut self, p: usize) {
        let after_as = p > 0 && matches!(self.kind(p - 1), Some(Kind::KwAs | Kind::Returns));
        if after_as || self.out.own.is_some() {
            return;
        }
        self.out.own = self.name_at(p + 1).map(|(name, _)| name);
    }

    /// The name before `:member` or `::member`, when it is not a member itself.
    fn receiver(&mut self, p: usize) {
        let colon = self.token(p);
        let at = colon.start as usize;
        if !self.text[colon.end as usize..]
            .chars()
            .next()
            .is_some_and(starts_name)
        {
            return;
        }
        let before = &self.text[..at];
        let from = before
            .char_indices()
            .rev()
            .find(|&(_, c)| !(is_word_char(c) || c == '.'))
            .map_or(0, |(i, c)| i + c.len_utf8());
        let name = before[from..].trim_start_matches('.');
        if !name.chars().next().is_some_and(starts_name) || before[..from].ends_with(':') {
            return;
        }
        if name.contains('.') || self.receiver_is_class_like(name) {
            let scope = self.scopes.used_at(at);
            self.out.receivers.insert((name.to_lowercase(), scope));
        }
    }

    /// A word that is a keyword can be a class only when it is written as one,
    /// and a system handle is none.
    fn receiver_is_class_like(&self, name: &str) -> bool {
        if tokenize(name).first().map(|t| t.kind) == Some(Kind::Identifier) {
            return true;
        }
        let mut chars = name.chars();
        let class_case =
            chars.next().is_some_and(char::is_uppercase) && chars.any(char::is_lowercase);
        class_case
            && !name.contains('-')
            && !SYSTEM_HANDLES.iter().any(|h| h.eq_ignore_ascii_case(name))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read(text: &str) -> Types {
        let tokens = tokenize(text);
        let program = oxabl_parser::Parser::new(&tokens, text).parse_program();
        collect(text, &tokens, &Scopes::of_program(&program), |_| true)
    }

    fn sorted(set: HashSet<String>) -> Vec<String> {
        let mut names: Vec<String> = set.into_iter().collect();
        names.sort();
        names
    }

    fn names(set: HashSet<(String, Scope)>) -> Vec<String> {
        sorted(set.into_iter().map(|(name, _)| name).collect())
    }

    #[test]
    fn type_positions_are_read() {
        let text = "DEFINE VARIABLE a AS Foo NO-UNDO.\nDEFINE VARIABLE b AS CLASS x.Bar.\n\
                    o = NEW Baz().\nx = CAST(y, Qux).\nIF TYPE-OF(y, a.Quux) THEN.\n\
                    METHOD PUBLIC Ret Go(): END.\nVAR Vtype v.\n\
                    CLASS k.Own INHERITS Base IMPLEMENTS I1, p.I2:\n";
        let types = read(text);
        assert_eq!(
            sorted(types.written),
            [
                "a.quux", "base", "baz", "foo", "i1", "p.i2", "qux", "ret", "vtype", "x.bar"
            ]
        );
        assert_eq!(types.own.as_deref(), Some("k.Own"));
    }

    #[test]
    fn data_types_and_generic_arguments() {
        let none: [&str; 0] = [];
        assert_eq!(
            sorted(read("DEFINE VARIABLE a AS INTEGER EXTENT 3.\n").written),
            none
        );
        assert_eq!(
            sorted(read("DEFINE VARIABLE l AS List<CHARACTER, a.B>.\n").written),
            ["a.b", "list"]
        );
    }

    #[test]
    fn receivers_skip_members_labels_and_calls() {
        let text = "x = Foo:Bar(). y = p.Cls:Baz. z = a:b:c. lbl: DO: END. w = f():g. s = SESSION:Instance.\n";
        assert_eq!(names(read(text).receivers), ["a", "foo", "p.cls"]);
    }

    #[test]
    fn the_argument_of_get_class_is_a_type_name() {
        assert_eq!(sorted(read("c = GET-CLASS(Third).\n").written), ["third"]);
        assert_eq!(
            sorted(read("c = get-class (a.Third).\n").written),
            ["a.third"]
        );
    }

    #[test]
    fn a_declaration_is_visible_in_its_routine_only() {
        let text = "DEFINE VARIABLE g AS HANDLE.\nPROCEDURE p:\n  DEFINE VARIABLE l AS HANDLE.\n  l:X = 1. g:X = 1.\nEND.\ng:X = 2. l:X = 2.\n";
        let types = read(text);
        let scope_of = |name: &str| {
            let found = &types.declared[name];
            assert_eq!(found.len(), 1, "{name}");
            found[0]
        };
        let routine = (
            text.find("PROCEDURE").unwrap(),
            text.find("END.").unwrap() + 4,
        );
        assert_eq!(scope_of("l"), routine);
        assert_eq!(scope_of("g"), (0, usize::MAX));
        let uses = |name: &str| {
            let mut found: Vec<Scope> = types
                .receivers
                .iter()
                .filter(|(n, _)| n == name)
                .map(|&(_, s)| s)
                .collect();
            found.sort();
            found
        };
        assert_eq!(uses("l"), [(0, usize::MAX), routine]);
    }

    #[test]
    fn a_temp_table_field_is_no_declared_name() {
        let text = "DEFINE TEMP-TABLE tt FIELD Logger AS CHARACTER.\n";
        assert_eq!(sorted(read(text).declared.into_keys().collect()), ["tt"]);
    }

    #[test]
    fn declared_names_are_noted() {
        let text = "DEFINE VARIABLE h AS HANDLE.\nDEFINE BUFFER b FOR t.\nDEFINE INPUT PARAMETER p AS INT.\nVAR Foo v.\n";
        assert_eq!(
            sorted(read(text).declared.into_keys().collect()),
            ["b", "h", "p", "v"]
        );
    }
}
