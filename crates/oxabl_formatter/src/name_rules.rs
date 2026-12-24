//! Words a keyword pass must leave alone because the compiler reads them as
//! text it does not case-fold or expand: a file name, a class name, a member.
//!
//! The rules read tokens only, so the formatter's keyword pass and the keyword
//! fixes share them through [`keywords::name_uses`](crate::keywords::name_uses).
//! Each rule fails closed: a word it is unsure about stays as written.
//!
//! - **A path.** An unquoted file name (`RUN src/init.p`, `INPUT FROM
//!   data/input.txt`, `OUTPUT TO report\out.txt`) is lexed as several words. A run
//!   of tokens with no whitespace between them that holds a `/` or a `\` is one
//!   operand, and none of its words is a keyword, unless the run holds an operator
//!   or a parenthesis and no file-taking keyword comes before it (`a/int(a)` is a
//!   division). So is a run that holds a `.` between two word characters, when it
//!   follows a word that takes a file name (`RUN`, `COMPILE`, `INPUT FROM`,
//!   `OUTPUT TO`, `THROUGH`, `FILE`, `OS-COPY` and the other `OS-` file
//!   statements; a named stream may sit between `INPUT` and `FROM`), and so is the
//!   first word there when it has no period (`INPUT FROM init.`), unless it is a
//!   keyword in the place of a file (`TERMINAL`, `VALUE`, ...). `OS-COPY`,
//!   `OS-RENAME` and `OS-APPEND` take a second file name. `b.Class` is a field,
//!   not a file. The compiler finds a file by its spelling, and on UNIX the lookup
//!   is case-sensitive.
//! - **A class.** The operand of `NEW`, the type of `CAST` and `TYPE-OF`, and the
//!   word before a `:` that a member follows (a static access, `Format:Instance`).
//!   A class is found by its file name, so `NEW LOG()` and `NEW Log()` are
//!   different programs, and `AS VARIABLE` is not `AS Variable`.
//! - **A type after `AS`, `RETURNS` or `VAR`, or in a method header.** A word
//!   that is not a built-in data type is a class. An abbreviation of a built-in data type that
//!   is written in the case of a class (`Log`, `Int`) is a class too when the file
//!   has, or may have, a `USING`: a statement, or an include reference that can
//!   bring one. `int`, `INT`, `integer`, `INTEGER` and `Integer` stay keywords. A
//!   class of the same package needs no `USING`, and no token shows that one
//!   exists, so a class named like a built-in type, in a file with no `USING`, is
//!   a limit. A system handle in the case of a class (`Session`) is a class in
//!   the same files.
//! - **Other class places.** The argument of `GET-CLASS`, the arguments of a
//!   generic type (`List<Map>`), the name of a constructor or destructor, and a
//!   parameter with a type and no name in a `FUNCTION` header (`(INPUT Map)`).
//! - **Command text.** The words after `UNIX`, `DOS` and `OS-COMMAND` (after their
//!   `SILENT`, `NO-WAIT` and `NO-CONSOLE` options), and the program and arguments
//!   after `THROUGH` up to its first option, go to the shell as written. A
//!   `VALUE(...)` argument is an expression and is not command text.
//!
//! A member after a `:` is not a name, but neither its case nor its expansion is
//! the keyword pass's to change (`o:Init()` is not `o:INITIAL()`, and
//! `JsonObject:Add` is not `:ADD`), so [`member_words`] flags it.

use oxabl_common::SYSTEM_HANDLES;
use oxabl_lexer::{Kind, Token};

use crate::keyword_spelling::canonical_keyword;

/// By token: whether a word is part of a file name or names a class or member.
pub(crate) fn operand_names(source: &str, toks: &[Token], sig: &[usize]) -> Vec<bool> {
    let mut names = vec![false; toks.len()];
    path_operands(source, toks, &mut names);
    let rules = Rules {
        source,
        toks,
        sig,
        may_use: may_have_using(toks, sig),
        var_heads: Some(var_statements(source, toks)).filter(|heads| heads.contains(&true)),
    };
    for p in 0..sig.len() {
        if is_word(source, &toks[sig[p]]) && rules.is_class(p) {
            names[sig[p]] = true;
        }
    }
    cast_types(toks, sig, &mut names);
    if toks.iter().any(|t| t.kind == Kind::LessThan) {
        rules.generic_arguments(&mut names);
    }
    if toks.iter().any(|t| t.kind == Kind::Function) {
        rules.unnamed_parameters(&mut names);
    }
    command_words(source, toks, sig, &mut names);
    names
}

/// The words after `THROUGH` that end the command: the options of the phrase.
/// Most of them lex as identifiers, so the text decides.
const THROUGH_OPTIONS: [&str; 7] = [
    "echo",
    "no-echo",
    "map",
    "no-map",
    "convert",
    "no-convert",
    "unbuffered",
];

/// Marks every word of the command text of `UNIX`, `DOS` and `OS-COMMAND`, and of
/// the program and arguments after `THROUGH`. The shell reads these as written,
/// so no pass may respell them. A `VALUE(...)` argument is an expression and
/// keeps the normal rules. The command ends at the period that ends the
/// statement, and a `THROUGH` command at the first option of the phrase.
fn command_words(source: &str, toks: &[Token], sig: &[usize], names: &mut [bool]) {
    let rules = Rules {
        source,
        toks,
        sig,
        may_use: false,
        var_heads: None,
    };
    let text = |p: usize| toks[sig[p]].slice(source);
    for p in 0..sig.len() {
        let kind = toks[sig[p]].kind;
        match kind {
            Kind::Unix | Kind::Dos | Kind::OsCommand => {
                // A field or a member of that name is no statement.
                let member = p > 0
                    && matches!(
                        toks[sig[p - 1]].kind,
                        Kind::Period | Kind::Colon | Kind::DoubleColon
                    )
                    && toks[sig[p - 1]].end == toks[sig[p]].start;
                let assigned = sig
                    .get(p + 1)
                    .is_some_and(|&n| toks[n].kind == Kind::Equals);
                if member || assigned {
                    continue;
                }
                let mut start = p + 1;
                while start < sig.len() {
                    let option = text(start).eq_ignore_ascii_case("silent")
                        || (kind == Kind::OsCommand
                            && (toks[sig[start]].kind == Kind::NoWait
                                || text(start).eq_ignore_ascii_case("no-console")));
                    if !option {
                        break;
                    }
                    start += 1;
                }
                mark_command(&rules, start, false, names);
            }
            Kind::Through | Kind::Thru => mark_command(&rules, p + 1, true, names),
            _ => {}
        }
    }
}

/// Marks the words from `sig[start]` to the end of the command.
fn mark_command(rules: &Rules, start: usize, stop_at_option: bool, names: &mut [bool]) {
    let Rules {
        source, toks, sig, ..
    } = *rules;
    let mut p = start;
    while p < sig.len() {
        let i = sig[p];
        let tok = &toks[i];
        // The lexer reads `&1` of `2>&1` as a comment to the end of the line,
        // and the period of the statement can be its last character.
        let before = p.checked_sub(1).map_or(0, |q| sig[q] + 1);
        if toks[before..i].iter().any(|c| {
            let text = c.slice(source);
            c.kind == Kind::Comment && text.starts_with('&') && text.ends_with('.')
        }) {
            return;
        }
        // A period that touches the next token is part of a name (`a.txt`).
        let ends = tok.kind == Kind::Period
            && toks
                .get(i + 1)
                .is_none_or(|n| n.start != tok.end || n.kind == Kind::Comment);
        let option = stop_at_option
            && THROUGH_OPTIONS
                .iter()
                .any(|o| tok.slice(source).eq_ignore_ascii_case(o));
        if ends || option {
            return;
        }
        if tok.kind == Kind::Value
            && sig
                .get(p + 1)
                .is_some_and(|&n| toks[n].kind == Kind::LeftParen)
        {
            // Skip the expression to its closing parenthesis.
            let mut depth = 0u32;
            p += 1;
            while p < sig.len() {
                match toks[sig[p]].kind {
                    Kind::LeftParen => depth += 1,
                    Kind::RightParen => {
                        depth -= 1;
                        if depth == 0 {
                            break;
                        }
                    }
                    _ => {}
                }
                p += 1;
            }
        } else if is_word(source, tok) {
            names[i] = true;
        }
        p += 1;
    }
}

fn is_word(source: &str, tok: &Token) -> bool {
    tok.slice(source)
        .chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// Marks the words of each run of touching tokens that reads as a file name.
fn path_operands(source: &str, toks: &[Token], names: &mut [bool]) {
    let word_edge = |c: Option<char>| c.is_some_and(|c| c.is_alphanumeric() || c == '_');
    let mut start = 0;
    // The first token of the run before the current one.
    let mut previous = None;
    while start < toks.len() {
        let mut end = start + 1;
        while end < toks.len() && toks[end - 1].end == toks[end].start {
            end += 1;
        }
        let run = &toks[start..end];
        let first = takes_file_name(toks, start);
        // A slash in an expression (`a/int(a)`) divides: a run that holds an
        // operator or a parenthesis is a path only after a file-taking keyword.
        let separated = run
            .iter()
            .any(|t| t.kind == Kind::Slash || t.slice(source).contains('\\'))
            && (first || !run.iter().any(|t| is_expression_token(t.kind)));
        let dotted = || {
            run.iter().enumerate().any(|(k, t)| {
                t.kind == Kind::Period
                    && k > 0
                    && k + 1 < run.len()
                    && word_edge(run[k - 1].slice(source).chars().next_back())
                    && word_edge(run[k + 1].slice(source).chars().next())
            })
        };
        // `OS-COPY from to`: the second operand is a file name too.
        let second =
            previous.is_some_and(|p| takes_two_file_names(toks, p) && takes_file_name(toks, p));
        if separated || ((first || second) && dotted()) {
            for (k, t) in run.iter().enumerate() {
                names[start + k] = is_word(source, t);
            }
        } else if (first || second) && is_word(source, &run[0]) && !is_file_source(run[0].kind) {
            // A bare word (`INPUT FROM init.`): its first token, not the period
            // that ends the statement.
            names[start] = true;
        }
        previous = Some(start);
        start = end;
    }
}

fn is_expression_token(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::LeftParen | Kind::RightParen | Kind::Star | Kind::Plus | Kind::Minus | Kind::Equals
    )
}

/// The words that follow a file-taking keyword and are keywords, not file names:
/// `INPUT FROM TERMINAL`, `OUTPUT TO VALUE(x)`, `OUTPUT TO PRINTER`.
fn is_file_source(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Value | Kind::Terminal | Kind::Printer | Kind::OsDir | Kind::Clipboard | Kind::Null
    )
}

/// Whether the tokens before `at` end with a word that a file name follows.
fn takes_file_name(toks: &[Token], at: usize) -> bool {
    let mut before = toks[..at]
        .iter()
        .rev()
        .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
        .map(|t| t.kind);
    match before.next() {
        Some(
            Kind::Run
            | Kind::Compile
            | Kind::Through
            | Kind::Thru
            | Kind::File
            | Kind::OsAppend
            | Kind::OsCopy
            | Kind::OsCreateDir
            | Kind::OsDelete
            | Kind::OsRename,
        ) => true,
        Some(Kind::From) => stream_direction(before) == Some(Kind::Input),
        Some(Kind::To) => stream_direction(before) == Some(Kind::Output),
        _ => false,
    }
}

/// `INPUT` or `OUTPUT` before a `FROM` or `TO`, with an optional `STREAM name`
/// between: the kinds that come before, nearest first.
fn stream_direction(mut before: impl Iterator<Item = Kind>) -> Option<Kind> {
    match before.next() {
        Some(Kind::Stream) => None,
        Some(kind @ (Kind::Input | Kind::Output)) => Some(kind),
        // `INPUT STREAM s FROM`: the word is the stream, and `STREAM` precedes it.
        Some(_) if before.next() == Some(Kind::Stream) => before.next(),
        _ => None,
    }
}

/// Whether the file-taking keyword before the run at `at` has two file operands.
fn takes_two_file_names(toks: &[Token], at: usize) -> bool {
    toks[..at]
        .iter()
        .rev()
        .find(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
        .is_some_and(|t| matches!(t.kind, Kind::OsAppend | Kind::OsCopy | Kind::OsRename))
}

/// Whether the file has a `USING` statement or an include reference.
fn may_have_using(toks: &[Token], sig: &[usize]) -> bool {
    sig.iter().enumerate().any(|(p, &i)| match toks[i].kind {
        Kind::IncludeReference | Kind::IncludeArgReference => true,
        Kind::Using => p == 0 || toks[sig[p - 1]].kind == Kind::Period,
        _ => false,
    })
}

struct Rules<'a> {
    source: &'a str,
    toks: &'a [Token],
    sig: &'a [usize],
    may_use: bool,
    /// By token: whether it is the head of a `VAR` statement. `None` for a file with none.
    var_heads: Option<Vec<bool>>,
}

/// The most tokens read for one generic argument list, and for the header of a
/// `FUNCTION` up to its parameters.
const LOOK_AHEAD_TOKENS_MAX: usize = 128;

impl Rules<'_> {
    fn kind(&self, p: usize) -> Kind {
        self.toks[self.sig[p]].kind
    }

    fn touches(&self, p: usize, q: usize) -> bool {
        self.toks[self.sig[p]].end == self.toks[self.sig[q]].start
    }

    fn is_word_at(&self, p: usize) -> bool {
        p < self.sig.len() && is_word(self.source, &self.toks[self.sig[p]])
    }

    fn is_class(&self, p: usize) -> bool {
        self.is_new_operand(p)
            || self.is_static_receiver(p)
            || self.is_type_after_as(p)
            || self.is_get_class_argument(p)
            || self.is_constructor_name(p)
    }

    fn is_get_class_argument(&self, p: usize) -> bool {
        p >= 2
            && self.kind(p - 1) == Kind::LeftParen
            && self.toks[self.sig[p - 2]]
                .slice(self.source)
                .eq_ignore_ascii_case("get-class")
    }

    /// The name before the `(` of a constructor or destructor: its class.
    fn is_constructor_name(&self, p: usize) -> bool {
        if p + 1 >= self.sig.len() || self.kind(p + 1) != Kind::LeftParen {
            return false;
        }
        (0..p)
            .rev()
            .map(|q| self.kind(q))
            .find(|&kind| !crate::declared::is_modifier(kind))
            .is_some_and(|kind| matches!(kind, Kind::Constructor | Kind::Destructor))
    }

    /// Whether the word at `p` is the type of a `VAR` statement.
    fn is_var_type(&self, p: usize) -> bool {
        let Some(var_heads) = &self.var_heads else {
            return false;
        };
        (0..p)
            .rev()
            .find(|&q| !(crate::declared::is_modifier(self.kind(q)) || self.kind(q) == Kind::Class))
            .is_some_and(|q| var_heads[self.sig[q]])
    }

    /// Flags the words between the `<` and `>` of each generic type.
    fn generic_arguments(&self, names: &mut [bool]) {
        for p in 1..self.sig.len() {
            if self.kind(p) != Kind::LessThan || !self.touches(p - 1, p) || !self.is_word_at(p - 1)
            {
                continue;
            }
            if let Some(end) = self.generic_end(p) {
                for q in (p + 1..end).filter(|&q| self.is_word_at(q)) {
                    names[self.sig[q]] = true;
                }
            }
        }
    }

    /// The `>` that closes the `<` at `open`, when only names, `.`, `,` and
    /// nested lists stand between them: a comparison has other tokens there.
    fn generic_end(&self, open: usize) -> Option<usize> {
        let mut depth = 1usize;
        let mut name_next = true;
        let end = self.sig.len().min(open + LOOK_AHEAD_TOKENS_MAX);
        for q in open + 1..end {
            if name_next {
                if !self.is_word_at(q) {
                    return None;
                }
                name_next = false;
                continue;
            }
            match self.kind(q) {
                Kind::Comma => name_next = true,
                Kind::LessThan => {
                    depth += 1;
                    name_next = true;
                }
                Kind::Period if self.touches(q - 1, q) => name_next = true,
                Kind::GreaterThan => {
                    depth -= 1;
                    if depth == 0 {
                        return Some(q);
                    }
                }
                _ => return None,
            }
        }
        None
    }

    fn unnamed_parameters(&self, names: &mut [bool]) {
        for p in 0..self.sig.len() {
            if self.kind(p) != Kind::Function {
                continue;
            }
            let end = self.sig.len().min(p + LOOK_AHEAD_TOKENS_MAX);
            let open = (p + 1..end)
                .take_while(|&q| !self.ends_statement(q))
                .find(|&q| self.kind(q) == Kind::LeftParen);
            if let Some(open) = open {
                self.unnamed_parameters_in(open, names);
            }
        }
    }

    /// Flags each parameter of the list at `open` that is a type alone.
    fn unnamed_parameters_in(&self, open: usize, names: &mut [bool]) {
        let mut depth = 0usize;
        for q in open..self.sig.len() {
            match self.kind(q) {
                Kind::LeftParen => depth += 1,
                Kind::RightParen if depth == 1 => return,
                Kind::RightParen => depth -= 1,
                Kind::Function => return,
                _ if self.ends_statement(q) => return,
                kind => {
                    let alone = depth == 1
                        && q + 1 < self.sig.len()
                        && matches!(self.kind(q + 1), Kind::Comma | Kind::RightParen)
                        && matches!(
                            self.kind(q - 1),
                            Kind::LeftParen
                                | Kind::Comma
                                | Kind::Input
                                | Kind::Output
                                | Kind::InputOutput
                        );
                    if alone && self.is_word_at(q) && !is_builtin_type(kind) {
                        names[self.sig[q]] = true;
                    }
                }
            }
        }
    }

    /// Whether `p` is a period that ends a statement, not one inside a name.
    fn ends_statement(&self, p: usize) -> bool {
        self.kind(p) == Kind::Period && (p + 1 >= self.sig.len() || !self.touches(p, p + 1))
    }

    fn is_new_operand(&self, p: usize) -> bool {
        p > 0
            && self.kind(p - 1) == Kind::New
            && !matches!(self.kind(p), Kind::Shared | Kind::Global)
    }

    /// A word after `:` or `::` with no space, unless the word before the colon
    /// opens a block (`DO:message`).
    fn is_member(&self, p: usize) -> bool {
        p >= 2
            && matches!(self.kind(p - 1), Kind::Colon | Kind::DoubleColon)
            && self.touches(p - 1, p)
            && self.touches(p - 2, p - 1)
            && !opens_block(self.kind(p - 2))
    }

    /// The word before a `:` that a member follows, unless it is a system handle
    /// (`SESSION:DATE-FORMAT`) or opens a block.
    fn is_static_receiver(&self, p: usize) -> bool {
        p + 1 < self.sig.len()
            && self.kind(p + 1) == Kind::Colon
            && self.touches(p, p + 1)
            && self.is_word_at(p + 2)
            && self.touches(p + 1, p + 2)
            && !opens_block(self.kind(p))
            && !self.is_system_handle_use(p)
    }

    /// Whether the word at `p` comes after `METHOD` and its modifiers, and a name
    /// and `(` follow it: the return type of a method.
    fn is_method_type(&self, p: usize) -> bool {
        let mut q = p;
        while q > 0 {
            q -= 1;
            match self.kind(q) {
                Kind::Method => {
                    return self.is_word_at(p + 1)
                        && p + 2 < self.sig.len()
                        && self.kind(p + 2) == Kind::LeftParen;
                }
                Kind::Public
                | Kind::Private
                | Kind::Protected
                | Kind::KwStatic
                | Kind::Abstract
                | Kind::Override
                | Kind::Final => {}
                _ => return false,
            }
        }
        false
    }

    /// A system handle (`SESSION:DATE-FORMAT`). A word in the case of a class
    /// (`Session`) in a file that may import one is a class: the case of a handle
    /// does not change the program, and the case of a class does.
    fn is_system_handle_use(&self, p: usize) -> bool {
        let word = self.toks[self.sig[p]].slice(self.source);
        is_system_handle(word) && !(self.may_use && has_class_case(word) && !word.contains('-'))
    }

    /// The word after `AS`, `RETURNS` or `VAR`, or the return type of a method
    /// header (`METHOD PUBLIC Foo Bar()`).
    fn is_type_after_as(&self, p: usize) -> bool {
        if p == 0
            || !(matches!(self.kind(p - 1), Kind::KwAs | Kind::Returns)
                || self.is_method_type(p)
                || self.is_var_type(p))
        {
            return false;
        }
        let tok = &self.toks[self.sig[p]];
        let text = tok.slice(self.source);
        if is_builtin_type(tok.kind) {
            let abbreviation =
                canonical_keyword(tok.kind).is_some_and(|full| !text.eq_ignore_ascii_case(full));
            return self.may_use && abbreviation && has_class_case(text);
        }
        !keeps_keyword_after_as(tok.kind)
    }
}

/// By token: whether the token is `VAR`, the statement of its own (`VAR CHARACTER
/// c.`), and not the abbreviation of `VARIABLE` in `DEFINE VAR`. `VARIABLE` after
/// `VAR` is an error, so a pass must never expand it. `VAR` stays unless only
/// modifiers lie between it and a `DEFINE`: when in doubt it is the statement.
pub(crate) fn var_statements(source: &str, toks: &[Token]) -> Vec<bool> {
    let mut heads = vec![false; toks.len()];
    let mut define_chain = false;
    for (i, t) in toks.iter().enumerate() {
        match t.kind {
            // A macro between the words (`DEF{&x} VAR`) is part of the `DEFINE`.
            Kind::Comment | Kind::Eof | Kind::Preprop => continue,
            Kind::Define => {
                define_chain = true;
                continue;
            }
            k if crate::declared::is_modifier(k) => continue,
            Kind::Variable => {
                heads[i] = !define_chain && t.slice(source).eq_ignore_ascii_case("var");
            }
            _ => {}
        }
        define_chain = false;
    }
    heads
}

/// By token: whether a word follows a `:` or `::` that touches it, so it is a
/// member whose spelling a keyword pass must not change.
pub(crate) fn member_words(source: &str, toks: &[Token]) -> Vec<bool> {
    let sig: Vec<usize> = (0..toks.len())
        .filter(|&i| !matches!(toks[i].kind, Kind::Comment | Kind::Eof))
        .collect();
    let rules = Rules {
        source,
        toks,
        sig: &sig,
        may_use: false,
        var_heads: None,
    };
    let mut members = vec![false; toks.len()];
    for p in 0..sig.len() {
        members[sig[p]] = is_word(source, &toks[sig[p]]) && rules.is_member(p);
    }
    members
}

/// `CAST(x, Type)` and `TYPE-OF(x, Type)`: every word of the second argument.
fn cast_types(toks: &[Token], sig: &[usize], names: &mut [bool]) {
    for (p, &i) in sig.iter().enumerate() {
        if !matches!(toks[i].kind, Kind::Cast | Kind::TypeOf)
            || sig
                .get(p + 1)
                .is_none_or(|&n| toks[n].kind != Kind::LeftParen)
        {
            continue;
        }
        let (mut depth, mut args) = (0u32, 0u32);
        for &j in &sig[p + 1..] {
            match toks[j].kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => {
                    depth -= 1;
                    if depth == 0 {
                        break;
                    }
                }
                Kind::Comma if depth == 1 => args += 1,
                _ if args == 1 => names[j] = true,
                _ => {}
            }
        }
    }
}

fn opens_block(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Do
            | Kind::Repeat
            | Kind::KwElse
            | Kind::Then
            | Kind::Otherwise
            | Kind::Finally
            | Kind::Procedure
    )
}

fn is_system_handle(word: &str) -> bool {
    SYSTEM_HANDLES.iter().any(|h| h.eq_ignore_ascii_case(word))
}

fn is_builtin_type(kind: Kind) -> bool {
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
            | Kind::KwIn
    )
}

/// A keyword that follows `AS` and is not a class: the structural words of a
/// definition (`CLASS`, `TEMP-TABLE`, `HANDLE`, ...) and the extent and index
/// words.
fn keeps_keyword_after_as(kind: Kind) -> bool {
    crate::keywords::is_structural(kind)
        || matches!(
            kind,
            Kind::Void | Kind::Primary | Kind::Unique | Kind::Extent
        )
}

/// Whether `word` is written as a class name: an uppercase letter first and a
/// lowercase letter after it (`Log`), not `log` or `LOG`.
fn has_class_case(word: &str) -> bool {
    let mut chars = word.chars();
    chars.next().is_some_and(char::is_uppercase) && chars.any(char::is_lowercase)
}

#[cfg(test)]
mod tests {
    use oxabl_lexer::tokenize;

    use super::*;

    /// Whether the keyword `word` (the first token spelled so) is a name in `source`.
    fn is_name(source: &str, word: &str) -> bool {
        let tokens = tokenize(source);
        let sig: Vec<usize> = (0..tokens.len())
            .filter(|&i| !matches!(tokens[i].kind, Kind::Comment | Kind::Eof))
            .collect();
        let at = source.find(word).expect("the word is in the source");
        let i = tokens
            .iter()
            .position(|t| t.start as usize == at)
            .expect("a token at the word");
        operand_names(source, &tokens, &sig)[i]
    }

    /// The parser does not read a keyword as a type name, so this rule is only
    /// reachable through the tokens.
    #[test]
    fn a_keyword_after_as_or_returns_is_a_class() {
        assert!(is_name("def var c as Variable no-undo.\n", "Variable"));
        assert!(is_name("def var c as VARIABLE no-undo.\n", "VARIABLE"));
        assert!(is_name("function f returns Format ():\n", "Format"));
        assert!(is_name("catch e as Format:\n", "Format"));
        // The keyword types and the words of a definition stay keywords.
        assert!(!is_name("def var c as char no-undo.\n", "char"));
        assert!(!is_name("def var c as handle no-undo.\n", "handle"));
        assert!(!is_name("def temp-table t as class Foo.\n", "class"));
        assert!(!is_name("function f returns void ():\n", "void"));
    }

    #[test]
    fn a_system_handle_before_a_colon_is_not_a_class() {
        assert!(!is_name("x = session:date-format.\n", "session"));
        assert!(!is_name("x = this-object:Name.\n", "this-object"));
        assert!(is_name("x = Format:Instance.\n", "Format"));
    }

    #[test]
    fn a_block_opener_before_a_colon_is_not_a_receiver() {
        assert!(!is_name("do:message \"x\". end.\n", "do"));
        assert!(!is_name("do:message \"x\". end.\n", "message"));
    }
}
