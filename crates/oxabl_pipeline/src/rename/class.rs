//! What one unit says about the rename of a class or an interface: the names of
//! the constructors, the unqualified names that the class writes for itself and
//! that nothing resolves, and every other word that spells the name and that no
//! search binds. See `docs/design/rename.md`, "Classes and interfaces".

use std::path::{Path, PathBuf};

use oxabl_common::VirtualSpan;
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::ImportContext;

use crate::{Navigation, Occurrence, OutlineKind, Referent, UnitReferences};

/// The class or interface that a rename is about. The name of the referent is
/// its last part, which is what the rename changes.
#[derive(Debug, Clone)]
pub struct ClassSubject {
    /// The name with its package, as the header writes it.
    pub qualified: String,
    /// The `.cls` file that declares it.
    pub file: PathBuf,
    pub kind: OutlineKind,
}

fn is_name(token: &Token, text: &str) -> bool {
    token.kind != Kind::StringLiteral
        && text
            .get(token.start as usize..token.end as usize)
            .and_then(|slice| slice.chars().next())
            .is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// The last token of the dotted name that starts at `first`.
fn dotted_end(tokens: &[Token], first: usize, text: &str) -> usize {
    let mut end = first;
    while let (Some(period), Some(word)) = (tokens.get(end + 1), tokens.get(end + 2))
        && period.kind == Kind::Period
        && period.start == tokens[end].end
        && word.start == period.end
        && is_name(word, text)
    {
        end += 2;
    }
    end
}

/// The place of the token before `at`, past the modifiers of a member.
fn before_modifiers(tokens: &[Token], at: usize, text: &str) -> Option<usize> {
    let mut before = at.checked_sub(1)?;
    loop {
        let token = &tokens[before];
        let modifier = matches!(
            token.kind,
            Kind::Public
                | Kind::Private
                | Kind::Protected
                | Kind::KwStatic
                | Kind::Abstract
                | Kind::Override
                | Kind::Final
                | Kind::PackagePrivate
                | Kind::PackageProtected
        );
        if !modifier
            && !text
                .get(token.start as usize..token.end as usize)
                .is_some_and(|word| word.eq_ignore_ascii_case("PACKAGE-PRIVATE"))
        {
            return Some(before);
        }
        before = before.checked_sub(1)?;
    }
}

/// Whether the name at `at` is that of a constructor or a destructor.
fn names_constructor(tokens: &[Token], at: usize, text: &str) -> bool {
    before_modifiers(tokens, at, text)
        .is_some_and(|before| matches!(tokens[before].kind, Kind::Constructor | Kind::Destructor))
}

/// Whether the parenthesis that holds the comma at `comma` is one of `CAST` or
/// `TYPE-OF`.
fn second_of_a_type_call(tokens: &[Token], comma: usize) -> bool {
    let mut depth = 0u32;
    for at in (0..comma).rev() {
        match tokens[at].kind {
            Kind::RightParen => depth += 1,
            Kind::LeftParen if depth == 0 => {
                return at
                    .checked_sub(1)
                    .is_some_and(|call| matches!(tokens[call].kind, Kind::Cast | Kind::TypeOf));
            }
            Kind::LeftParen => depth -= 1,
            _ => {}
        }
    }
    false
}

/// Whether the name from `first` to `last` stands where only a type can.
fn type_position(tokens: &[Token], first: usize, last: usize, text: &str) -> bool {
    if tokens
        .get(last + 1)
        .is_some_and(|next| next.kind == Kind::Colon && next.start == tokens[last].end)
    {
        // A static use. After a colon it is a member of what is before it.
        return first
            .checked_sub(1)
            .is_none_or(|before| tokens[before].kind != Kind::Colon);
    }
    let Some(before) = first.checked_sub(1) else {
        return false;
    };
    match tokens[before].kind {
        Kind::KwAs
        | Kind::Class
        | Kind::New
        | Kind::Inherits
        | Kind::Implements
        | Kind::Returns => true,
        Kind::Comma => second_of_a_type_call(tokens, before),
        // The return type of a method: a name of the method follows.
        _ => {
            before_modifiers(tokens, first, text)
                .is_some_and(|method| tokens[method].kind == Kind::Method)
                && tokens.get(last + 1).is_some_and(|next| is_name(next, text))
        }
    }
}

impl Navigation<'_, '_> {
    /// The class of `file` when byte `offset` of it is on the name of a
    /// constructor or a destructor, which names the class.
    pub(super) fn constructed_class(&self, file: &Path, offset: u32) -> Option<Referent> {
        let text = self.run.file_system().read(file).ok()?;
        let tokens: Vec<Token> = oxabl_lexer::tokenize(&text)
            .into_iter()
            .filter(|token| !matches!(token.kind, Kind::Comment | Kind::Eof))
            .collect();
        let at = tokens.iter().position(|token| {
            token.start <= offset && offset <= token.end && is_name(token, &text)
        })?;
        if !names_constructor(&tokens, at, &text) {
            return None;
        }
        self.referent_at(file, self.class_span(file)?.start)
    }

    /// Add to `found` the places of the class that find references does not
    /// list, and give the reasons of the words that it cannot bind.
    pub(super) fn class_places(
        &self,
        class: &ClassSubject,
        name: &str,
        found: &mut UnitReferences,
    ) -> Vec<String> {
        let parsed = self.parsed();
        let text: &str = &self.expanded.text;
        let tokens: Vec<Token> = parsed
            .tokens
            .iter()
            .filter(|token| !matches!(token.kind, Kind::Comment | Kind::Eof))
            .copied()
            .collect();
        let own = self.root_path().is_some_and(|root| root == class.file);
        let mut reasons = Vec::new();
        let mut added = Vec::new();
        let mut first = 0;
        while first < tokens.len() {
            if !is_name(&tokens[first], text) {
                first += 1;
                continue;
            }
            let last = dotted_end(&tokens, first, text);
            let at = first;
            first = last + 1;
            let Some(written) = text.get(tokens[at].start as usize..tokens[last].end as usize)
            else {
                continue;
            };
            if !written.eq_ignore_ascii_case(name)
                && !written.eq_ignore_ascii_case(&class.qualified)
            {
                continue;
            }
            let span = VirtualSpan::new(tokens[last].start, tokens[last].end);
            if self.bound(found, span) {
                continue;
            }
            let constructor = names_constructor(&tokens, at, text);
            // The constructor of another class of the name is that file's own.
            if constructor && !own {
                continue;
            }
            let Some(place) = self.place_or_site(span) else {
                reasons.push(format!(
                    "`{written}` is written by a preprocessor name, at a place that oxabl cannot \
                     name"
                ));
                continue;
            };
            if own && (constructor || type_position(&tokens, at, last, text)) {
                added.push(Occurrence {
                    place,
                    declaration: constructor,
                    abbreviated: false,
                    write: false,
                    uncertain: false,
                    expanded: span,
                });
                continue;
            }
            let line = self.line_of(&place);
            reasons.push(format!(
                "{}:{line} writes `{written}` where oxabl binds it to nothing: it can name the \
                 class, and the rename would not change it",
                place.path.display()
            ));
        }
        found.occurrences.extend(added);
        reasons
    }

    /// Whether the word at `span` is a use that `found` lists, or belongs to
    /// another declaration.
    fn bound(&self, found: &UnitReferences, span: VirtualSpan) -> bool {
        let overlaps = |other: VirtualSpan| other.start < span.end && span.start < other.end;
        if found.occurrences.iter().any(|o| overlaps(o.expanded)) {
            return true;
        }
        let symbols = &self.model.semantic.symbols;
        if symbols.iter().any(|(_, symbol)| overlaps(symbol.name_span)) {
            return true;
        }
        let Some(place) = self.place_or_site(span) else {
            return false;
        };
        found.elsewhere.iter().any(|other| {
            other.place.path == place.path
                && other
                    .place
                    .span
                    .zip(place.span)
                    .is_some_and(|(a, b)| a.start < b.end && b.start < a.end)
        })
    }

    fn line_of(&self, place: &crate::Target) -> usize {
        let start = place.span.map_or(0, |span| span.start as usize);
        self.run
            .file_system()
            .read(&place.path)
            .ok()
            .and_then(|text| text.get(..start).map(|head| head.matches('\n').count() + 1))
            .unwrap_or(1)
    }

    /// Why a use that is written unqualified could name another type after the
    /// rename to `new_name`.
    pub(super) fn another_type(
        &self,
        class: &ClassSubject,
        new_name: &str,
        found: &UnitReferences,
    ) -> Option<String> {
        let text: &str = &self.expanded.text;
        let unqualified = found.occurrences.iter().any(|occurrence| {
            let before = text.get(..occurrence.expanded.start as usize);
            !occurrence.declaration
                && !before.is_some_and(|before| before.ends_with('.'))
                && self
                    .text(occurrence.expanded)
                    .is_some_and(|written| !written.contains('.'))
        });
        if !unqualified {
            return None;
        }
        let renamed = match class.qualified.rsplit_once('.') {
            Some((package, _)) => format!("{package}.{new_name}"),
            None => new_name.to_string(),
        };
        let parsed = self.parsed();
        let imports =
            ImportContext::from_statements(parsed.program.statements, &parsed.program.pools);
        let other = self
            .run
            .with_run_index(|index| imports.reaches_other_type(new_name, &renamed, index));
        let unit = self.root_path().unwrap_or_default();
        other.then(|| {
            format!(
                "{} writes the class unqualified, and `{new_name}` there can be another type \
                 that a `USING` of it or the name alone reaches",
                unit.display()
            )
        })
    }
}
