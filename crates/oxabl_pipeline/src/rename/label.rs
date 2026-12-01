//! The default label of a variable or a field. One that has no `LABEL` and no
//! `COLUMN-LABEL` takes its name as its label, so a rename changes what a
//! person sees wherever a widget or a frame shows it. The compiler records the
//! label as a string of the name, which is how a compile showed it.

use std::path::Path;
use std::sync::Arc;

use oxabl_common::VirtualSpan;
use oxabl_lexer::{Kind, Token};

use crate::references::file_name;
use crate::{Gap, Navigation, Occurrence, OutlineKind, RenameSubject, Target};

/// How far back from a name the scan looks for the statement that holds it.
const LOOK_BACK: usize = 400;

impl Navigation<'_, '_> {
    /// The gap for a variable or a field with a default label that a statement
    /// of this unit shows: `DISPLAY`, `UPDATE`, `SET`, `PROMPT-FOR`, `ENABLE`,
    /// `INSERT`, a frame, a form, a browse, or a read of `:LABEL` or
    /// `:COLUMN-LABEL`. `source` is the text of the unit, and `read` the text
    /// of an include.
    pub fn rename_label_gaps(
        &self,
        subject: &RenameSubject,
        occurrences: &[Occurrence],
        source: &str,
        read: &dyn Fn(&Path) -> Option<Arc<str>>,
    ) -> Vec<Gap> {
        let named = matches!(
            subject.kind,
            OutlineKind::Variable | OutlineKind::Parameter | OutlineKind::Field
        );
        let tokens = self.parsed().tokens;
        let declared: Vec<u32> = occurrences
            .iter()
            .filter(|occurrence| occurrence.declaration)
            .map(|occurrence| occurrence.expanded.start)
            .collect();
        let field = subject.kind == OutlineKind::Field;
        let own_label = declared.iter().any(|start| {
            let at = tokens.partition_point(|t| t.start < *start);
            self.has_own_label(at, field)
        });
        if !named || declared.is_empty() || own_label {
            return Vec::new();
        }
        let old = &subject.referent.name;
        let Some(place) = self.first_showing(old, &declared) else {
            return Vec::new();
        };
        let text = if Some(&place.path) == self.root_path().as_ref() {
            Some(Arc::from(source))
        } else {
            read(&place.path)
        };
        let line = place
            .span
            .zip(text)
            .map(|(span, text)| {
                let before = text.get(..span.start as usize).unwrap_or("");
                format!(":{}", before.matches('\n').count() + 1)
            })
            .unwrap_or_default();
        vec![Gap::of_referent(format!(
            "its default label `{old}` shows in {}{line}: a name with no LABEL is its own label, \
             so the rename changes what a person sees",
            file_name(&place.path)
        ))]
    }

    /// The place of the first identifier that is the name, not a declaration
    /// and shown by its statement. Every identifier counts, not only a
    /// resolved site: a statement that the model does not read shows the label
    /// too.
    fn first_showing(&self, name: &str, declared: &[u32]) -> Option<Target> {
        let tokens = self.parsed().tokens;
        let (_, token) = tokens.iter().enumerate().find(|(at, token)| {
            token.kind == Kind::Identifier
                && !declared.contains(&token.start)
                && self
                    .word_of(token)
                    .rsplit('.')
                    .next()
                    .is_some_and(|last| last.eq_ignore_ascii_case(name))
                && self.shows_label(*at)
        })?;
        self.place_or_site(VirtualSpan {
            start: token.start,
            end: token.end,
        })
    }

    /// Whether the declaration whose name is token `at` gives a label of its
    /// own, or copies one (`LIKE`). A field's clause ends at the next `FIELD`
    /// or `INDEX`; any other declaration ends at its period.
    fn has_own_label(&self, at: usize, field: bool) -> bool {
        let tokens = self.parsed().tokens;
        for token in &tokens[at + 1..] {
            let ends = (field && matches!(token.kind, Kind::Field | Kind::Index))
                || self.ends_statement(token);
            if ends || token.kind == Kind::Eof {
                return false;
            }
            if matches!(token.kind, Kind::Label | Kind::ColumnLabel | Kind::Like) {
                return true;
            }
        }
        false
    }

    /// Whether the name at token `at` is shown by the statement that holds it,
    /// or has its label read.
    fn shows_label(&self, at: usize) -> bool {
        let tokens = self.parsed().tokens;
        let word = |token: &Token| {
            self.expanded
                .text
                .get(token.start as usize..token.end as usize)
                .unwrap_or("")
        };
        let reads_label = tokens.get(at + 1).is_some_and(|t| t.kind == Kind::Colon)
            && tokens.get(at + 2).is_some_and(|t| {
                word(t).eq_ignore_ascii_case("label")
                    || word(t).eq_ignore_ascii_case("column-label")
            });
        if reads_label {
            return true;
        }
        let first = at.saturating_sub(LOOK_BACK);
        for back in (first..at).rev() {
            let token = &tokens[back];
            if self.ends_statement(token) {
                return false;
            }
            let after_boundary = back == 0
                || self.ends_statement(&tokens[back - 1])
                || matches!(tokens[back - 1].kind, Kind::Then | Kind::KwElse);
            let shows = match token.kind {
                Kind::Display
                | Kind::Update
                | Kind::PromptFor
                | Kind::Enable
                | Kind::Form
                | Kind::Insert => true,
                // `RUN p PERSISTENT SET h` is no `SET` statement.
                Kind::Set => after_boundary,
                Kind::Define => tokens
                    .get(back + 1)
                    .is_some_and(|next| matches!(next.kind, Kind::Frame | Kind::Browse)),
                _ => false,
            };
            if shows {
                return true;
            }
        }
        false
    }

    /// Whether `token` ends a statement or a block header: a period or a colon
    /// that a space or the end of the text follows. A period inside a name
    /// (`table.field`) and a colon before an attribute (`h:LABEL`) do not.
    fn ends_statement(&self, token: &Token) -> bool {
        matches!(token.kind, Kind::Period | Kind::Colon)
            && self
                .expanded
                .text
                .as_bytes()
                .get(token.end as usize)
                .is_none_or(u8::is_ascii_whitespace)
    }
}
