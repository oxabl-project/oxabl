//! The default label of a variable or a field. One that has no `LABEL` and no
//! `COLUMN-LABEL` takes its name as its label, so a rename changes what a
//! person sees wherever a widget or a frame shows it. The compiler records the
//! label as a string of the name, which is how a compile showed it.

use std::path::Path;
use std::sync::Arc;

use oxabl_common::VirtualSpan;
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::NamespaceId;

use crate::references::file_name;
use crate::{Gap, Navigation, Occurrence, OutlineKind, RenameSubject, Target};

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
        let mine = Mine {
            declared: &declared,
            used: occurrences
                .iter()
                .map(|occurrence| occurrence.expanded.start)
                .collect(),
            tables: if field {
                self.tables_of(declared[0])
            } else {
                Vec::new()
            },
        };
        let Some(place) = self.first_showing(old, &mine) else {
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
        let root = self.root_path().unwrap_or_default();
        vec![Gap::in_unit(
            format!(
                "its default label `{old}` shows in {}{line}: a name with no LABEL is its own \
                 label, so the rename changes what a person sees",
                file_name(&place.path)
            ),
            root,
        )]
    }

    /// The place of the first identifier that is the name, not a declaration
    /// and shown by its statement. A place that the search found counts. So
    /// does any other identifier spelled like the name that no other
    /// declaration binds: a statement that the model does not read shows the
    /// label too. For a field, the name of its table or of a buffer of it
    /// shows all its fields (`DISPLAY tt`).
    fn first_showing(&self, name: &str, mine: &Mine) -> Option<Target> {
        let tokens = self.parsed().tokens;
        let (_, token) = tokens.iter().enumerate().find(|(at, token)| {
            if token.kind != Kind::Identifier || mine.declared.contains(&token.start) {
                return false;
            }
            let word = self.word_of(token);
            let spelled = word
                .rsplit('.')
                .next()
                .is_some_and(|last| last.eq_ignore_ascii_case(name));
            let mine_here = mine.used.contains(&token.start)
                || (spelled && !self.bound_elsewhere(token.start, name, mine.declared));
            // `tt` alone is every field; `tt.f` is one.
            let qualifier = tokens.get(*at + 1).is_some_and(|next| {
                next.kind == Kind::Period && next.start == token.end && !self.ends_statement(next)
            });
            let whole_table = !qualifier
                && mine
                    .tables
                    .iter()
                    .any(|table| table.eq_ignore_ascii_case(word));
            (mine_here || whole_table) && self.shows_label(*at)
        })?;
        self.place_or_site(VirtualSpan {
            start: token.start,
            end: token.end,
        })
    }

    /// Whether another declaration than the one at `declared` binds `name`
    /// where `offset` of the expanded text is.
    fn bound_elsewhere(&self, offset: u32, name: &str, declared: &[u32]) -> bool {
        let tree = &self.model.semantic.scope_tree;
        let symbols = &self.model.semantic.symbols;
        let scope = tree.innermost_at(offset);
        NamespaceId::ALL.into_iter().any(|namespace| {
            tree.resolve_name(scope, namespace, name)
                .is_some_and(|id| !declared.contains(&symbols.get(id).name_span.start))
        })
    }

    /// The name of the temp-table that has the field declared at expanded
    /// offset `start`, the temp-tables that are `LIKE` it (at any depth: a
    /// field with no label gives its default label to the same field of a
    /// `LIKE` table), and the buffers `DEFINE BUFFER b FOR` any of them.
    fn tables_of(&self, start: u32) -> Vec<String> {
        let tokens = self.parsed().tokens;
        let at = tokens.partition_point(|t| t.start < start);
        let Some(table) = tokens[..at.min(tokens.len())]
            .iter()
            .rposition(|token| token.kind == Kind::TempTable)
            .and_then(|found| tokens.get(found + 1))
        else {
            return Vec::new();
        };
        let mut names = vec![self.word_of(table).to_string()];
        // The compiler needs a table before a `LIKE` or a buffer of it, so one
        // pass in source order finds every depth.
        for (at, token) in tokens.iter().enumerate() {
            let found = match token.kind {
                Kind::TempTable => tokens
                    .get(at + 1)
                    .filter(|_| self.is_like_one_of(at + 1, &names)),
                Kind::Define => self.buffer_of_one_of(at, &names),
                _ => None,
            };
            if let Some(name) = found.map(|name| self.word_of(name))
                && !contains_name(&names, name)
            {
                names.push(name.to_string());
            }
        }
        names
    }

    /// The name token of `DEFINE BUFFER name FOR table` at token `at` when
    /// `table` is one of `names`.
    fn buffer_of_one_of(&self, at: usize, names: &[String]) -> Option<&Token> {
        let tokens = self.parsed().tokens;
        let [define, buffer, name, for_, target] = tokens.get(at..at + 5)? else {
            return None;
        };
        (define.kind == Kind::Define
            && buffer.kind == Kind::Buffer
            && for_.kind == Kind::KwFor
            && contains_name(names, self.word_of(target)))
        .then_some(name)
    }

    /// Whether the statement that has the name at token `at` has a `LIKE` of
    /// one of `names` (a table, not a field of one).
    fn is_like_one_of(&self, at: usize, names: &[String]) -> bool {
        let tokens = self.parsed().tokens;
        let mut next = at + 1;
        while let Some(token) = tokens.get(next) {
            if self.ends_statement(token) || token.kind == Kind::Eof {
                return false;
            }
            if token.kind == Kind::Like
                && tokens
                    .get(next + 1)
                    .is_some_and(|target| contains_name(names, self.word_of(target)))
            {
                return true;
            }
            next += 1;
        }
        false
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
    /// or has its label read. A statement with `NO-LABELS` shows no label.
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
        // The statement starts after the last period or block colon before
        // the name, and ends at the next one.
        let start = (0..at)
            .rev()
            .find(|&back| self.ends_statement(&tokens[back]))
            .map_or(0, |back| back + 1);
        let end = (at..tokens.len())
            .find(|&next| self.ends_statement(&tokens[next]) || tokens[next].kind == Kind::Eof)
            .unwrap_or(tokens.len());
        if tokens[start..end].iter().any(|t| t.kind == Kind::NoLabels) {
            return false;
        }
        (start..at).any(|back| {
            let token = &tokens[back];
            let after_boundary =
                back == start || matches!(tokens[back - 1].kind, Kind::Then | Kind::KwElse);
            match token.kind {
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
            }
        })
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

/// The places that are the name being renamed, as the scan of the label sees
/// them.
struct Mine<'a> {
    /// The start, in the expanded text, of each declaration of the name.
    declared: &'a [u32],
    /// The start of each place that the search found.
    used: Vec<u32>,
    /// For a field: its table and the buffers of that table.
    tables: Vec<String>,
}

/// Whether `names` holds `word`, in any case.
fn contains_name(names: &[String], word: &str) -> bool {
    names.iter().any(|name| name.eq_ignore_ascii_case(word))
}
