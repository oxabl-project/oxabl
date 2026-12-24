//! Database inlay hints for one file, in the file's own bytes.
//!
//! The facts and their selection are the strict database rules' own
//! ([`oxabl_lint::hints`]); this module places them in the shown file and
//! words them. A hint whose place is not in the shown file's own text is
//! left out, and a block hint is shown only when both of its ends are in
//! that file. The index kind needs no rule; each other kind shows only where
//! its rule is on.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_ast::Span;
use oxabl_effects::IndexReason;
use oxabl_lint::hints::DatabaseHint;
pub use oxabl_lint::hints::HintKinds;
use oxabl_semantic::SourceContext;
use oxabl_workspace::is_include_fragment;

use crate::transactions::{self, TransactionView, ViewPlace};
use crate::{ExpandedUnit, Expansion, LintPipeline};

/// What one analysis of a file is asked for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FactsWanted {
    pub kinds: HintKinds,
    /// Whether to build the transaction view.
    pub view: bool,
}

impl FactsWanted {
    fn hints(kinds: HintKinds) -> FactsWanted {
        FactsWanted { kinds, view: false }
    }
}

/// The kind of a hint, which a client can turn off on its own.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum InlayKind {
    Lock,
    Index,
    Scope,
    Transaction,
    /// The name of the parameter an argument fills.
    Parameter,
}

/// One hint, at a byte offset of the root file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InlayHint {
    pub at: u32,
    pub kind: InlayKind,
    pub label: String,
    pub tooltip: String,
    /// The hint follows the text before `at`; else it precedes the text at
    /// `at`.
    pub after: bool,
}

/// A hint before its place is final: where the finding that selects it sits,
/// and its order among hints at the same offset.
struct Placed<'c> {
    hint: InlayHint,
    /// The code and span of the finding behind the hint, in the shown file's
    /// own bytes.
    finding: Option<(&'c str, Span)>,
    /// 0 for a start hint, 1 for a hint after a name, 2 for an end hint.
    group: u8,
    /// The block pair it belongs to; end hints at one offset sort in reverse,
    /// so that the pairs nest.
    pair: usize,
}

impl LintPipeline<'_> {
    /// Whether this file shows database hints: diagnostics are on in
    /// `[workspace.features]`. The index kind needs no rule; each other kind
    /// shows only where its rule is on (see
    /// [`database_hints`](Self::database_hints)).
    pub fn database_hints_enabled(&self) -> bool {
        self.config().features.diagnostics
    }

    fn hint_severities(&self) -> oxabl_common::LintSeverityMap {
        self.file()
            .map(|p| self.config().lint_severities.for_path(p))
            .unwrap_or_else(|| self.config().lint_severities.clone())
    }

    /// The database hints of `kinds` for this handle's file, whose text is
    /// `source`, in source order. Empty when the expansion failed. The caller
    /// checks [`database_hints_enabled`](Self::database_hints_enabled).
    ///
    /// An include file read alone (fragment mode) gives no hint whose finding
    /// depends on the includer (a `{...}` or an `&IF` in its statement), as
    /// the rules lower those findings; each other hint says that an includer
    /// can change it.
    ///
    /// **Unguarded** (KTD6), like [`collect`](Self::collect).
    pub fn database_hints(
        &self,
        source: &str,
        expansion: &Expansion,
        kinds: HintKinds,
    ) -> Vec<InlayHint> {
        let wanted = FactsWanted::hints(kinds);
        self.database_facts(source, expansion, None, wanted).0
    }

    /// [`database_hints`](Self::database_hints) over the tokens and the tree
    /// of `unit`, the unit of `expansion`, which is not lexed or parsed again.
    ///
    /// **Unguarded** (KTD6), like [`collect`](Self::collect).
    pub fn database_hints_of(
        &self,
        source: &str,
        expansion: &Expansion,
        unit: &ExpandedUnit,
        kinds: HintKinds,
    ) -> Vec<InlayHint> {
        let wanted = FactsWanted::hints(kinds);
        self.database_facts(source, expansion, Some(unit), wanted).0
    }

    /// The database hints and, when `wanted` asks for it, the transaction
    /// view, from one analysis of this handle's file.
    ///
    /// **Unguarded** (KTD6), like [`collect`](Self::collect).
    pub fn database_facts(
        &self,
        source: &str,
        expansion: &Expansion,
        unit: Option<&ExpandedUnit>,
        wanted: FactsWanted,
    ) -> (Vec<InlayHint>, TransactionView) {
        let Some(expanded) = expansion.expanded() else {
            return (Vec::new(), transactions::not_preprocessed(wanted.view));
        };
        if let Some(unit) = unit {
            assert!(
                unit.expanded().text == expanded.text,
                "the unit is not the unit of the expansion"
            );
        }
        let fragment = self.file().is_some_and(is_include_fragment);
        let note = fragment.then_some(
            " Read from this include alone: a file that includes it can change this, for \
             example with a temp-table of the same name. Select an include context to read it \
             in a root file.",
        );
        let site = |span| expanded.resolve_include_site(span);
        let places = transactions::Places {
            own: &|span| expanded.resolve_root_span(span),
            elsewhere: &|span| include_place(expanded, span),
            site: Some(&site),
        };
        let (placed, view) = self.place_hints((expanded, unit), wanted, note, places);
        let placed = if fragment && !placed.is_empty() {
            let dependence = oxabl_lint::fragment::IncludeDependence::scan(source);
            let probe = crate::lint::ExpansionProbe::new(source, expansion, self.file_system());
            placed
                .into_iter()
                .filter(|p| {
                    // A finding that cannot be placed in the file cannot be
                    // checked, so its hint is left out.
                    p.finding.is_some_and(|(code, span)| {
                        dependence.dependence(code, span, &probe).is_none()
                    })
                })
                .collect()
        } else {
            placed
        };
        (order(placed), view)
    }

    /// The database hints of `kinds` that this handle's file, a root, gives
    /// for the include `include` it expands, in the include's own bytes. The
    /// analysis is the root's, as for the diagnostics of a selected include
    /// context. Empty when the root expands the include other than once:
    /// two expansions may disagree, and one place cannot hold both answers.
    ///
    /// **Unguarded** (KTD6), like [`collect`](Self::collect).
    pub fn database_hints_in_include(
        &self,
        expansion: &Expansion,
        include: &Path,
        kinds: HintKinds,
    ) -> Vec<InlayHint> {
        let wanted = FactsWanted::hints(kinds);
        self.database_facts_in_include(expansion, include, wanted).0
    }

    /// [`database_hints_in_include`](Self::database_hints_in_include) with
    /// the transaction view of the include when `wanted` asks for it.
    ///
    /// **Unguarded** (KTD6), like [`collect`](Self::collect).
    pub fn database_facts_in_include(
        &self,
        expansion: &Expansion,
        include: &Path,
        wanted: FactsWanted,
    ) -> (Vec<InlayHint>, TransactionView) {
        let view = wanted.view;
        let Some(expanded) = expansion.expanded() else {
            return (Vec::new(), transactions::not_preprocessed(view));
        };
        let include = same_file_key(include);
        let expansions = expanded
            .include_expansions()
            .iter()
            .filter(|e| same_file_key(e.path) == include)
            .count();
        if expansions != 1 {
            let why = "the selected root does not include this file exactly once";
            return (Vec::new(), transactions::unavailable(view, why));
        }
        let root = self
            .file()
            .and_then(|p| p.file_name())
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_default();
        let note = format!(" Read in `{root}`, the selected include context.");
        let places = transactions::Places {
            own: &|span| {
                let (path, span, _) = expanded.resolve_include_span(span)?;
                (same_file_key(path) == include).then_some(span)
            },
            elsewhere: &|span| include_place(expanded, span),
            site: None,
        };
        let (placed, mut view) = self.place_hints((expanded, None), wanted, Some(&note), places);
        view.incomplete = view.incomplete.or_else(|| {
            Some(format!(
                "the blocks of `{root}` around this include are not shown"
            ))
        });
        (order(placed), view)
    }

    /// The hints of `kinds` placed by `places.own`, which maps an expanded span
    /// to the shown file's bytes. The index kind needs no rule; each other kind
    /// is computed only where its rule is on. `unit`, when given, holds the
    /// tokens and the tree of `expanded`.
    fn place_hints(
        &self,
        (expanded, unit): (&oxabl_analyze::ExpandedFile, Option<&ExpandedUnit>),
        wanted: FactsWanted,
        note: Option<&str>,
        places: transactions::Places<'_>,
    ) -> (Vec<Placed<'static>>, TransactionView) {
        let FactsWanted {
            kinds,
            view: view_wanted,
        } = wanted;
        let registry = oxabl_lint::Registry::builtin_shared();
        let severities = self.hint_severities();
        let on = |code: &str| {
            registry
                .rules()
                .any(|r| r.meta().code == code && registry.severity_for(r, &severities).is_some())
        };
        let (tx001, tx002) = (on(oxabl_lint::TX001), on(oxabl_lint::TX002));
        // A kind follows its rule: a project that turns the rule off does not
        // hold its fact (LK001 off may mean `-NL`, which oxabl does not read).
        let kinds = HintKinds {
            locks: kinds.locks && on(oxabl_lint::LK001),
            index: kinds.index,
            scope: kinds.scope && on(oxabl_lint::TX005),
            transactions: kinds.transactions && (tx001 || tx002),
        };
        let source_context = if self.file().is_some_and(is_include_fragment) {
            SourceContext::IncludeFragment
        } else {
            SourceContext::CompilationUnit
        };
        let parsed;
        let (tokens, program) = match unit {
            Some(unit) => (unit.tokens(), unit.program()),
            None => {
                let tokens = oxabl_lexer::tokenize(&expanded.text);
                let program = oxabl_parser::Parser::new(&tokens, &expanded.text)
                    .without_comments()
                    .parse_program();
                parsed = (tokens, program);
                (parsed.0.as_slice(), &parsed.1)
            }
        };
        // The lint run reports nothing else of a unit that reaches encrypted
        // source, so the view names no block of it.
        let encrypted = expanded
            .preprocessor_diagnostics()
            .iter()
            .any(|d| d.code.0 == oxabl_workspace::ENCRYPTED_CODE);
        // The run's index, as the lint run reads it: a class whose base class
        // it cannot read gets no hint a rule would not make.
        let (facts, answered) = self.with_run_index(|index| {
            let input = transactions::Input {
                expanded,
                tokens,
                program,
                config: self.config(),
                source_context,
                index,
            };
            transactions::analyse(&input, kinds, (view_wanted && !encrypted).then_some(places))
        });
        let view = if encrypted {
            let why = "the file reaches encrypted source, which is not read";
            transactions::unavailable(view_wanted, why)
        } else {
            answered
        };
        let text = expanded.text.as_str();
        let start = |span: Span| {
            (places.own)(Span {
                start: span.start,
                end: span.start.saturating_add(1).min(span.end),
            })
            .map(|s| s.start)
        };
        let end = |span: Span| {
            (places.own)(Span {
                start: span.end.saturating_sub(1).max(span.start),
                end: span.end,
            })
            .map(|s| s.end)
        };
        let note = note.unwrap_or("");
        let mut placed = Vec::new();
        let point = |at, kind, label, tooltip: String, finding| Placed {
            hint: InlayHint {
                at,
                kind,
                label,
                tooltip: format!("{tooltip}{note}"),
                after: true,
            },
            finding,
            group: 1,
            pair: 0,
        };
        for (pair, fact) in facts.into_iter().enumerate() {
            let mut block = |from: u32, to: u32, kind, what: &str, tooltip: String, finding| {
                let tooltip = format!("{tooltip}{note}");
                placed.push(Placed {
                    hint: InlayHint {
                        at: from,
                        kind,
                        label: format!("{what} starts"),
                        tooltip: tooltip.clone(),
                        after: false,
                    },
                    finding,
                    group: 0,
                    pair,
                });
                placed.push(Placed {
                    hint: InlayHint {
                        at: to,
                        kind,
                        label: format!("{what} ends"),
                        tooltip,
                        after: true,
                    },
                    finding,
                    group: 2,
                    pair,
                });
            };
            match fact {
                DatabaseHint::Lock { at, mode } => {
                    let Some(to) = end(at) else { continue };
                    let finding = (places.own)(at).map(|s| (oxabl_lint::LK001, s));
                    let mode = mode.as_str().to_ascii_uppercase();
                    placed.push(point(
                        to,
                        InlayKind::Lock,
                        mode.clone(),
                        format!(
                            "This read names no lock, so it takes {mode}, the default \
                             (default-lock, LK001). oxabl does not read the `-NL` startup \
                             option, which changes the default."
                        ),
                        finding,
                    ));
                }
                DatabaseHint::Index {
                    at,
                    name,
                    reason,
                    whole,
                    scan_reported,
                    negation_reported,
                } => {
                    let Some(to) = end(at) else { continue };
                    let code = if scan_reported {
                        oxabl_lint::DB002
                    } else if negation_reported {
                        oxabl_lint::DB017
                    } else {
                        oxabl_lint::DB001
                    };
                    let finding = (places.own)(at).map(|s| (code, s));
                    let mut tooltip = format!(
                        "oxabl expects the compiler to use the index `{name}` for this search: {}.",
                        reason_text(reason)
                    );
                    if whole {
                        tooltip.push_str(
                            " No condition brackets the index, so the search reads all of it \
                             (WHOLE-INDEX).",
                        );
                    }
                    tooltip.push_str(if scan_reported {
                        " whole-index-scan (DB002) reports this when `strict.access` is on."
                    } else if negation_reported {
                        " not-on-indexed-logical (DB017) reports this when `strict.access` is on."
                    } else {
                        " No lint rule reports this choice; it is an estimate."
                    });
                    let label = if whole {
                        format!("index {name}, WHOLE-INDEX")
                    } else {
                        format!("index {name}")
                    };
                    placed.push(point(to, InlayKind::Index, label, tooltip, finding));
                }
                DatabaseHint::Scope {
                    buffer,
                    block: span,
                    described,
                    raised_by,
                    widened,
                } => {
                    let (Some(from), Some(to)) = (start(span), end(span)) else {
                        continue;
                    };
                    let finding = (places.own)(raised_by).map(|s| (oxabl_lint::TX005, s));
                    block(
                        from,
                        to,
                        InlayKind::Scope,
                        &format!("{buffer} scope"),
                        format!(
                            "A reference to `{}` outside {widened} raises the scope of \
                             `{buffer}` to {described}: the buffer keeps its last record, and \
                             any lock on it, until {described} ends (scope-widened, TX005).",
                            quote(text, raised_by),
                        ),
                        finding,
                    );
                }
                DatabaseHint::Transaction {
                    block: span,
                    described,
                    update,
                    procedure,
                } => {
                    if (procedure && !tx002) || (!procedure && !tx001) {
                        continue;
                    }
                    let (Some(from), Some(to)) = (start(span), end(span)) else {
                        continue;
                    };
                    let code = if procedure {
                        oxabl_lint::TX002
                    } else {
                        oxabl_lint::TX001
                    };
                    let finding = (places.own)(update).map(|s| (code, s));
                    let tooltip = if procedure {
                        format!(
                            "The main block is a transaction block because of `{}` \
                             (procedure-wide-transaction, TX002): a transaction starts with \
                             the procedure unless one is already active, and lasts until it \
                             returns.",
                            quote(text, update)
                        )
                    } else {
                        format!(
                            "{} is a transaction block only because of `{}` \
                             (implicit-transaction, TX001): a transaction starts here unless \
                             one is already active; then the block is a subtransaction.",
                            capitalize(&described),
                            quote(text, update)
                        )
                    };
                    block(
                        from,
                        to,
                        InlayKind::Transaction,
                        "transaction",
                        tooltip,
                        finding,
                    );
                }
            }
        }
        (placed, view)
    }
}

/// Where the include file that wrote `span` of the expansion has it.
fn include_place(expanded: &oxabl_analyze::ExpandedFile, span: Span) -> Option<ViewPlace> {
    let (path, at, _) = expanded.resolve_include_span(span)?;
    let (file, _) = expanded.resolve_offset(span.start)?;
    Some(ViewPlace {
        path: path.to_path_buf(),
        span: at,
        text: Arc::clone(expanded.source_text(file)?),
    })
}

/// The hints in source order. At one offset, start hints come first in
/// pair order, then the hints after a name, then end hints in reverse pair
/// order, so that two block pairs at the same place nest.
fn order(mut placed: Vec<Placed<'static>>) -> Vec<InlayHint> {
    placed.sort_by_key(|p| {
        let rank = if p.group == 2 {
            usize::MAX - p.pair
        } else {
            p.pair
        };
        (p.hint.at, p.group, rank)
    });
    placed.into_iter().map(|p| p.hint).collect()
}

/// A path compared as a file: canonical when it exists, else absolute.
fn same_file_key(path: &Path) -> PathBuf {
    oxabl_common::canonical_path(path).unwrap_or_else(|_| {
        oxabl_index::search::normalize_lexically(
            &std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf()),
        )
    })
}

fn reason_text(reason: IndexReason) -> &'static str {
    match reason {
        IndexReason::UseIndex => "`USE-INDEX` names it",
        IndexReason::Contains => "a `CONTAINS` on a field of this word index",
        IndexReason::KeyValue => "a search by a constant uses the primary index",
        IndexReason::UniqueEquality => "every component of this unique index has an equality match",
        IndexReason::Equality => "it has the most equality matches on leading components",
        IndexReason::Range => "a range match on its first component",
        IndexReason::Sort => "no condition matches an index; it has the most `BY` fields in order",
        IndexReason::Primary => "no condition matches an index, so the primary index",
    }
}

fn capitalize(s: &str) -> String {
    let mut chars = s.chars();
    match chars.next() {
        Some(c) => c.to_uppercase().chain(chars).collect(),
        None => String::new(),
    }
}

/// The text of `span` on one line, shortened.
fn quote(text: &str, span: Span) -> String {
    let raw = text
        .get(span.start as usize..span.end as usize)
        .unwrap_or("");
    let line: String = raw.split_whitespace().collect::<Vec<_>>().join(" ");
    if line.chars().count() > 60 {
        let mut short: String = line.chars().take(57).collect();
        short.push_str("...");
        short
    } else {
        line
    }
}
