//! One fixture table, shared by all four cross-client parity legs (R19).
//!
//! # Why this lives in `src/` behind a feature
//!
//! `#[cfg(test)]` is unreachable from another crate, and the parity claim is
//! precisely that four *different crates* agree. So the table has to be a normal
//! module that downstream test targets can `use` — which, ungated, would make
//! test data part of this crate's public API *and* compile it into the
//! `oxabl_wasm` payload, since the umbrella re-exports `oxabl_pipeline`
//! unconditionally so the browser can reach it.
//!
//! The `test-support` feature is therefore **off by default** and enabled only
//! from each downstream leg's `[dev-dependencies]`, the same arrangement
//! `oxabl_schema/test-support` already uses. A plain `cargo build` never
//! compiles this file.
//!
//! This crate's *own* leg ([`crate::parity`]) reaches the table through
//! `#[cfg(test)]` instead, which is why the module is gated on `any(test,
//! feature = "test-support")`. Enabling a feature on this crate for a target
//! under `tests/` would mean a self `path = "."` dev-dependency, and
//! release-please's `cargo-workspace` plugin treats that edge as a dependency
//! cycle and fails the release. Nothing is lost: the cross-*crate* claim is
//! carried by the three legs that genuinely are external crates.
//!
//! # What the table pins, and what it deliberately does not
//!
//! Each fixture carries a synthetic ABL source (CC: every string here is
//! invented), the byte-spanned diagnostics it must produce, the format outcome
//! it must produce, and the *capabilities* it needs. Spans are compared as
//! **byte offsets**, never as rendered line/column: the language server derives
//! positions from its own `Rope` under a negotiated encoding, and conflating
//! that conversion with pipeline output would make an encoding bug look like a
//! parity failure (KTD5).
//!
//! One row ([`NON_ASCII_FIXTURE`]) is deliberately **not** ASCII, so that
//! caution is actually exercised: everywhere else a byte offset and a character
//! offset are the same integer, and a client that confused them would pass. Each
//! leg additionally checks the rendered position it derives *for that row* —
//! which is where a rendered position belongs, since it is per-client output
//! rather than a shared answer.
//!
//! [`Capability`] is the other half of the design. A client that cannot be given
//! a schema, or cannot resolve an include, must not be asserted to produce the
//! same diagnostics as one that can — the strategy's distinction is between
//! *fewer inputs* and *different behavior*. A leg lacking a capability asserts
//! the **gap** instead.
//!
//! # The canonical configuration
//!
//! [`canonical_config`] is what every filesystem-backed client resolves with no
//! `oxabl.toml` present: `WorkspaceConfig::defaults()` run through
//! [`resolve_from_config`]. It agrees with [`PipelineConfig::default`], which is
//! what the browser builds — the two read one severity table now, so the client
//! is not a variable in the answer. `canonical_config` remains the named anchor
//! the table is written against; see its own docs.
//!
//! # Cross-file rows (R7)
//!
//! A fixture may carry [`SiblingFile`]s: further synthetic ABL sources that live
//! *beside* the root one and are what a cross-file name resolves to. They are
//! held as in-memory content with **relative** paths, because each leg roots them
//! somewhere different — three legs load them into an
//! [`InMemoryFileSystem`] under `/parity`, and the CLI leg writes the same
//! relative paths into a temp directory it then passes as `-I`. The comparison
//! is still codes, severities, byte spans, and sources: byte spans in the *root*
//! buffer, so a sibling's own coordinates never enter the claim.
//!
//! **There is deliberately no `Capability::CrossFile`.** The settled decision is
//! that every client resolves over whatever filesystem it is given, so the
//! browser leg is *given one* through an internal seam. What the browser lacks is
//! a JS-exported way to supply files, and that is a scope boundary rather than a
//! parity carve-out — a capability variant here would be exactly the
//! compensating flag that hides the divergence this table exists to expose.
//!
//! Each cross-file row also declares its [`CrossFileResolution`]s: what
//! supplying the siblings actually achieves. Only one arm is visible in the
//! diagnostic channel every client shares — [`CrossFileEffect::Resolved`], the
//! `undefined-symbol` false positive that cross-file resolution *removes* — so a
//! row's `diagnostics` are always the **with-siblings** answer and
//! [`ParityFixture::expected_without_siblings`] adds the removed findings back.
//! That direction matters: attaching an index must never *add* a diagnostic
//! (R11), so withholding the siblings can only ever make a leg louder.

use std::path::{Path, PathBuf};

use oxabl_analyze::{CollectedDiagnostic, CollectedDiagnostics, DiagnosticSource};
use oxabl_common::Severity;
use oxabl_index::DependencyEdges;
use oxabl_schema::Schema;
use oxabl_workspace::{InMemoryFileSystem, LintConfig, LintSeverity, WorkspaceConfig};

use crate::{
    ConfigOverrides, FormatOutcome, NotFormattedKind, PipelineConfig, resolve_from_config,
};

/// An input a client may or may not be able to supply.
///
/// A fixture naming a capability is only comparable on legs that have it;
/// elsewhere the leg asserts the capability is absent rather than asserting a
/// different diagnostic set.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Capability {
    /// A loaded `.df` schema. The browser has no upload path, so
    /// `unknown-table-or-field` is inert there.
    Schema,
    /// Include resolution (the preprocessor plus a search path). The browser
    /// runs with preprocessing off and no filesystem, so no `PREPROC007` can
    /// ever be produced there.
    IncludeResolution,
    /// A root filename. The browser export accepts source text only, so it
    /// cannot distinguish a complete compilation unit from an include fragment.
    RootFileIdentity,
}

/// A diagnostic a fixture must produce, in the pipeline's own coordinates.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ExpectedDiagnostic {
    pub code: &'static str,
    pub severity: Severity,
    pub source: DiagnosticSource,
    /// Byte offset of the span start in the *root* buffer.
    pub start: u32,
    /// Byte offset of the span end in the *root* buffer.
    pub end: u32,
}

/// The format decision a fixture must produce, without carrying the bytes for
/// the reformat case where the exact output is the formatter's business rather
/// than the parity claim's.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExpectedFormat {
    /// Already conforms: no drift, nothing to write.
    Unchanged,
    /// Would be rewritten. The expected bytes travel separately so a formatter
    /// improvement is not a parity failure.
    Reformatted(&'static str),
    /// The formatter declined. A refusal is **not** drift.
    ///
    /// The [`NotFormattedKind`] travels with it because "some refusal happened"
    /// is not the claim worth pinning. The crate keeps the bail-versus-panic
    /// split *structural* precisely so a client can tell "the formatter correctly
    /// declined, given this input" from "oxabl has a bug" — and a table that
    /// accepted any refusal would let a bail regress into a contained
    /// [`InternalPanic`](oxabl_common::InternalPanic) with every leg still green,
    /// losing exactly the distinction the design invested in.
    Refused(NotFormattedKind),
}

/// A further synthetic ABL file living beside a fixture's root source, carried as
/// content rather than as a path into the repository.
///
/// `path` is **relative** to whatever directory a leg roots the fixture at, and
/// must stay so: the pipeline, language-server, and browser legs root at
/// `/parity` in an [`InMemoryFileSystem`] while the CLI leg roots at a temp
/// directory, so an absolute path here would only be right for three of them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SiblingFile {
    /// Path relative to the fixture's root directory, e.g.
    /// `orders/calc-base.cls`. Neutral and obviously synthetic.
    pub path: &'static str,
    /// The file's synthetic ABL content.
    pub source: &'static str,
}

/// What supplying a fixture's siblings achieves for one cross-file name.
///
/// Four explicit arms rather than a boolean, because "nothing changed" has three
/// genuinely different causes and a leg's assertion is only meaningful if the
/// table says which one it is. No catch-all arm: a fifth kind of cross-file
/// answer must be a compile error at every match site.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CrossFileEffect {
    /// A sibling supplies the name, and the resolution is visible in the shared
    /// diagnostic channel: the finding below fires when the siblings are
    /// **withheld** and must not fire when they are supplied, such as a variable
    /// only an include declares.
    ///
    /// The withheld-half finding here is one the *single-file* run produces on its
    /// own — a name nothing declares is `NotInScope` — so it
    /// arrives whether or not a search path is configured. Contrast
    /// [`Self::ResolvedFromWorkspaceMiss`].
    Resolved(ExpectedDiagnostic),
    /// A sibling supplies the name, and withholding it produces a finding **only
    /// because a path was searched**: the name is reported as absent from the
    /// workspace, which requires somewhere to have looked.
    ///
    /// Split from [`Self::Resolved`] for the browser's exported entry point, which
    /// configures no search path at all. There a miss stays `External` and no
    /// absence is claimed, so this finding does not arrive — while a
    /// [`Self::Resolved`] one still does. Folding the two together would force one
    /// of the legs to assert an answer it cannot produce.
    ResolvedFromWorkspaceMiss(ExpectedDiagnostic),
    /// A sibling supplies a *type*, and the resolution makes a finding **appear**:
    /// the diagnostic fires when the siblings are supplied and does not fire when
    /// they are withheld.
    ///
    /// The opposite direction from [`Self::Resolved`], and the only arm that runs
    /// that way. It became reachable when an inherited member's declared type was
    /// promoted onto its symbol: withheld, the call resolves to nothing and there
    /// is no type to compare; supplied, the mismatch is the one the declaring
    /// file's own reader would see. A row using this arm is asserting that all
    /// four clients agree about a *finding* produced from a cross-file type, which
    /// is a stronger claim than agreeing about a silence.
    Judged(ExpectedDiagnostic),
    /// A sibling supplies the name, but the resolution is not observable in the
    /// diagnostic channel — it lands in the semantic model's reference entries,
    /// which only `analyze`'s envelope renders and no parity leg can see. What
    /// the four legs then assert is an **agreed silence**: supplying the sibling
    /// makes no client louder or quieter, so none of them has invented a finding
    /// out of a cross-file link.
    ResolvedSilently,
    /// No supplied file declares the name. The finding that names it stands with
    /// the siblings supplied exactly as without them — a resolver reaching for a
    /// plausible-looking neighbour instead of declining would show up here.
    Unresolvable,
    /// No supplied file declares the name, and the finding exists **only because a
    /// path was searched**: it stands with the siblings supplied and withheld, and
    /// it does not arrive on a leg that configures no search path (the browser's
    /// exported entry point), where a miss stays `External`. The row's
    /// `diagnostics` list carries the finding once, as for [`Self::Judged`].
    UnresolvableSearched(ExpectedDiagnostic),
    /// The reference cannot be known statically at all (a `RUN VALUE(...)`
    /// target). No client resolves it and none reports it: silence either way,
    /// derived from unknowability rather than from absence.
    Unknowable,
}

/// One dependency edge a fixture must produce.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct ExpectedEdge {
    /// The edge kind's stable tag, as [`EdgeKind::as_str`](oxabl_index::EdgeKind::as_str)
    /// spells it: `direct_include`, `transitive_include`, `schema_table`, `class`,
    /// `program`, `shared_producer`.
    pub via: &'static str,
    /// The target's identity. For an include, the path **relative** to the
    /// fixture's root directory — the same reason [`SiblingFile::path`] is
    /// relative, since each leg roots the fixture somewhere different. For every
    /// other kind, the folded name as the edge carries it.
    pub target: &'static str,
}

/// One reference a fixture must report as unresolved.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct ExpectedUnresolvedEdge {
    /// Which question was asked, from the same vocabulary as [`ExpectedEdge::via`].
    pub via: &'static str,
    /// The name as the fixture's root source writes it.
    pub name: &'static str,
    /// The reason, as
    /// [`unresolved_reason_str`](oxabl_analyze::unresolved_reason_str) spells it.
    pub reason: &'static str,
}

/// One claim about the typed dependency edge set, stated per sibling condition.
///
/// The variant *is* the claim about direction. A row that only listed the edges it
/// produces with its siblings supplied would pass just as well if the edges arrived
/// unconditionally, which is precisely the drift this channel exists to catch — so
/// every claim says what the withheld half must look like too. No catch-all arm: a
/// new kind of edge effect must be a compile error at every match site.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EdgeExpectation {
    /// Present either way. An edge that needs no sibling — a schema table, or an
    /// include whose file the fixture does not plant.
    Always(ExpectedEdge),
    /// Present when the siblings are supplied, and simply gone when they are
    /// withheld — nothing names it, so there is nothing to report as unresolved.
    /// A transitive include reached through a sibling is the case.
    OnlyWithSiblings(ExpectedEdge),
    /// Present when the siblings are supplied, and reported as an **unresolved
    /// reference** when they are withheld. The pair that pins the direction: the
    /// reference is written either way, so withholding the file it names must
    /// produce a gap rather than a silence.
    ResolvedWithSiblings {
        edge: ExpectedEdge,
        withheld: ExpectedUnresolvedEdge,
    },
    /// An unresolved reference present either way — the reference names something
    /// no sibling supplies.
    AlwaysUnresolved(ExpectedUnresolvedEdge),
    /// An unresolved reference present only when the siblings are supplied: a
    /// sibling names something no file supplies, so withholding the sibling
    /// removes the reference along with it.
    UnresolvedOnlyWithSiblings(ExpectedUnresolvedEdge),
    /// A file the siblings supply that oxabl located but could not use. Supplied,
    /// it is **both** an edge to the located file and a row for the facts that are
    /// missing; withheld, it is the one row `withheld` describes.
    ///
    /// Both halves are pinned because either alone is the failure: the edge
    /// without the row hides what was not extracted, and the row without the edge
    /// loses a file the unit depends on.
    LocatedButUnusable {
        edge: ExpectedEdge,
        row: ExpectedUnresolvedEdge,
        withheld: ExpectedUnresolvedEdge,
    },
}

/// One cross-file name a fixture exercises, and what resolving it does.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CrossFileResolution {
    /// The reference as the fixture's root source writes it, for the assertion
    /// message. Not looked up — the effect below is what is asserted.
    pub name: &'static str,
    /// What supplying the siblings achieves for `name`.
    pub effect: CrossFileEffect,
}

/// One row of the shared table.
pub struct ParityFixture {
    /// Stable identifier, used in assertion messages and to look a row up.
    pub name: &'static str,
    /// Path, relative to the fixture's root directory, that every leg gives the
    /// root source. The CLI leg writes the file there; the pipeline and
    /// language-server legs hand the same spelling over as the analysed file's
    /// identity, so a fixture cannot resolve a name differently on one leg
    /// because that leg called its buffer something else.
    pub root_file: &'static str,
    /// Synthetic ABL source. Invented — nothing here comes from any real
    /// codebase.
    pub source: &'static str,
    /// Further synthetic files beside the root one, which is what a cross-file
    /// name resolves to. Empty for a single-file row.
    pub siblings: &'static [SiblingFile],
    /// What supplying `siblings` achieves. Non-empty exactly when `siblings` is
    /// — a row that plants files and claims nothing about them would assert that
    /// four clients agree without saying on what.
    pub resolutions: &'static [CrossFileResolution],
    /// Every diagnostic the fixture must produce, in byte spans. For a
    /// cross-file row this is the **with-siblings** answer; see
    /// [`Self::expected_without_siblings`].
    pub diagnostics: &'static [ExpectedDiagnostic],
    /// The format decision the fixture must produce.
    pub format: ExpectedFormat,
    /// Capabilities without which this fixture is not comparable.
    pub needs: &'static [Capability],
    /// What this row claims about its typed dependency edge set.
    ///
    /// Empty means the row makes **no claim** — not that it produces no edges. A
    /// row that does claim is asserted *exactly*: its expectations must account for
    /// every edge and every unresolved reference the fixture produces, so an edge
    /// that quietly appears or disappears fails the suite.
    pub edges: &'static [EdgeExpectation],
}

impl ParityFixture {
    /// Whether this fixture needs `capability`.
    pub fn needs_capability(&self, capability: Capability) -> bool {
        self.needs.contains(&capability)
    }

    /// Whether the browser can be asked this question at all.
    ///
    /// A [`Capability`] the browser's *exported* entry points cannot accept is
    /// what makes a fixture incomparable there. Sibling files are **not** such a
    /// capability: the browser resolves over whatever filesystem it is given, and
    /// the browser leg supplies one through an internal seam, so a cross-file row
    /// is fully comparable there.
    pub fn browser_comparable(&self) -> bool {
        self.needs.is_empty()
    }

    /// Whether this row's answer depends on files beside the root source.
    pub fn is_cross_file(&self) -> bool {
        !self.siblings.is_empty()
    }

    /// Whether withholding the siblings changes the diagnostic set — i.e. whether
    /// any resolution is [`CrossFileEffect::Resolved`] or
    /// [`CrossFileEffect::Judged`].
    ///
    /// What the "no siblings supplied is inert, with them supplied is not" pair
    /// keys off: for a row where every effect is silent, unresolvable, or
    /// unknowable, the two answers are *equal* by design and the pair asserts
    /// that instead.
    pub fn siblings_change_the_answer(&self) -> bool {
        self.resolutions.iter().any(|r| {
            matches!(
                r.effect,
                CrossFileEffect::Resolved(_)
                    | CrossFileEffect::ResolvedFromWorkspaceMiss(_)
                    | CrossFileEffect::Judged(_)
            )
        })
    }

    /// Where a leg rooted at `root` puts the root source.
    pub fn root_path(&self, root: &Path) -> PathBuf {
        root.join(self.root_file)
    }

    /// This fixture's siblings, loaded into a fresh in-memory filesystem rooted
    /// at `root`.
    ///
    /// The three in-process legs share this loader so none of them can plant a
    /// file the others do not. The CLI leg writes the same relative paths to
    /// disk, since it drives a separate process.
    pub fn filesystem_under(&self, root: &Path) -> InMemoryFileSystem {
        let mut fs = InMemoryFileSystem::new();
        for sibling in self.siblings {
            fs.insert(root.join(sibling.path), sibling.source);
        }
        fs
    }

    /// The configuration this fixture must be run under, on a leg that has
    /// every capability: [`canonical_config`] plus a schema when the fixture
    /// needs one.
    pub fn config(&self) -> PipelineConfig {
        let mut config = canonical_config();
        if self.needs_capability(Capability::Schema) {
            config.schema = schema();
            config.schema_loaded = true;
        }
        config
    }

    /// [`Self::config`] with `root` on the include path, which is what makes a
    /// sibling reachable at all.
    ///
    /// A single-file row gets [`Self::config`] unchanged — no include path, so
    /// every existing row keeps running under exactly the configuration it
    /// always did, and the `{missing.i}` row's include stays unresolvable.
    pub fn config_under(&self, root: &Path) -> PipelineConfig {
        let mut config = self.config();
        if self.is_cross_file() {
            config.include_paths = vec![root.to_path_buf()];
        }
        config
    }

    /// The expected set in comparison form.
    pub fn expected(&self) -> Vec<ObservedDiagnostic> {
        normalize(
            self.diagnostics
                .iter()
                .map(|e| ObservedDiagnostic {
                    code: e.code.to_string(),
                    severity: e.severity,
                    source: e.source,
                    start: e.start,
                    end: e.end,
                })
                .collect(),
        )
    }

    /// The expected set when the siblings are **withheld**: this row's own
    /// diagnostics, plus every finding a [`CrossFileEffect::Resolved`] arm says
    /// cross-file resolution removes, minus every finding a
    /// [`CrossFileEffect::Judged`] arm says it produces.
    ///
    /// No longer a superset of [`Self::expected`], and that is the change worth
    /// reading. It used to be one, because attaching an index could only ever
    /// remove an `undefined-symbol` false positive; a cross-file *type* now
    /// reaches the lattice, so a row can also gain a finding, and the table has to
    /// be able to say which direction a given name moves. `undefined-symbol`
    /// itself still only ever moves the removing direction.
    pub fn expected_without_siblings(&self) -> Vec<ObservedDiagnostic> {
        let mut expected = self.expected();
        for resolution in self.resolutions {
            match resolution.effect {
                CrossFileEffect::Resolved(finding)
                | CrossFileEffect::ResolvedFromWorkspaceMiss(finding) => {
                    expected.push(ObservedDiagnostic {
                        code: finding.code.to_string(),
                        severity: finding.severity,
                        source: finding.source,
                        start: finding.start,
                        end: finding.end,
                    })
                }
                // A finding the siblings *produce* is absent without them, so it
                // comes back out of the expectation. Removed by value rather than
                // by position: the row's own `diagnostics` list is the
                // with-siblings answer and carries it exactly once.
                CrossFileEffect::Judged(finding) => {
                    let target = ObservedDiagnostic {
                        code: finding.code.to_string(),
                        severity: finding.severity,
                        source: finding.source,
                        start: finding.start,
                        end: finding.end,
                    };
                    let at = expected
                        .iter()
                        .position(|d| *d == target)
                        .unwrap_or_else(|| {
                            panic!(
                                "fixture `{}` declares a Judged finding its `diagnostics` \
                             list does not contain: {target:?}",
                                self.name
                            )
                        });
                    expected.remove(at);
                }
                // The other three arms are silent by construction — see
                // `CrossFileEffect`. Explicit arms rather than a catch-all so a
                // sixth effect cannot silently default to "changes nothing".
                CrossFileEffect::ResolvedSilently
                | CrossFileEffect::Unresolvable
                | CrossFileEffect::UnresolvableSearched(_)
                | CrossFileEffect::Unknowable => {}
            }
        }
        normalize(expected)
    }

    /// The expected set for a run with **no search path at all** — the browser's
    /// exported entry point, which supplies no filesystem and therefore configures
    /// nowhere to look.
    ///
    /// Distinct from [`Self::expected_without_siblings`], and the distinction is
    /// R17: withholding the siblings leaves the include path configured, so a miss
    /// there is a searched-and-absent fact and `undefined-symbol` reports it.
    /// Configuring *no* path means nothing was ever looked at, the reason stays
    /// `External`, and no absence is claimed. So this answer carries neither the
    /// findings a resolution produces nor the findings that only exist because a
    /// path was searched. What it *does* carry is the plain single-file answer: a
    /// `Resolved` finding comes back, because that one is a `NotInScope` miss the
    /// file produces on its own.
    pub fn expected_with_no_search_path(&self) -> Vec<ObservedDiagnostic> {
        let mut expected = self.expected();
        let row = |finding: ExpectedDiagnostic| ObservedDiagnostic {
            code: finding.code.to_string(),
            severity: finding.severity,
            source: finding.source,
            start: finding.start,
            end: finding.end,
        };
        for resolution in self.resolutions {
            match resolution.effect {
                // Nothing resolved, so the single-file finding is back.
                CrossFileEffect::Resolved(finding) => expected.push(row(finding)),
                // Nothing resolved *and* nothing was searched, so neither the
                // absence claim nor the type verdict exists.
                CrossFileEffect::ResolvedFromWorkspaceMiss(_) => {}
                CrossFileEffect::Judged(finding)
                | CrossFileEffect::UnresolvableSearched(finding) => {
                    let target = row(finding);
                    if let Some(at) = expected.iter().position(|d| *d == target) {
                        expected.remove(at);
                    }
                }
                CrossFileEffect::ResolvedSilently
                | CrossFileEffect::Unresolvable
                | CrossFileEffect::Unknowable => {}
            }
        }
        normalize(expected)
    }

    /// Assert an observed set equals [`Self::expected_with_no_search_path`].
    pub fn assert_diagnostics_with_no_search_path(
        &self,
        leg: &str,
        observed: Vec<ObservedDiagnostic>,
    ) {
        assert_eq!(
            normalize(observed),
            self.expected_with_no_search_path(),
            "{leg} diverged on fixture `{}` with no search path configured",
            self.name
        );
    }

    /// Assert an observed set equals what this row must produce with its siblings
    /// **withheld** — the other half of the cross-file capability idiom.
    pub fn assert_diagnostics_without_siblings(
        &self,
        leg: &str,
        observed: Vec<ObservedDiagnostic>,
    ) {
        assert_eq!(
            normalize(observed),
            self.expected_without_siblings(),
            "{leg} diverged on fixture `{}` with its siblings withheld",
            self.name
        );
    }

    /// Assert an observed set equals the expectation, naming the leg so a
    /// failure says *which* client diverged.
    ///
    /// Takes the observed set unsorted; both sides are normalized here, because
    /// the CLI splits preprocessor diagnostics into a second JSON key and so
    /// cannot preserve pipeline order.
    pub fn assert_diagnostics(&self, leg: &str, observed: Vec<ObservedDiagnostic>) {
        let observed = normalize(observed);
        assert_eq!(
            observed,
            self.expected(),
            "{leg} diverged on fixture `{}`",
            self.name
        );
    }

    /// Assert a [`FormatOutcome`] matches this fixture's expectation.
    pub fn assert_format(&self, leg: &str, outcome: &FormatOutcome) {
        match (self.format, outcome) {
            (ExpectedFormat::Unchanged, FormatOutcome::Unchanged) => {}
            (ExpectedFormat::Reformatted(expected), FormatOutcome::Reformatted(actual)) => {
                assert_eq!(
                    actual, expected,
                    "{leg} produced different bytes on fixture `{}`",
                    self.name
                );
            }
            (ExpectedFormat::Refused(kind), FormatOutcome::DidNotFormat(refusal)) => {
                assert_eq!(
                    refusal.kind(),
                    kind,
                    "{leg} refused fixture `{}` for the wrong reason: {}",
                    self.name,
                    refusal.reason()
                );
            }
            (expected, actual) => panic!(
                "{leg} diverged on fixture `{}`: expected {expected:?}, got {actual:?}",
                self.name
            ),
        }
    }

    /// The format outcome as the three facts every client can observe, for a
    /// leg that never sees a [`FormatOutcome`] (the browser's wire shape, the
    /// CLI's report).
    ///
    /// `(would_change, has_output, refused)`.
    pub fn expected_format_facts(&self) -> (bool, bool, bool) {
        match self.format {
            ExpectedFormat::Unchanged => (false, false, false),
            ExpectedFormat::Reformatted(_) => (true, true, false),
            ExpectedFormat::Refused(_) => (false, false, true),
        }
    }

    /// Whether this row claims anything about its edge set.
    pub fn asserts_edges(&self) -> bool {
        !self.edges.is_empty()
    }

    /// The edge set this row must produce with its siblings **supplied**.
    pub fn expected_edges(&self) -> ObservedEdges {
        let mut expected = ObservedEdges::default();
        for expectation in self.edges {
            match expectation {
                EdgeExpectation::Always(edge)
                | EdgeExpectation::OnlyWithSiblings(edge)
                | EdgeExpectation::ResolvedWithSiblings { edge, .. } => {
                    expected.edges.push(observed_from(edge));
                }
                EdgeExpectation::AlwaysUnresolved(row)
                | EdgeExpectation::UnresolvedOnlyWithSiblings(row) => {
                    expected.unresolved.push(unresolved_from(row));
                }
                EdgeExpectation::LocatedButUnusable { edge, row, .. } => {
                    expected.edges.push(observed_from(edge));
                    expected.unresolved.push(unresolved_from(row));
                }
            }
        }
        expected.normalize();
        expected
    }

    /// The edge set this row must produce with its siblings **withheld**.
    ///
    /// Stated rather than derived from the supplied half: what withholding a file
    /// does to an edge is the claim, and a suite that computed it would only be
    /// checking its own arithmetic.
    pub fn expected_edges_without_siblings(&self) -> ObservedEdges {
        let mut expected = ObservedEdges::default();
        for expectation in self.edges {
            match expectation {
                EdgeExpectation::Always(edge) => expected.edges.push(observed_from(edge)),
                // Nothing names it once the file that named it is gone.
                EdgeExpectation::OnlyWithSiblings(_) => {}
                EdgeExpectation::ResolvedWithSiblings { withheld, .. }
                | EdgeExpectation::LocatedButUnusable { withheld, .. } => {
                    expected.unresolved.push(unresolved_from(withheld));
                }
                EdgeExpectation::AlwaysUnresolved(row) => {
                    expected.unresolved.push(unresolved_from(row));
                }
                EdgeExpectation::UnresolvedOnlyWithSiblings(_) => {}
            }
        }
        expected.normalize();
        expected
    }

    /// The reasons this row's edge set must report itself degraded for, as
    /// [`DegradedReason::as_str`](oxabl_index::DegradedReason::as_str) spells
    /// them. Empty means the set must be complete.
    ///
    /// This is the answer with the siblings supplied; see
    /// [`Self::expected_degraded_without_siblings`].
    pub fn expected_degraded(&self) -> &'static [&'static str] {
        DEGRADED_FIXTURES
            .iter()
            .find(|(name, _)| *name == self.name)
            .map_or(&[], |(_, degraded)| degraded.0)
    }

    /// [`Self::expected_degraded`] with the siblings withheld.
    pub fn expected_degraded_without_siblings(&self) -> &'static [&'static str] {
        DEGRADED_FIXTURES
            .iter()
            .find(|(name, _)| *name == self.name)
            .map_or(&[], |(_, degraded)| degraded.1)
    }

    /// Assert an observed edge set equals what this row claims with its siblings
    /// supplied.
    pub fn assert_edges(&self, leg: &str, observed: &ObservedEdges) {
        assert_eq!(
            observed,
            &self.expected_edges(),
            "{leg} diverged on fixture `{}`'s edge set",
            self.name
        );
    }

    /// Assert an observed edge set equals what this row claims with its siblings
    /// withheld.
    pub fn assert_edges_without_siblings(&self, leg: &str, observed: &ObservedEdges) {
        assert_eq!(
            observed,
            &self.expected_edges_without_siblings(),
            "{leg} diverged on fixture `{}`'s edge set with its siblings withheld",
            self.name
        );
    }

    /// The kind of refusal this fixture expects, or `None` when it expects the
    /// formatter to produce an answer at all.
    ///
    /// For the legs whose surface is not a [`FormatOutcome`]: the CLI reports a
    /// contained panic under its own `failures` key and a bail nowhere, so it
    /// needs the discriminant even though it never sees the type.
    pub fn expected_refusal_kind(&self) -> Option<NotFormattedKind> {
        match self.format {
            ExpectedFormat::Refused(kind) => Some(kind),
            ExpectedFormat::Unchanged | ExpectedFormat::Reformatted(_) => None,
        }
    }
}

/// A dependency edge as some client actually reported it, reduced to the two facts
/// every client can carry.
///
/// The target is normalised against the fixture's root, so an include's absolute
/// path on one leg and its temp-directory path on another compare equal — the same
/// reason [`SiblingFile::path`] is relative.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct ObservedEdge {
    pub via: String,
    pub target: String,
}

/// An unresolved reference as some client actually reported it.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct ObservedUnresolvedEdge {
    pub via: String,
    pub name: String,
    pub reason: String,
}

/// An edge set as some client reported it, ready to compare.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ObservedEdges {
    pub edges: Vec<ObservedEdge>,
    pub unresolved: Vec<ObservedUnresolvedEdge>,
}

impl ObservedEdges {
    /// From the pipeline's own edge set, with include paths made relative to
    /// `root`.
    pub fn from_edge_set(set: &DependencyEdges, root: &Path) -> Self {
        let mut observed = ObservedEdges {
            edges: set
                .edges()
                .iter()
                .map(|edge| ObservedEdge {
                    via: edge.kind.as_str().to_string(),
                    target: relative_target(edge.target.key(), root),
                })
                .collect(),
            unresolved: set
                .unresolved()
                .iter()
                .map(|row| ObservedUnresolvedEdge {
                    via: row.kind.as_str().to_string(),
                    name: row.name.clone(),
                    reason: oxabl_analyze::unresolved_reason_str(row.reason).to_string(),
                })
                .collect(),
        };
        observed.normalize();
        observed
    }

    /// From a wire rendering — the daemon leg, whose rows arrive as JSON.
    pub fn from_wire(
        edges: Vec<(String, String)>,
        unresolved: Vec<(String, String, String)>,
        root: &Path,
    ) -> Self {
        let mut observed = ObservedEdges {
            edges: edges
                .into_iter()
                .map(|(via, target)| ObservedEdge {
                    via,
                    target: relative_target(&target, root),
                })
                .collect(),
            unresolved: unresolved
                .into_iter()
                .map(|(via, name, reason)| ObservedUnresolvedEdge { via, name, reason })
                .collect(),
        };
        observed.normalize();
        observed
    }

    fn normalize(&mut self) {
        self.edges.sort();
        self.edges.dedup();
        self.unresolved.sort();
        self.unresolved.dedup();
    }
}

fn observed_from(edge: &ExpectedEdge) -> ObservedEdge {
    ObservedEdge {
        via: edge.via.to_string(),
        target: edge.target.to_string(),
    }
}

fn unresolved_from(row: &ExpectedUnresolvedEdge) -> ObservedUnresolvedEdge {
    ObservedUnresolvedEdge {
        via: row.via.to_string(),
        name: row.name.to_string(),
        reason: row.reason.to_string(),
    }
}

/// Strip `root` from a target that is a path under it, leaving everything else
/// alone. A folded name is not a path and passes through untouched.
fn relative_target(target: &str, root: &Path) -> String {
    Path::new(target)
        .strip_prefix(root)
        .map(|relative| {
            let shown = relative.to_string_lossy();
            // The expectations of a fixture are written with `/`, and a Windows
            // path has `\`.
            match cfg!(windows) {
                true => shown.replace('\\', "/"),
                false => shown.into_owned(),
            }
        })
        .unwrap_or_else(|_| target.to_string())
}

/// A diagnostic as some client actually reported it, reduced to the four facts
/// R19 names plus the byte span.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ObservedDiagnostic {
    pub start: u32,
    pub end: u32,
    pub code: String,
    pub severity: Severity,
    pub source: DiagnosticSource,
}

impl ObservedDiagnostic {
    /// From the pipeline's own type — the pipeline and language-server legs.
    pub fn from_collected(collected: &CollectedDiagnostic) -> Self {
        ObservedDiagnostic {
            start: collected.diagnostic.span.span.start,
            end: collected.diagnostic.span.span.end,
            code: collected.diagnostic.code.0.to_string(),
            severity: collected.diagnostic.severity,
            source: collected.source,
        }
    }

    /// From a wire/JSON rendering — the CLI and browser legs, whose severity and
    /// source arrive as the lowercase strings [`Severity::as_str`] and
    /// [`DiagnosticSource::as_str`] produce.
    ///
    /// Panics on an unrecognized spelling: a client that invents a new tag has
    /// diverged, and silently mapping it to something plausible would hide
    /// exactly that.
    pub fn from_wire(code: &str, severity: &str, source: &str, start: u32, end: u32) -> Self {
        ObservedDiagnostic {
            start,
            end,
            code: code.to_string(),
            severity: severity_from_str(severity),
            source: source_from_str(source),
        }
    }
}

/// Every diagnostic in a pipeline result, in comparison form.
pub fn observed(diagnostics: &CollectedDiagnostics) -> Vec<ObservedDiagnostic> {
    diagnostics
        .all()
        .map(ObservedDiagnostic::from_collected)
        .collect()
}

/// Sort into a canonical order so two legs that emit the same set in a different
/// order still compare equal.
///
/// Order is a total one over the compared facts. `Severity` and
/// `DiagnosticSource` are deliberately not `Ord` upstream — a severity ordering
/// would invite "worse than" comparisons the diagnostic model does not promise —
/// so their wire spellings are the sort key here.
pub fn normalize(mut observed: Vec<ObservedDiagnostic>) -> Vec<ObservedDiagnostic> {
    observed.sort_by(|a, b| {
        (
            a.start,
            a.end,
            &a.code,
            a.severity.as_str(),
            a.source.as_str(),
        )
            .cmp(&(
                b.start,
                b.end,
                &b.code,
                b.severity.as_str(),
                b.source.as_str(),
            ))
    });
    observed
}

/// Parse the wire spelling of a [`Severity`].
pub fn severity_from_str(severity: &str) -> Severity {
    match severity {
        "error" => Severity::Error,
        "warning" => Severity::Warning,
        "info" => Severity::Info,
        "hint" => Severity::Hint,
        other => panic!("unknown severity spelling `{other}`"),
    }
}

/// Parse the wire spelling of a [`DiagnosticSource`].
pub fn source_from_str(source: &str) -> DiagnosticSource {
    match source {
        "parse" => DiagnosticSource::Parse,
        "preproc" => DiagnosticSource::Preproc,
        "semantic" => DiagnosticSource::Semantic,
        "lint" => DiagnosticSource::Lint,
        other => panic!("unknown diagnostic source spelling `{other}`"),
    }
}

/// The `.df` text every leg loads for the schema-gated fixture — the same
/// `Customer(CustNum, Name)` fixture the rest of the workspace's tests use.
///
/// Exposed as text, not only as a [`Schema`], because the CLI leg has to hand a
/// real file to `--schema`.
pub const CUSTOMER_DF: &str = oxabl_schema::test_support::CUSTOMER_DF;

/// The loaded form of [`CUSTOMER_DF`].
pub fn schema() -> Schema {
    oxabl_schema::test_support::customer_schema()
}

/// The directory the three in-process legs root a fixture's files at, and the
/// anchor [`canonical_config`] resolves against.
///
/// One constant so the pipeline, language-server, and browser legs cannot root a
/// fixture in three places and then compare answers derived from three different
/// include paths. The CLI leg roots at a temp directory instead — it drives a
/// separate process over a real filesystem — which is why sibling paths are
/// relative rather than absolute.
pub const PARITY_ROOT: &str = "/parity";

/// The configuration a filesystem-backed client resolves when there is no
/// `oxabl.toml`: `WorkspaceConfig::defaults()` through [`resolve_from_config`].
///
/// # Its relationship to `PipelineConfig::default()`
///
/// The two are the **same value**, by construction rather than by coincidence:
/// both lower `LintConfig::default()` through `to_severity_map`, and both take
/// `StyleGuide::default_base()`, an empty include path, and no schema. That
/// matters because the filesystem-backed clients resolve while the browser
/// builds a default directly — if the two ever stopped agreeing, one client
/// would be answering a different question about the same source.
///
/// It did once. `PipelineConfig::default()` used to leave its `LintSeverityMap`
/// empty, which is not "the defaults" but "no rule has a configured severity",
/// so `unknown-table-or-field` and `type-mismatch-assignment` came back at the
/// severity `oxabl_lint` constructs them with (`error`) instead of the
/// `[workspace.lint]` default a resolution materializes (`warn`). Default
/// severities now live only in the rule registry, which closed that; `browser_expected` and the browser leg's
/// `browser_severity_matches_every_other_client` keep it closed.
///
/// So this function exists as the parity table's **named anchor**, not as a
/// different value: the table's expectations are written against "what a
/// filesystem-backed client resolves with no `oxabl.toml`", and saying that in
/// one place is what lets a leg's setup be read as the client's real default
/// rather than as test tuning.
pub fn canonical_config() -> PipelineConfig {
    let (config, warnings) = resolve_from_config(
        &WorkspaceConfig::defaults(),
        Path::new(PARITY_ROOT),
        &ConfigOverrides::default(),
    );
    assert!(
        warnings.is_empty(),
        "the all-defaults configuration must resolve cleanly: {warnings:?}"
    );
    config
}

// --- A known cross-client divergence, recorded rather than hidden -----------

/// The expected set as the *browser* reports it — identical to
/// [`ParityFixture::expected`], because the browser is not a variable in the
/// answer (R19).
///
/// # Why this function exists at all
///
/// It briefly did more. When the parity suite first ran it found a real
/// divergence: `unknown-table-or-field` and `type-mismatch-assignment` came back
/// as `error` from the browser and `warning` from every filesystem-backed
/// client, under the same empty environment. The cause was two default severity
/// tables — [`PipelineConfig::default`] left its map empty, so each rule kept
/// whatever severity `oxabl_lint` constructs it with, while
/// [`PipelineConfig::resolve`] materialized `[workspace.lint]`'s documented
/// defaults even with no config file present. This function used to apply that
/// delta so the rest of the comparison could still run.
///
/// The two tables are now one table, so the delta is empty and the indirection
/// is kept only as the seam a future capability difference would go through —
/// and as the record of what the suite was worth. If a client ever legitimately
/// needs a different expectation, it belongs here where it must be justified,
/// not scattered through a leg's assertions.
///
/// Only meaningful for a [`ParityFixture::browser_comparable`] fixture.
pub fn browser_expected(fixture: &ParityFixture) -> Vec<ObservedDiagnostic> {
    normalize(fixture.expected())
}

// --- The per-rule severity override case -----------------------------------

/// The fixture the severity-override scenario re-uses.
pub const OVERRIDE_FIXTURE: &str = "unused_variable";
/// The `[workspace.lint]` key for that fixture's rule.
pub const OVERRIDE_RULE: &str = "unused-variable";
/// The diagnostic code that key controls.
pub const OVERRIDE_CODE: &str = "LINT0002";
/// The severity the override selects — deliberately different from the rule's
/// default `warning`, so an override that silently failed to apply would be
/// visible.
pub const OVERRIDE_SEVERITY: Severity = Severity::Info;

/// An `oxabl.toml` applying the override, for the legs that configure through a
/// file on disk.
pub const OVERRIDE_TOML: &str = "[workspace]\nname = \"parity\"\n\
                                 [workspace.lint]\nunused-variable = \"info\"\n";

/// [`canonical_config`] with the override applied, for the legs that configure
/// in-process.
pub fn config_with_override() -> PipelineConfig {
    // Derived through `LintConfig` rather than by poking one entry into a
    // `LintSeverityMap`, so this is the same *kind* of value a resolved config
    // is: `to_severity_map` stays the single lowering.
    let mut lint = LintConfig::default();
    lint.set_rule(OVERRIDE_RULE, LintSeverity::Info);
    PipelineConfig {
        lint_severities: lint.to_severity_map(),
        ..canonical_config()
    }
}

// --- The non-ASCII case -----------------------------------------------------

/// The fixture whose source is *not* pure ASCII, so byte offsets and character
/// offsets disagree.
///
/// Named rather than looked up by string in three places because each leg also
/// asserts its own **rendered** position for it. Rendered positions are
/// deliberately outside the shared comparison — the whole table is byte spans, so
/// that an encoding conversion cannot masquerade as a pipeline divergence — which
/// means the conversions themselves are only covered if each client checks its
/// own, on a source where getting it wrong shows up at all.
pub const NON_ASCII_FIXTURE: &str = "non_ascii_prefix";

/// The fixture whose `.i` root selects include-fragment analysis.
pub const INCLUDE_FRAGMENT_FIXTURE: &str = "include_fragment_root";

/// The 1-based line the non-ASCII fixture's finding sits on.
pub const NON_ASCII_LINE: usize = 2;

/// The 1-based **byte** column of that finding — `SourceMap`'s convention, and
/// therefore what [`position`](crate::position) and every byte-offset client
/// report.
///
/// Deliberately different from [`NON_ASCII_CHARACTER_COLUMN`]: a client that
/// counted characters here would produce this number's neighbour, which is the
/// bug the fixture exists to make visible.
pub const NON_ASCII_BYTE_COLUMN: usize = 33;

/// The 0-based character (and, for this source, UTF-16 code unit) column of the
/// same finding — what a position-encoding-aware client such as the language
/// server must send instead.
pub const NON_ASCII_CHARACTER_COLUMN: usize = 30;

// --- The table --------------------------------------------------------------

/// The fixture whose root reaches an unresolvable include through another one.
pub const NESTED_UNRESOLVABLE_INCLUDE_FIXTURE: &str = "nested_unresolvable_include";

/// Every fixture, shared by all four legs.
/// One row per class-naming site: `source` names one sibling class in one way,
/// and the row claims exactly one class edge with the sibling supplied and
/// exactly one `absent_from_workspace` gap, under `withheld`, without it.
///
/// Claimed exactly, so a site that also sprayed a row for a shipped class, or
/// for a package segment of a dotted name, fails the row.
macro_rules! class_site_row {
    (
        name: $name:literal,
        root_file: $root_file:literal,
        siblings: $siblings:expr,
        resolutions: $resolutions:expr,
        source: $source:expr,
        diagnostics: $diagnostics:expr,
        needs: $needs:expr,
        target: $target:literal,
        withheld: $withheld:literal $(,)?
    ) => {
        ParityFixture {
            name: $name,
            root_file: $root_file,
            siblings: $siblings,
            resolutions: $resolutions,
            source: $source,
            diagnostics: $diagnostics,
            format: ExpectedFormat::Unchanged,
            needs: $needs,
            edges: &[EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "class",
                    target: $target,
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: $withheld,
                    reason: "absent_from_workspace",
                },
            }],
        }
    };
}

/// One `RUN` target spelling: `source` runs one sibling program, and the row
/// claims exactly one program edge with the sibling supplied and exactly one gap
/// named `withheld` with the stated reason without it. Without `withheld` and
/// `reason`, the target is a bare name and leaves no gap without the sibling.
macro_rules! run_target_row {
    (
        name: $name:literal,
        sibling: $sibling:literal,
        resolutions: $resolutions:expr,
        source: $source:expr,
        target: $target:literal $(,)?
    ) => {
        ParityFixture {
            name: $name,
            root_file: "run.p",
            siblings: &[SiblingFile {
                path: $sibling,
                source: "MESSAGE 1.\n",
            }],
            resolutions: $resolutions,
            source: $source,
            diagnostics: &[],
            format: ExpectedFormat::Unchanged,
            needs: &[],
            edges: &[EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
                via: "program",
                target: $target,
            })],
        }
    };
    (
        name: $name:literal,
        sibling: $sibling:literal,
        resolutions: $resolutions:expr,
        source: $source:expr,
        target: $target:literal,
        withheld: $withheld:literal,
        reason: $reason:literal $(,)?
    ) => {
        ParityFixture {
            name: $name,
            root_file: "run.p",
            siblings: &[SiblingFile {
                path: $sibling,
                source: "MESSAGE 1.\n",
            }],
            resolutions: $resolutions,
            source: $source,
            diagnostics: &[],
            format: ExpectedFormat::Unchanged,
            needs: &[],
            edges: &[EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "program",
                    target: $target,
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "program",
                    name: $withheld,
                    reason: $reason,
                },
            }],
        }
    };
}

/// A class that a sibling declares: with the sibling withheld, the searched path
/// lacks it and the name is reported at `start..end`.
const fn class_miss(name: &'static str, start: u32, end: u32) -> CrossFileResolution {
    CrossFileResolution {
        name,
        effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
            code: "LINT0001",
            severity: Severity::Error,
            source: DiagnosticSource::Lint,
            start,
            end,
        }),
    }
}

/// No finding either way: the site's resolution shows only in the edge set.
const SILENT: &[CrossFileResolution] = &[CrossFileResolution {
    name: "orders.calc-base",
    effect: CrossFileEffect::ResolvedSilently,
}];

const CALC_BASE_SIBLING: &[SiblingFile] = &[SiblingFile {
    path: "orders/calc-base.cls",
    source: CALC_BASE,
}];

pub const FIXTURES: &[ParityFixture] = &[
    ParityFixture {
        name: INCLUDE_FRAGMENT_FIXTURE,
        root_file: "fragment.i",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE local AS INTEGER NO-UNDO.\n\
                 local = \"wrong\".\n\
                 outside = local.\n\
                 DEFINE VARIABLE unused AS INTEGER NO-UNDO.\n\
                 DEFINE VARIABLE dead AS INTEGER NO-UNDO.\n\
                 dead = 1.\n\
                 DO:\n\
                     DEFINE VARIABLE escaped AS INTEGER NO-UNDO.\n\
                     escaped = 1.\n\
                 END.\n\
                 MESSAGE escaped.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0004",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 42,
            end: 47,
        }],
        format: ExpectedFormat::Reformatted(concat!(
            "DEFINE VARIABLE local AS INTEGER NO-UNDO.\n",
            "local = \"wrong\".\n",
            "outside = local.\n",
            "DEFINE VARIABLE unused AS INTEGER NO-UNDO.\n",
            "DEFINE VARIABLE dead AS INTEGER NO-UNDO.\n",
            "dead = 1.\n",
            "DO:\n",
            "    DEFINE VARIABLE escaped AS INTEGER NO-UNDO.\n",
            "    escaped = 1.\n",
            "END.\n",
            "MESSAGE escaped.\n",
        )),
        needs: &[Capability::RootFileIdentity],
        edges: &[],
    },
    ParityFixture {
        name: "undefined_symbol",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "MESSAGE undefinedThing.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0001",
            severity: Severity::Error,
            source: DiagnosticSource::Lint,
            start: 8,
            end: 22,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    ParityFixture {
        name: "unused_variable",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE unusedVar AS INTEGER NO-UNDO.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0002",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 16,
            end: 25,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // Needs a loaded schema: with none, `unknown-table-or-field` is inert by
    // design and this source is clean.
    ParityFixture {
        name: "unknown_field",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "FIND FIRST Customer.\nMESSAGE Customer.NoSuchField.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0003",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 38,
            end: 49,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::Schema],
        // A table needs no sibling, so its edge is there either way. Keyed on the
        // folded name and carrying no CRC — a CRC needs a compiler (KTD14).
        edges: &[EdgeExpectation::Always(ExpectedEdge {
            via: "schema_table",
            target: "customer",
        })],
    },
    // The built-in OpenEdge metaschema, which arrives with any loaded schema
    // rather than out of the `.df`. Two things have to reach every client
    // together: `dictdb._file._File-Name` is a well-formed reference and must
    // be silent — the database qualifier, the table and the field all resolve
    // — while `_file._NoSuchField` must still be reported, because the catalog
    // models fields rather than waving the table through. A client that had
    // only half of this would either spray false positives or stop checking
    // metaschema fields at all, and neither shows up in a fixture that tests
    // one of them alone.
    ParityFixture {
        name: "metaschema_field",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "MESSAGE dictdb._file._File-Name.\nMESSAGE _file._NoSuchField.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0003",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 47,
            end: 59,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::Schema],
        edges: &[EdgeExpectation::Always(ExpectedEdge {
            via: "schema_table",
            target: "_file",
        })],
    },
    // `counter` is written *and* read, so neither LINT0002 (never referenced)
    // nor LINT0006 (written, never read) can fire — the two halves of that split
    // population must not be tripped by a fixture aimed at LINT0004.
    ParityFixture {
        name: "type_mismatch",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE counter AS INTEGER NO-UNDO.\ncounter = \"text\".\nMESSAGE counter.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0004",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 44,
            end: 51,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // A member of a built-in type has the type the catalog gives it, on every
    // client and with no index: `GetMessage` returns CHARACTER.
    ParityFixture {
        name: "builtin_member_type",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\nDEFINE VARIABLE l AS LOGICAL NO-UNDO.\nl = oErr:GetMessage(1).\nMESSAGE oErr l.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0004",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 94,
            end: 95,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // A class of the file that inherits a built-in class reaches the built-in
    // members by their bare names.
    ParityFixture {
        name: "builtin_parent_local_class",
        root_file: "app/MyErr.cls",
        siblings: &[],
        resolutions: &[],
        source: "CLASS app.MyErr INHERITS Progress.Lang.AppError:\n    METHOD PUBLIC VOID Go():\n        DEFINE VARIABLE l AS LOGICAL NO-UNDO.\n        l = GetMessage(1).\n        MESSAGE l.\n    END METHOD.\nEND CLASS.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0004",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 132,
            end: 133,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // `Progress.Lang.Object` is the root of every class: `ToString` returns
    // CHARACTER.
    ParityFixture {
        name: "builtin_object_method",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\nDEFINE VARIABLE l AS LOGICAL NO-UNDO.\nl = oObj:ToString().\nMESSAGE oObj l.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0004",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 92,
            end: 93,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // Defined inside a conditional DO block, assigned only there, read outside
    // it: the read sees the default value whenever the block was skipped.
    ParityFixture {
        name: "block_var_used_outside",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE ok AS LOGICAL NO-UNDO.\nIF ok THEN DO:\n    DEFINE VARIABLE tally AS INTEGER NO-UNDO.\n    tally = 1.\nEND.\nMESSAGE tally.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0005",
            severity: Severity::Info,
            source: DiagnosticSource::Lint,
            start: 74,
            end: 79,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // Written once, never read: LINT0006's half of the split, reported at the
    // write site rather than the declaration.
    ParityFixture {
        name: "assigned_but_never_read",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE deadOne AS INTEGER NO-UNDO.\ndeadOne = 7.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0006",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 44,
            end: 51,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // Error recovery: the parse error is reported *and* the lint pass still runs
    // over the recovered tree. The formatter refuses a parse-dirty file, which is
    // also this table's refusal case — a `Bail`, since declining to format a file
    // that does not parse is correct behavior and not an oxabl defect.
    ParityFixture {
        name: "parse_error",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE leftAlone AS INTEGER NO-UNDO.\n@ @ @\nMESSAGE \"after\".\n",
        diagnostics: &[
            ExpectedDiagnostic {
                code: "PARSE001",
                severity: Severity::Error,
                source: DiagnosticSource::Parse,
                start: 46,
                end: 47,
            },
            ExpectedDiagnostic {
                code: "LINT0002",
                severity: Severity::Warning,
                source: DiagnosticSource::Lint,
                start: 16,
                end: 25,
            },
        ],
        format: ExpectedFormat::Refused(NotFormattedKind::Bail),
        needs: &[],
        edges: &[],
    },
    // Multi-byte text ahead of the finding, on both the preceding line and the
    // finding's own line. Every other fixture is pure ASCII, which made byte
    // offsets and character offsets numerically identical and so left the suite's
    // stated fear — byte-versus-UTF-16 confusion — never actually exercised. Here
    // the two disagree: line 2 begins at byte offset 23 but character offset 19,
    // and the span starts at 1-based byte column 33 where a 1-based character
    // column would say 31 (that is `NON_ASCII_CHARACTER_COLUMN`, which is 0-based,
    // plus one — the two constants keep the conventions their clients use). A client
    // that counted characters where it should count bytes now produces a wrong
    // *byte span* and fails the shared comparison, and the per-client rendered
    // positions are checked where they are each derived.
    ParityFixture {
        name: NON_ASCII_FIXTURE,
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "/* café — naïve */\n/* ¡señor! */ DEFINE VARIABLE unusedTwo AS INTEGER NO-UNDO.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0002",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 55,
            end: 64,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    ParityFixture {
        name: "clean",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "MESSAGE \"hello\".\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[],
    },
    // Lint-clean, format-dirty: the drift channel on its own.
    ParityFixture {
        name: "format_drift",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "DO:\nMESSAGE \"x\".\nEND.\n",
        diagnostics: &[],
        format: ExpectedFormat::Reformatted("DO:\n    MESSAGE \"x\".\nEND.\n"),
        needs: &[],
        edges: &[],
    },
    // The loud unresolvable-include warning. Needs include resolution, which is
    // to say the preprocessor: with it off the `{missing.i}` is never attempted
    // and the file is clean.
    ParityFixture {
        name: "unresolvable_include",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "{missing.i}\nMESSAGE \"hello\".\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "PREPROC007",
            severity: Severity::Warning,
            source: DiagnosticSource::Preproc,
            start: 0,
            end: 11,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        // The include is unresolvable by design, so its edge is a gap either way —
        // and a gap is what the row exists to make visible rather than absent.
        edges: &[EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
            via: "direct_include",
            name: "missing.i",
            reason: "absent_from_workspace",
        })],
    },
    // A nested unresolvable include. The root names `defs/mid.i`, which exists;
    // the include *it* names does not. The symbols that include would have
    // declared are elided exactly as a root-origin failure elides them, so the
    // explanation has to reach this root's reader too.
    //
    // This row carries no resolutions deliberately, and that is the assertion:
    // withholding `defs/mid.i` makes the root's own `{defs/mid.i}` unresolvable
    // and reports PREPROC007 over the same bytes, so the two answers are equal.
    // A nested failure that went unreported would break that equality by
    // dropping the warning only on the arm where the intermediate resolves.
    ParityFixture {
        name: NESTED_UNRESOLVABLE_INCLUDE_FIXTURE,
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "defs/mid.i",
            source: "{defs/nowhere.i}\n",
        }],
        resolutions: &[
            // Supplying `defs/mid.i` resolves the root's include, and yet no
            // client gets louder or quieter for it: withheld, the root's own
            // `{defs/mid.i}` is the unresolvable one; supplied, the failure
            // moves one level down and is re-anchored on the same bytes. That
            // agreed silence is the fix — before it, supplying the sibling
            // silently dropped the warning.
            CrossFileResolution {
                name: "{defs/mid.i}",
                effect: CrossFileEffect::ResolvedSilently,
            },
            // Nothing supplied declares this name either way, so the finding
            // that reports it stands on both arms.
            CrossFileResolution {
                name: "v-gone",
                effect: CrossFileEffect::Unresolvable,
            },
        ],
        source: "{defs/mid.i}\nMESSAGE v-gone.\n",
        diagnostics: &[
            // Anchored on the root's own include site, not on a span inside
            // `defs/mid.i` that this file's reader cannot see.
            ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 0,
                end: 12,
            },
            // The cascade the warning explains. These findings are correct ABL
            // and stay; the bug was ever showing them without the explanation.
            ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 21,
                end: 27,
            },
        ],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[],
    },
    // Real nested includes: the root names `defs/mid.i` itself and reaches
    // `defs/base.i` through it, which is the distinction a rebuild set turns on.
    // Withheld, the direct include becomes a gap and the transitive one is never
    // reached at all — nothing names it once the file that named it is gone.
    ParityFixture {
        name: "edges_nested_include",
        root_file: "main.p",
        siblings: &[
            SiblingFile {
                path: "defs/mid.i",
                source: "{defs/base.i}\n",
            },
            SiblingFile {
                path: "defs/base.i",
                source: "DEFINE VARIABLE v-base AS INTEGER NO-UNDO.\n",
            },
        ],
        resolutions: &[
            CrossFileResolution {
                name: "{defs/mid.i}",
                // Withheld, the include is loud: PREPROC007 says the symbols it
                // declares cannot be checked.
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "PREPROC007",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Preproc,
                    start: 0,
                    end: 12,
                }),
            },
            CrossFileResolution {
                name: "v-base",
                // And the symbol the include would have declared is undefined.
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 21,
                    end: 27,
                }),
            },
        ],
        source: "{defs/mid.i}\nMESSAGE v-base.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "defs/mid.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "defs/mid.i",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
                via: "transitive_include",
                target: "defs/base.i",
            }),
        ],
    },
    // A literal `RUN` target, and the file whose `DEFINE NEW SHARED` the root's
    // `DEFINE SHARED` consumes. The `RUN` comes first on purpose: a `SHARED` name
    // maps onto no path, so the producer link can only be found among files the run
    // has already indexed, and nothing pulls one in unless something runs it.
    ParityFixture {
        name: "edges_program_and_shared_producer",
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "producer.p",
            source: "DEFINE NEW SHARED VARIABLE v-site AS CHARACTER NO-UNDO.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "RUN producer.p",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 4,
                end: 14,
            }),
        }],
        source: "RUN producer.p.\n\
                 DEFINE SHARED VARIABLE v-site AS CHARACTER NO-UNDO.\n\
                 MESSAGE v-site.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        // A withheld `RUN` target is a gap. A `SHARED` producer is different: its
        // name maps onto no path, so a miss leaves no row behind and the edge is
        // simply gone.
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "program",
                    target: "producer.p",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "program",
                    name: "producer.p",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
                via: "shared_producer",
                target: "v-site",
            }),
        ],
    },
    // --- Cross-file rows (R7) ---------------------------------------------
    //
    // The parent class below supplies the inherited call. Withheld, the parent
    // is reported as missing, and the call is unknowable rather than undefined.
    ParityFixture {
        name: "cross_file_inheritance",
        root_file: "orders/child.cls",
        siblings: &[SiblingFile {
            path: "orders/calc-base.cls",
            source: CALC_BASE,
        }],
        resolutions: &[
            CrossFileResolution {
                name: "calc-total",
                effect: CrossFileEffect::ResolvedSilently,
            },
            class_miss("orders.calc-base", 28, 44),
        ],
        source: "CLASS orders.child INHERITS orders.calc-base:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n        \
                 v-total = calc-total().\n        \
                 MESSAGE v-total.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.calc-base",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.calc-base",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A `USING` import of a sibling class, then that class as a declared type, a
    // `NEW` target, and a member-call receiver. Every one of those resolves
    // through the index, and the row is still silent — but for a reason worth
    // stating precisely, since the class *does* type as itself now: the declared
    // type and the `NEW` name are the same class, so the assignment is legal, and
    // the member call is a `MESSAGE` item, which no rule judges. So the shared
    // claim is an agreed silence over correct code — four clients resolve the
    // import and not one of them invents a finding out of it. The row below is the
    // one that pins the opposite direction.
    ParityFixture {
        name: "cross_file_using",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/calc-base.cls",
            source: CALC_BASE,
        }],
        // All three spellings are observable in the diagnostic channel: the
        // `USING`, the declared type and the `NEW` each name a class, and with
        // the sibling withheld each one is a name no configured path supplies.
        resolutions: &[
            CrossFileResolution {
                name: "USING orders.calc-base",
                effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 6,
                    end: 22,
                }),
            },
            CrossFileResolution {
                name: "AS CLASS orders.calc-base",
                effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 56,
                    end: 72,
                }),
            },
            CrossFileResolution {
                name: "NEW orders.calc-base()",
                effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 91,
                    end: 113,
                }),
            },
        ],
        source: "USING orders.calc-base.\n\
                 DEFINE VARIABLE v-calc AS CLASS orders.calc-base NO-UNDO.\n\
                 v-calc = NEW orders.calc-base().\n\
                 MESSAGE v-calc:calc-total().\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        // Every site that names the class records its lookup, so withholding the
        // sibling turns the edge into a gap rather than a silence.
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.calc-base",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.calc-base",
                reason: "absent_from_workspace",
            },
        }],
    },
    // The class is named *only* by an `AS CLASS` declaration. Supplying the
    // sibling resolves the declaration's type and the member call through it, and
    // both halves are silent. Withheld, the declared type is a name no configured
    // path supplies and is reported at the type name.
    ParityFixture {
        name: "cross_file_declared_type",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/calc-base.cls",
            source: CALC_BASE,
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 32,
                end: 48,
            }),
        }],
        source: "DEFINE VARIABLE v-calc AS CLASS orders.calc-base NO-UNDO.\n\
                 MESSAGE v-calc:calc-total().\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        // The declared type is a class-naming site, so withheld it is also a gap
        // in the edge set.
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.calc-base",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.calc-base",
                reason: "absent_from_workspace",
            },
        }],
    },
    // The direction cross-file resolution could not produce until an inherited
    // member's declared type reached the type lattice: supplying the sibling makes
    // a finding **appear**. Withheld, `calc-total()` resolves to nothing and there
    // is no type to compare, so the row is clean; supplied, the parent's declared
    // `INTEGER` is assigned into a `LOGICAL` and every client must say so — same
    // code, same severity, same byte span in the root buffer.
    ParityFixture {
        name: "cross_file_judged_type",
        root_file: "orders/mismatch.cls",
        siblings: &[SiblingFile {
            path: "orders/calc-base.cls",
            source: CALC_BASE,
        }],
        // With the sibling withheld the call is unknowable and has no type; with
        // it supplied the call is typed and the mismatch appears. A resolver that
        // resolved without typing would miss the finding.
        resolutions: &[
            CrossFileResolution {
                name: "calc-total",
                effect: CrossFileEffect::Judged(ExpectedDiagnostic {
                    code: "LINT0004",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Lint,
                    start: 141,
                    end: 147,
                }),
            },
            class_miss("orders.calc-base", 31, 47),
        ],
        source: "CLASS orders.mismatch INHERITS orders.calc-base:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-flag AS LOGICAL NO-UNDO.\n        \
                 v-flag = calc-total().\n        \
                 MESSAGE v-flag.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0004",
            severity: Severity::Warning,
            source: DiagnosticSource::Lint,
            start: 141,
            end: 147,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.calc-base",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.calc-base",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A `RUN` whose target is a runtime string. The named file *is* supplied, so
    // a client tempted to guess has something to guess at — and the correct
    // answer is that nobody links it, because the name is not statically
    // knowable. Silence derived from unknowability, on all four legs.
    ParityFixture {
        name: "cross_file_dynamic_run",
        root_file: "dispatch.p",
        siblings: &[SiblingFile {
            path: "init-globals.p",
            source: "DEFINE NEW SHARED VARIABLE v-site-code AS CHARACTER NO-UNDO.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "VALUE(v-program)",
            effect: CrossFileEffect::Unknowable,
        }],
        source: "DEFINE VARIABLE v-program AS CHARACTER NO-UNDO.\n\
                 v-program = \"init-globals.p\".\n\
                 RUN VALUE(v-program).\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        // Supplying the file it happens to name changes nothing: the gap is the
        // target being computed, not the file being absent.
        edges: &[EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
            via: "program",
            name: "VALUE(...)",
            reason: "unknowable",
        })],
    },
    // A parent no supplied file declares. A sibling *is* supplied — a different
    // class in the same package — and must not be taken for the parent. The
    // parent is reported, and the inherited call is unknowable, not undefined.
    ParityFixture {
        name: "cross_file_absent_parent",
        root_file: "orders/orphan.cls",
        siblings: &[SiblingFile {
            path: "orders/calc-base.cls",
            source: CALC_BASE,
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.no-such-base",
            effect: CrossFileEffect::UnresolvableSearched(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 29,
                end: 48,
            }),
        }],
        source: "CLASS orders.orphan INHERITS orders.no-such-base:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n        \
                 v-total = calc-total().\n        \
                 MESSAGE v-total.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0001",
            severity: Severity::Error,
            source: DiagnosticSource::Lint,
            start: 29,
            end: 48,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        // No supplied file declares the parent, so the gap stands either way. A
        // resolver reaching for a plausible-looking neighbour would show up here.
        edges: &[EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
            via: "class",
            name: "orders.no-such-base",
            reason: "absent_from_workspace",
        })],
    },
    // Include references with whitespace inside the braces, beside a tight one.
    // The AVM accepts all three spellings, so all three must be edges; withheld,
    // each is a gap and a loud warning rather than a silence.
    ParityFixture {
        name: "edges_spaced_include_references",
        root_file: "main.p",
        siblings: &[
            SiblingFile {
                path: "a.i",
                source: "DEFINE VARIABLE v-a AS INTEGER NO-UNDO.\n",
            },
            SiblingFile {
                path: "b.i",
                source: "DEFINE VARIABLE v-b AS INTEGER NO-UNDO.\n",
            },
            SiblingFile {
                path: "c.i",
                source: "DEFINE VARIABLE v-c AS CHARACTER NO-UNDO INITIAL \"{1}\".\n",
            },
        ],
        resolutions: &[
            CrossFileResolution {
                name: "{ a.i }",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "PREPROC007",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Preproc,
                    start: 0,
                    end: 7,
                }),
            },
            CrossFileResolution {
                name: "{b.i}",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "PREPROC007",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Preproc,
                    start: 8,
                    end: 13,
                }),
            },
            CrossFileResolution {
                name: "{ c.i \"X\"}",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "PREPROC007",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Preproc,
                    start: 14,
                    end: 24,
                }),
            },
            CrossFileResolution {
                name: "v-a",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 33,
                    end: 36,
                }),
            },
            CrossFileResolution {
                name: "v-b",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 37,
                    end: 40,
                }),
            },
            CrossFileResolution {
                name: "v-c",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 41,
                    end: 44,
                }),
            },
        ],
        source: "{ a.i }\n{b.i}\n{ c.i \"X\"}\nMESSAGE v-a v-b v-c.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "a.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "a.i",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "b.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "b.i",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "c.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "c.i",
                    reason: "absent_from_workspace",
                },
            },
        ],
    },
    // An include reference that never closes. The text stays in the expansion and
    // fails to parse, but the file still reads as naming an include: a gap, not
    // a file that includes nothing.
    ParityFixture {
        name: "unterminated_include_reference",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "{ gone.i \"X\"\nMESSAGE \"hello\".\n",
        diagnostics: &[
            ExpectedDiagnostic {
                code: "PREPROC008",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 0,
                end: 1,
            },
            ExpectedDiagnostic {
                code: "PARSE001",
                severity: Severity::Error,
                source: DiagnosticSource::Parse,
                start: 0,
                end: 30,
            },
        ],
        format: ExpectedFormat::Refused(NotFormattedKind::Bail),
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
            via: "direct_include",
            name: "gone.i",
            reason: "unknowable",
        })],
    },
    // The AVM's predefined environment names decide which include a branch
    // names. The canonical environment is a 64-bit Unix batch compile with a TTY
    // window system, so the `&IF` takes `a.i`, `c.i` and `d.i` and never names
    // `b.i`. `b.i` is planted anyway: a wrong branch would show up as an edge to
    // it rather than hiding behind a file that happens to be absent.
    ParityFixture {
        name: "edges_predefined_environment_branches",
        root_file: "main.p",
        siblings: &[
            SiblingFile {
                path: "a.i",
                source: "/* unix */\n",
            },
            SiblingFile {
                path: "b.i",
                source: "/* not unix */\n",
            },
            SiblingFile {
                path: "c.i",
                source: "/* tty */\n",
            },
            SiblingFile {
                path: "d.i",
                source: "/* batch */\n",
            },
        ],
        resolutions: &[
            CrossFileResolution {
                name: "{a.i}",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "PREPROC007",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Preproc,
                    start: 30,
                    end: 35,
                }),
            },
            CrossFileResolution {
                name: "{c.i}",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "PREPROC007",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Preproc,
                    start: 92,
                    end: 97,
                }),
            },
            CrossFileResolution {
                name: "{d.i}",
                effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                    code: "PREPROC007",
                    severity: Severity::Warning,
                    source: DiagnosticSource::Preproc,
                    start: 139,
                    end: 144,
                }),
            },
        ],
        source: "&IF \"{&OPSYS}\" = \"UNIX\" &THEN\n{a.i}\n&ELSE\n{b.i}\n&ENDIF\n\
                 &IF \"{&WINDOW-SYSTEM}\" = \"TTY\" &THEN\n{c.i}\n&ENDIF\n\
                 &IF \"{&BATCH-MODE}\" = \"yes\" &THEN\n{d.i}\n&ENDIF\n",
        diagnostics: &[],
        format: ExpectedFormat::Reformatted(
            "&IF \"{&OPSYS}\" = \"UNIX\" &THEN\n    {a.i}\n&ELSE\n    {b.i}\n&ENDIF\n\
             &IF \"{&WINDOW-SYSTEM}\" = \"TTY\" &THEN\n    {c.i}\n&ENDIF\n\
             &IF \"{&BATCH-MODE}\" = \"yes\" &THEN\n    {d.i}\n&ENDIF\n",
        ),
        needs: &[Capability::IncludeResolution],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "a.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "a.i",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "c.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "c.i",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "d.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "d.i",
                    reason: "absent_from_workspace",
                },
            },
        ],
    },
    // A predefined name the environment does not state. `PROVERSION` has no
    // default, so the condition cannot be decided and must say so rather than
    // quietly taking the branch an empty string selects.
    ParityFixture {
        name: "predefined_name_without_a_value",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "&IF \"{&PROVERSION}\" >= \"12\" &THEN\n    {a.i}\n&ENDIF\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "PREPROC009",
            severity: Severity::Warning,
            source: DiagnosticSource::Preproc,
            start: 0,
            end: 34,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[],
    },
    // An include that an *included* file names and nothing supplies, beside one
    // the root names itself. Both are gaps, and the nested one must be a row of
    // its own: a diagnostic alone leaves the edge set looking complete.
    ParityFixture {
        name: "edges_nested_unresolved_include",
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "a.i",
            source: "{missing.i}\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "{a.i}",
            // Withheld, the root's own `{a.i}` is the unresolvable one; supplied,
            // the failure moves one level down and is re-anchored on the same
            // bytes.
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "{a.i}\n{gone.i}\nMESSAGE 1.\n",
        diagnostics: &[
            ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 0,
                end: 5,
            },
            ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 6,
                end: 14,
            },
        ],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "direct_include",
                    target: "a.i",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "direct_include",
                    name: "a.i",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "gone.i",
                reason: "absent_from_workspace",
            }),
            EdgeExpectation::UnresolvedOnlyWithSiblings(ExpectedUnresolvedEdge {
                via: "transitive_include",
                name: "missing.i",
                reason: "absent_from_workspace",
            }),
        ],
    },
    // The three `RUN` outcomes that used to leave no trace: a target nothing
    // supplies, a target computed at run time, and (supplied) the one that links.
    ParityFixture {
        name: "edges_run_outcomes",
        root_file: "runs.p",
        siblings: &[SiblingFile {
            path: "sub.p",
            source: "MESSAGE 1.\n",
        }],
        resolutions: &[
            CrossFileResolution {
                name: "RUN sub.p",
                effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 4,
                    end: 9,
                }),
            },
            CrossFileResolution {
                name: "RUN nothere.p",
                effect: CrossFileEffect::Unresolvable,
            },
            CrossFileResolution {
                name: "VALUE(\"x\" + \".p\")",
                effect: CrossFileEffect::Unknowable,
            },
        ],
        source: "RUN sub.p.\nRUN nothere.p.\nRUN VALUE(\"x\" + \".p\").\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0001",
            severity: Severity::Error,
            source: DiagnosticSource::Lint,
            start: 15,
            end: 24,
        }],
        format: ExpectedFormat::Unchanged,
        // A miss is only a fact about the workspace where a path was searched.
        needs: &[Capability::IncludeResolution],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "program",
                    target: "sub.p",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "program",
                    name: "sub.p",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
                via: "program",
                name: "nothere.p",
                reason: "absent_from_workspace",
            }),
            EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
                via: "program",
                name: "VALUE(...)",
                reason: "unknowable",
            }),
        ],
    },
    // A located `RUN` target oxabl cannot parse on its own: an `&IF` that cuts
    // across a block, with an include the file's own text cannot expand. The file
    // is found, so it is a dependency whatever could be extracted from it.
    ParityFixture {
        name: "edges_run_target_needs_its_preprocessor",
        root_file: "run.p",
        siblings: &[SiblingFile {
            path: "sub.p",
            source: "&IF DEFINED(x) = 0 &THEN\nDO:\n&ENDIF\n  {nothere.i}\n  MESSAGE 1.\nEND.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "RUN sub.p",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 4,
                end: 9,
            }),
        }],
        source: "RUN sub.p.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::LocatedButUnusable {
            edge: ExpectedEdge {
                via: "program",
                target: "sub.p",
            },
            row: ExpectedUnresolvedEdge {
                via: "program",
                name: "sub.p",
                reason: "present_but_unusable",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "program",
                name: "sub.p",
                reason: "absent_from_workspace",
            },
        }],
    },
    // The same for a target that is not ABL text at all, which is what an
    // encrypted program looks like to a reader that cannot decrypt it.
    ParityFixture {
        name: "edges_run_target_is_not_readable_abl",
        root_file: "run.p",
        siblings: &[SiblingFile {
            path: "enc.p",
            source: "\u{1}\u{2}\u{3} 0x9f 0x00 ((( %%% .\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "RUN enc.p",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 4,
                end: 9,
            }),
        }],
        source: "RUN enc.p.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::LocatedButUnusable {
            edge: ExpectedEdge {
                via: "program",
                target: "enc.p",
            },
            row: ExpectedUnresolvedEdge {
                via: "program",
                name: "enc.p",
                reason: "present_but_unusable",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "program",
                name: "enc.p",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A `RUN` written without an extension resolves like the one written with it.
    // Withheld, the bare name leaves no row: it may be an internal procedure or a
    // super procedure that oxabl does not model, and it is never a compile input.
    ParityFixture {
        name: "edges_run_without_extension",
        root_file: "noext.p",
        siblings: &[SiblingFile {
            path: "sub2.p",
            source: "MESSAGE 1.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "RUN sub2.p",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 14,
                end: 20,
            }),
        }],
        source: "RUN sub2.\nRUN sub2.p.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[
            EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
                via: "program",
                target: "sub2",
            }),
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "program",
                    target: "sub2.p",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "program",
                    name: "sub2.p",
                    reason: "absent_from_workspace",
                },
            },
        ],
    },
    // A parse that recovered an error. The `RUN` after it still links, and the set
    // says it cannot be trusted to be everything.
    ParityFixture {
        name: "edges_recovered_parse",
        root_file: "broken.p",
        siblings: &[SiblingFile {
            path: "sub.p",
            source: "MESSAGE 1.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "RUN sub.p",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 4,
                end: 9,
            }),
        }],
        source: "RUN sub.p.\n@ @ @\nMESSAGE 1.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "PARSE001",
            severity: Severity::Error,
            source: DiagnosticSource::Parse,
            start: 11,
            end: 12,
        }],
        format: ExpectedFormat::Refused(NotFormattedKind::Bail),
        needs: &[],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "program",
                target: "sub.p",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "program",
                name: "sub.p",
                reason: "absent_from_workspace",
            },
        }],
    },
    // --- Class-naming sites ------------------------------------------------
    //
    // Each row names a sibling class in exactly one way. Before every such site
    // recorded its lookup, only a member access or a supertype walk did, so all of
    // these were silent with the sibling withheld.

    // A static member access on a package-qualified class, the commonest way a
    // file names a class. The receiver parses as a field access, so a miss is only
    // reported under a loaded schema, where `table.field` is told apart.
    class_site_row! {
        name: "class_site_static_receiver",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/tax-util.cls",
            source: TAX_UTIL,
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.tax-util",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "DEFINE VARIABLE v-rate AS INTEGER NO-UNDO.\n\
                 v-rate = orders.tax-util:rate().\n\
                 MESSAGE v-rate.\n",
        diagnostics: &[],
        needs: &[Capability::Schema],
        target: "orders.tax-util",
        withheld: "orders.tax-util",
    },
    // A static receiver written as a short name a wildcard `USING` imports. A
    // wildcard cannot say which package was meant, so the gap keeps the short name.
    class_site_row! {
        name: "class_site_static_receiver_using",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/tax-util.cls",
            source: TAX_UTIL,
        }],
        resolutions: &[CrossFileResolution {
            name: "tax-util",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "USING orders.*.\n\
                 DEFINE VARIABLE v-rate AS INTEGER NO-UNDO.\n\
                 v-rate = tax-util:rate().\n\
                 MESSAGE v-rate.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.tax-util",
        withheld: "tax-util",
    },
    // A short name no `USING` matches is tried as a class in the unnamed package,
    // at the root of a search path. Withheld it is silence, not a gap: with no
    // `USING` to import it, an unresolved bare receiver is far more often a name
    // the scope model does not see than a missing class.
    ParityFixture {
        name: "class_site_top_level_class",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "session-state.cls",
            source: SESSION_STATE,
        }],
        resolutions: &[CrossFileResolution {
            name: "session-state",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "DEFINE VARIABLE v-id AS INTEGER NO-UNDO.\n\
                 v-id = session-state:current-id().\n\
                 MESSAGE v-id.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
            via: "class",
            target: "session-state",
        })],
    },
    // A parameter's declared type.
    class_site_row! {
        name: "class_site_parameter_type",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 33,
                end: 49,
            }),
        }],
        source: "DEFINE INPUT PARAMETER p-calc AS orders.calc-base NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(p-calc).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A method's return type.
    class_site_row! {
        name: "class_site_method_return_type",
        root_file: "orders/maker.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 38,
                end: 54,
            }),
        }],
        source: "CLASS orders.maker:\n    \
                 METHOD PUBLIC orders.calc-base make-calc():\n        \
                 RETURN ?.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A user-defined function's return type.
    class_site_row! {
        name: "class_site_function_return_type",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 27,
                end: 43,
            }),
        }],
        source: "FUNCTION make-calc RETURNS orders.calc-base ():\n    \
                 RETURN ?.\nEND FUNCTION.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // The parameter type of a function prototype. A `FORWARD` is also covered by
    // the definition that follows it; `IN SUPER` has none.
    class_site_row! {
        name: "class_site_prototype_param_forward",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 51,
                end: 67,
            }),
        }],
        source: "FUNCTION use-calc RETURNS LOGICAL (INPUT p-calc AS orders.calc-base) FORWARD.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    class_site_row! {
        name: "class_site_prototype_param_in_super",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 51,
                end: 67,
            }),
        }],
        source: "FUNCTION use-calc RETURNS LOGICAL (INPUT p-calc AS orders.calc-base) IN SUPER.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // The type argument of a generic class. The generic class itself is shipped
    // and gives no row.
    class_site_row! {
        name: "class_site_generic_argument_type",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 59,
                end: 75,
            }),
        }],
        source: "DEFINE INPUT PARAMETER p-list AS Progress.Collections.List<orders.calc-base> NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(p-list).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    class_site_row! {
        name: "class_site_generic_argument_new",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 93,
                end: 109,
            }),
        }],
        source: "DEFINE VARIABLE v-obj AS Progress.Lang.Object NO-UNDO.\n\
                 v-obj = NEW Progress.Collections.List<orders.calc-base>().\n\
                 MESSAGE VALID-OBJECT(v-obj).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A property's declared type.
    class_site_row! {
        name: "class_site_property_type",
        root_file: "orders/holder.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 56,
                end: 72,
            }),
        }],
        source: "CLASS orders.holder:\n    \
                 DEFINE PUBLIC PROPERTY calc AS orders.calc-base NO-UNDO\n        \
                 GET.\n    \
                 SET.\nEND CLASS.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A temp-table field `AS CLASS`.
    class_site_row! {
        name: "class_site_temp_table_field",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 60,
                end: 76,
            }),
        }],
        source: "DEFINE TEMP-TABLE tt-calc NO-UNDO\n    \
                 FIELD f-calc AS CLASS orders.calc-base.\n\
                 FIND FIRST tt-calc NO-ERROR.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A `NEW` that is the only mention, into a variable typed by a shipped class.
    // The shipped class gives no row either way.
    class_site_row! {
        name: "class_site_new_only",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "NEW orders.calc-base()",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 63,
                end: 85,
            }),
        }],
        source: "DEFINE VARIABLE v-obj AS Progress.Lang.Object NO-UNDO.\n\
                 v-obj = NEW orders.calc-base().\n\
                 MESSAGE VALID-OBJECT(v-obj).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A declared type written as the short name an explicit `USING` imports. The
    // import says which class is meant, so the gap carries the qualified name.
    class_site_row! {
        name: "class_site_using_short_name",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "USING orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 6,
                end: 22,
            }),
        },
        CrossFileResolution {
            name: "AS calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 50,
                end: 59,
            }),
        }],
        source: "USING orders.calc-base.\n\
                 DEFINE VARIABLE v-calc AS calc-base NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-calc).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A bare `INHERITS`: no inherited member is used, so no chain walk runs, and
    // the header is the only mention.
    class_site_row! {
        name: "class_site_bare_inherits",
        root_file: "orders/child.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[class_miss("orders.calc-base", 28, 44)],
        source: "CLASS orders.child INHERITS orders.calc-base:\nEND CLASS.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A parent named by the short name the header's own `USING` imports. The chain
    // walk asks about the qualified name, so the inherited call resolves.
    class_site_row! {
        name: "class_site_inherits_using",
        root_file: "orders/child.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[class_miss("calc-base", 44, 53), CrossFileResolution {
            name: "calc-total",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "USING orders.*.\n\
                 CLASS orders.child INHERITS calc-base:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n        \
                 v-total = calc-total().\n        \
                 MESSAGE v-total.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "calc-base",
    },
    // An `IMPLEMENTS`.
    class_site_row! {
        name: "class_site_implements",
        root_file: "orders/calc-impl.cls",
        siblings: &[SiblingFile {
            path: "orders/i-calc.cls",
            source: I_CALC,
        }],
        resolutions: &[class_miss("orders.i-calc", 34, 47)],
        source: "CLASS orders.calc-impl IMPLEMENTS orders.i-calc:\n    \
                 METHOD PUBLIC INTEGER calc-total():\n        \
                 RETURN 1.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.i-calc",
        withheld: "orders.i-calc",
    },
    // The type operand of `CAST`.
    class_site_row! {
        name: "class_site_cast",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[class_miss("orders.calc-base", 88, 104)],
        source: "DEFINE VARIABLE v-obj AS Progress.Lang.Object NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(CAST(v-obj, orders.calc-base)).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // The type operand of `TYPE-OF`.
    class_site_row! {
        name: "class_site_type_of",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[class_miss("orders.calc-base", 78, 94)],
        source: "DEFINE VARIABLE v-obj AS Progress.Lang.Object NO-UNDO.\n\
                 MESSAGE TYPE-OF(v-obj, orders.calc-base).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // The type operand of `GET-CLASS`.
    class_site_row! {
        name: "class_site_get_class",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[class_miss("orders.calc-base", 31, 47)],
        source: "MESSAGE VALID-OBJECT(GET-CLASS(orders.calc-base)).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A `CATCH` variable's type.
    class_site_row! {
        name: "class_site_catch_type",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/calc-error.cls",
            source: CALC_ERROR,
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.calc-error",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 60,
                end: 77,
            }),
        }],
        source: "DO ON ERROR UNDO, THROW:\n    \
                 MESSAGE 1.\n    \
                 CATCH e-calc AS orders.calc-error:\n        \
                 MESSAGE VALID-OBJECT(e-calc).\n    \
                 END CATCH.\nEND.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-error",
        withheld: "orders.calc-error",
    },
    // A class site whose class is located and cannot be parsed: an edge to the
    // file and a row saying what is missing, as the chain walk reports it.
    ParityFixture {
        name: "class_site_unusable_class",
        root_file: "report.p",
        siblings: BROKEN_CLASS_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.broken",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 25,
                end: 38,
            }),
        }],
        source: "DEFINE VARIABLE v-obj AS orders.broken NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-obj).\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::LocatedButUnusable {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.broken",
            },
            row: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.broken",
                reason: "present_but_unusable",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.broken",
                reason: "absent_from_workspace",
            },
        }],
    },
    // The same through a wildcard import: the located file is the import's
    // qualified name, and that is the name both the edge and the row carry.
    ParityFixture {
        name: "class_site_unusable_class_using",
        root_file: "report.p",
        siblings: BROKEN_CLASS_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "broken",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "USING orders.*.\n\
                 MESSAGE broken:describe().\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::LocatedButUnusable {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.broken",
            },
            row: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.broken",
                reason: "present_but_unusable",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "broken",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A subclass of a shipped class that uses an inherited member. The chain walk
    // asks about the shipped parent and the index cannot supply it, but no
    // workspace could, so it is no gap: the row's one claim is the workspace class.
    class_site_row! {
        name: "class_site_shipped_parent",
        root_file: "orders/my-error.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 124,
                end: 140,
            }),
        }],
        source: "CLASS orders.my-error INHERITS Progress.Lang.AppError:\n    \
                 METHOD PUBLIC VOID raise-it():\n        \
                 DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n        \
                 MESSAGE VALID-OBJECT(v-calc).\n        \
                 AddMessage(\"x\", 1).\n    \
                 END METHOD.\nEND CLASS.\n",
        // The inherited call resolves to the built-in member, which returns
        // nothing: no finding.
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // --- Class-naming sites inside exits ------------------------------------
    //
    // The expression after `THROW` or `RETURN ERROR` is an ordinary expression,
    // and a `NEW` in it names a class like any other.

    // `UNDO, THROW` with a thrown object.
    class_site_row! {
        name: "class_site_undo_throw_new",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/calc-error.cls",
            source: CALC_ERROR,
        }],
        resolutions: &[CrossFileResolution {
            name: "NEW orders.calc-error()",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 74,
                end: 103,
            }),
        }],
        source: "DEFINE VARIABLE v-flag AS LOGICAL NO-UNDO.\n\
                 IF v-flag THEN\n    \
                 UNDO, THROW NEW orders.calc-error(\"x\", 1).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-error",
        withheld: "orders.calc-error",
    },
    // A bare `THROW`.
    class_site_row! {
        name: "class_site_throw_new",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/calc-error.cls",
            source: CALC_ERROR,
        }],
        resolutions: &[CrossFileResolution {
            name: "NEW orders.calc-error()",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 6,
                end: 35,
            }),
        }],
        source: "THROW NEW orders.calc-error(\"x\", 1).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-error",
        withheld: "orders.calc-error",
    },
    // `RETURN ERROR` with an error object.
    class_site_row! {
        name: "class_site_return_error_new",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/calc-error.cls",
            source: CALC_ERROR,
        }],
        resolutions: &[CrossFileResolution {
            name: "NEW orders.calc-error()",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 36,
                end: 65,
            }),
        }],
        source: "PROCEDURE fail-it:\n    \
                 RETURN ERROR NEW orders.calc-error(\"x\", 1).\n\
                 END PROCEDURE.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-error",
        withheld: "orders.calc-error",
    },
    // `UNDO, RETURN ERROR` with an error object.
    class_site_row! {
        name: "class_site_undo_return_error_new",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/calc-error.cls",
            source: CALC_ERROR,
        }],
        resolutions: &[CrossFileResolution {
            name: "NEW orders.calc-error()",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 81,
                end: 110,
            }),
        }],
        source: "DEFINE VARIABLE v-flag AS LOGICAL NO-UNDO.\n\
                 IF v-flag THEN\n    \
                 UNDO, RETURN ERROR NEW orders.calc-error(\"x\", 1).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-error",
        withheld: "orders.calc-error",
    },
    // A static receiver whose class name is a keyword (`COLOR`), so the dotted
    // name is not made of plain identifiers.
    class_site_row! {
        name: "class_site_keyword_segment_receiver",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/color.cls",
            source: COLOR_UTIL,
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.color",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "DEFINE VARIABLE v-rate AS INTEGER NO-UNDO.\n\
                 v-rate = orders.color:rate().\n\
                 MESSAGE v-rate.\n",
        diagnostics: &[],
        needs: &[Capability::Schema],
        target: "orders.color",
        withheld: "orders.color",
    },
    // --- `RUN` targets bounded at their own text ----------------------------
    //
    // A target ends at whitespace, a comment, `(`, or the next statement. Before
    // that, each of these swallowed what followed it into the name, so the lookup
    // asked for a file nobody wrote.

    // A path target followed by `PERSISTENT SET`.
    run_target_row! {
        name: "edges_run_path_persistent_set",
        sibling: "util/export.p",
        resolutions: &[CrossFileResolution {
            name: "RUN util/export",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "DEFINE VARIABLE h-proc AS HANDLE NO-UNDO.\n\
                 RUN util/export PERSISTENT SET h-proc (1).\n\
                 MESSAGE VALID-HANDLE(h-proc).\n",
        target: "util/export",
        withheld: "util/export",
        reason: "external",
    },
    // A target split over lines.
    run_target_row! {
        name: "edges_run_multiline_target",
        sibling: "util/export.p",
        resolutions: &[CrossFileResolution {
            name: "RUN util/export",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "DEFINE VARIABLE h-proc AS HANDLE NO-UNDO.\n\
                 RUN util/export\n    \
                 PERSISTENT\n    \
                 SET h-proc.\n\
                 MESSAGE VALID-HANDLE(h-proc).\n",
        target: "util/export",
        withheld: "util/export",
        reason: "external",
    },
    // A block comment after the target.
    run_target_row! {
        name: "edges_run_target_block_comment",
        sibling: "sub2.p",
        resolutions: &[CrossFileResolution {
            name: "RUN sub2",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "RUN sub2 /* note */.\n",
        target: "sub2",
    },
    // A line comment after the target.
    run_target_row! {
        name: "edges_run_target_line_comment",
        sibling: "sub2.p",
        resolutions: &[CrossFileResolution {
            name: "RUN sub2",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "RUN sub2 // note\n.\n",
        target: "sub2",
    },
    // A comment after a target that has an extension.
    run_target_row! {
        name: "edges_run_target_extension_comment",
        sibling: "sub2.p",
        resolutions: &[CrossFileResolution {
            name: "RUN sub2.p",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 4,
                end: 10,
            }),
        }],
        source: "RUN sub2.p /* note */.\n",
        target: "sub2.p",
        withheld: "sub2.p",
        reason: "absent_from_workspace",
    },
    // A one-letter variable on the next line is not an extension.
    run_target_row! {
        name: "edges_run_target_next_statement",
        sibling: "sub2.p",
        resolutions: &[CrossFileResolution {
            name: "RUN sub2",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
                 RUN sub2.\n\
                 i = 1.\n\
                 MESSAGE i.\n",
        target: "sub2",
    },
    // A class declared with an `ENUM`. The file declares the type, so it is a usable
    // class: an edge and no row, at the declaration and at a static member access.
    class_site_row! {
        name: "class_site_enum",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/shade.cls",
            source: "ENUM orders.shade:\n    DEFINE ENUM light dark.\nEND ENUM.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.shade",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 27,
                end: 39,
            }),
        }],
        source: "DEFINE VARIABLE v-shade AS orders.shade NO-UNDO.\n\
                 v-shade = orders.shade:dark.\n\
                 MESSAGE v-shade.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.shade",
        withheld: "orders.shade",
    },
    // A class whose header is built from the file's own `&GLOBAL-DEFINE`. The raw
    // text does not parse; the file's own directives are enough to read the header.
    class_site_row! {
        name: "class_site_directive_built_class",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/built.cls",
            source: "&GLOBAL-DEFINE fullName orders.built\nCLASS {&fullName}:\nEND CLASS.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.built",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 27,
                end: 39,
            }),
        }],
        source: "DEFINE VARIABLE v-built AS orders.built NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-built).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.built",
        withheld: "orders.built",
    },
    // Three `RUN`s that nothing supplies. A bare name is an internal procedure of a
    // running program and leaves no row. A path without an extension and a named
    // file with one are file references and do.
    ParityFixture {
        name: "edges_run_unsupplied_targets",
        root_file: "runs.p",
        siblings: &[SiblingFile {
            path: "lib/real.p",
            source: "MESSAGE 1.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "RUN lib/real.p",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 53,
                end: 63,
            }),
        }],
        source: "RUN getdata.\nRUN lib/getdata.\nRUN lib/nothere.p.\nRUN lib/real.p.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0001",
            severity: Severity::Error,
            source: DiagnosticSource::Lint,
            start: 34,
            end: 47,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "program",
                    target: "lib/real.p",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "program",
                    name: "lib/real.p",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
                via: "program",
                name: "lib/getdata",
                reason: "external",
            }),
            EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
                via: "program",
                name: "lib/nothere.p",
                reason: "absent_from_workspace",
            }),
        ],
    },
    // --- Unmodelled statements and the same-line frame phrase --------------
    //
    // A statement the parser recognizes but does not model has no expressions to
    // walk, so a class it names reached neither an edge nor a row.

    // A static member access inside `PUT`. Withheld, the dotted receiver cannot be
    // told from a table field, so it is no row; the set says so instead.
    ParityFixture {
        name: "edges_put_static_receiver",
        root_file: "report.p",
        siblings: &[SiblingFile {
            path: "orders/tax-util.cls",
            source: TAX_UTIL,
        }],
        resolutions: &[CrossFileResolution {
            name: "orders.tax-util",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "PUT UNFORMATTED orders.tax-util:rate() SKIP.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
            via: "class",
            target: "orders.tax-util",
        })],
    },
    // A constructor inside `ACCUMULATE` is a class and nothing else, so a miss is
    // a gap and, as the statement is modelled, an undefined class.
    class_site_row! {
        name: "class_site_accumulate_new",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "NEW orders.calc-base()",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 11,
                end: 33,
            }),
        }],
        source: "ACCUMULATE NEW orders.calc-base():calc-total() (TOTAL).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // The unmodelled statement names something no lookup can attribute, beside a
    // class that resolves. The one edge is no reason to call the set complete.
    ParityFixture {
        name: "edges_unmodelled_statement_unattributed",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 26,
                end: 42,
            }),
        }],
        source: "DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-calc).\n\
                 UNDERLINE mystery.helper:run().\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.calc-base",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.calc-base",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A handle is not a class: the receiver is a variable and a keyword, and the
    // statement carries no gap.
    ParityFixture {
        name: "edges_put_handle_receivers_are_no_gap",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 26,
                end: 42,
            }),
        }],
        source: "DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n\
                 DEFINE VARIABLE h-widget AS HANDLE NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-calc).\n\
                 PUT UNFORMATTED h-widget:name SESSION:date-format SKIP.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.calc-base",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.calc-base",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A statement on the same line after `WITH FRAME x.` was swallowed into the
    // frame phrase, so the class it names left no trace.
    class_site_row! {
           name: "class_site_after_same_line_frame_phrase",
           root_file: "report.p",
           siblings: &[SiblingFile {
               path: "orders/tax-util.cls",
               source: TAX_UTIL,
           }],
           resolutions: &[CrossFileResolution {
               name: "NEW orders.tax-util()",
    effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic { code: "LINT0001", severity: Severity::Error, source: DiagnosticSource::Lint, start: 86, end: 107 }),
           }],
           source: "DEFINE VARIABLE v-rate AS INTEGER NO-UNDO.\n\
                    DISPLAY v-rate WITH FRAME f-rate. v-rate = NEW orders.tax-util():rate().\n",
           diagnostics: &[],
           needs: &[],
           target: "orders.tax-util",
           withheld: "orders.tax-util",
       },
    // --- Text the preprocessor loses ------------------------------------------

    // A branch decided on a predefined name with no value. The `&IF` is taken or
    // not on a guess, so the set cannot say `a.i` is no dependency.
    ParityFixture {
        name: "edges_valueless_predefined_branch",
        root_file: "main.p",
        siblings: &[
            SiblingFile {
                path: "a.i",
                source: "/* gated */\n",
            },
            SiblingFile {
                path: "b.i",
                source: "/* plain */\n",
            },
        ],
        resolutions: &[CrossFileResolution {
            name: "{b.i}",
            effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 51,
                end: 56,
            }),
        }],
        source: "&IF \"{&PROVERSION}\" BEGINS \"12\" &THEN\n{a.i}\n&ENDIF\n{b.i}\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "PREPROC009",
            severity: Severity::Warning,
            source: DiagnosticSource::Preproc,
            start: 0,
            end: 38,
        }],
        format: ExpectedFormat::Reformatted(
            "&IF \"{&PROVERSION}\" BEGINS \"12\" &THEN\n    {a.i}\n&ENDIF\n{b.i}\n",
        ),
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "direct_include",
                target: "b.i",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "b.i",
                reason: "absent_from_workspace",
            },
        }],
    },
    // An `&IF` that never closes: the rest of the file hangs on a branch with no
    // end.
    ParityFixture {
        name: "edges_unclosed_conditional",
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "a.i",
            source: "/* gated */\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "{a.i}",
            effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 15,
                end: 20,
            }),
        }],
        source: "&IF TRUE &THEN\n{a.i}\nMESSAGE 1.\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "PREPROC002",
            severity: Severity::Warning,
            source: DiagnosticSource::Preproc,
            start: 0,
            end: 32,
        }],
        format: ExpectedFormat::Refused(NotFormattedKind::Bail),
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "direct_include",
                target: "a.i",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "a.i",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A define whose value is an include reference includes the file where the
    // define is referenced.
    ParityFixture {
        name: "edges_include_through_define",
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "a.i",
            source: "MESSAGE 1.\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "{&INC}",
            effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 25,
                end: 31,
            }),
        }],
        source: "&SCOPED-DEFINE INC {a.i}\n{&INC}\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "direct_include",
                target: "a.i",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "a.i",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A `~}` in an include argument does not close the reference, as in the
    // compiler. A plain `}` closes it, also inside quotes.
    ParityFixture {
        name: "edges_quoted_brace_in_include_argument",
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "a.i",
            source: "MESSAGE \"{1}\".\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "{a.i}",
            effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 0,
                end: 10,
            }),
        }],
        source: "{a.i \"~}\"}\nMESSAGE 2.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "direct_include",
                target: "a.i",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "a.i",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A `}` inside quotes ends the include reference, as in the compiler, and the
    // text after it is source text: here the rest of a string.
    ParityFixture {
        name: "edges_quoted_brace_ends_the_include_reference",
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "a.i",
            source: "/* {1} */",
        }],
        resolutions: &[CrossFileResolution {
            name: "{a.i \"}",
            effect: CrossFileEffect::Resolved(ExpectedDiagnostic {
                code: "PREPROC007",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 8,
                end: 15,
            }),
        }],
        source: "MESSAGE {a.i \"}\"x\".\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "direct_include",
                target: "a.i",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "a.i",
                reason: "absent_from_workspace",
            },
        }],
    },
    // An unterminated reference whose file exists is still an edge to that file,
    // and the row says only that the reference is unknowable.
    ParityFixture {
        name: "edges_unterminated_include_of_located_file",
        root_file: "main.p",
        siblings: &[SiblingFile {
            path: "a.i",
            source: "/* plain */\n",
        }],
        resolutions: &[CrossFileResolution {
            name: "{a.i",
            effect: CrossFileEffect::ResolvedSilently,
        }],
        source: "{ a.i \"X\"\nMESSAGE \"hello\".\n",
        diagnostics: &[
            ExpectedDiagnostic {
                code: "PREPROC008",
                severity: Severity::Warning,
                source: DiagnosticSource::Preproc,
                start: 0,
                end: 1,
            },
            ExpectedDiagnostic {
                code: "PARSE001",
                severity: Severity::Error,
                source: DiagnosticSource::Parse,
                start: 0,
                end: 27,
            },
        ],
        format: ExpectedFormat::Refused(NotFormattedKind::Bail),
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::LocatedButUnusable {
            edge: ExpectedEdge {
                via: "direct_include",
                target: "a.i",
            },
            row: ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "a.i",
                reason: "unknowable",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "direct_include",
                name: "a.i",
                reason: "unknowable",
            },
        }],
    },
    // Two spellings of one class whose file name carries capitals. AVM fact
    // (OpenEdge 12.8, Linux; `orders/Price-Rule.cls` declares
    // `CLASS orders.Price-Rule`): `AS orders.Price-Rule` then `AS
    // orders.price-rule` compiles and runs, because the later spelling is
    // answered from the type already loaded. So the later, wrong-case spelling
    // gives no finding when the siblings are supplied. With the siblings
    // withheld, no class is loaded and both spellings are misses.
    class_site_row! {
        name: "class_site_mixed_spellings_miss_last",
        root_file: "report.p",
        siblings: PRICE_RULE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.Price-Rule",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 27,
                end: 44,
            }),
        }, CrossFileResolution {
            name: "orders.price-rule",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 81,
                end: 98,
            }),
        }],
        source: "DEFINE VARIABLE v-exact AS orders.Price-Rule NO-UNDO.\n\
                 DEFINE VARIABLE v-mixed AS orders.price-rule NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-exact) VALID-OBJECT(v-mixed).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.price-rule",
        withheld: "orders.price-rule",
    },
    // The same two spellings in the other order. AVM fact (same setup): `AS
    // orders.price-rule` first, then `AS orders.Price-Rule`, fails with error
    // 5638 on the first line, and the wrong-case spelling alone fails with 5638
    // too. The first spelling is a finding with and without the siblings; the
    // exact one after it resolves.
    class_site_row! {
        name: "class_site_mixed_spellings_miss_first",
        root_file: "report.p",
        siblings: PRICE_RULE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.Price-Rule",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 81,
                end: 98,
            }),
        }, CrossFileResolution {
            name: "orders.price-rule",
            effect: CrossFileEffect::UnresolvableSearched(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 27,
                end: 44,
            }),
        }],
        source: "DEFINE VARIABLE v-mixed AS orders.price-rule NO-UNDO.\n\
                 DEFINE VARIABLE v-exact AS orders.Price-Rule NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-exact) VALID-OBJECT(v-mixed).\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "LINT0001",
            severity: Severity::Error,
            source: DiagnosticSource::Lint,
            start: 27,
            end: 44,
        }],
        needs: &[],
        target: "orders.price-rule",
        withheld: "orders.price-rule",
    },
    // An ancestor the chain walk links, named again in a case the file system
    // rejects. The compile has loaded the ancestor before the body, so the later
    // spelling is answered from it, as in `class_site_mixed_spellings_miss_last`
    // (measured there, not for an inherited class). Withheld, nothing is loaded
    // and the spelling is a miss.
    ParityFixture {
        name: "class_site_chain_walk_mixed_spelling",
        root_file: "orders/my-calc.cls",
        siblings: PRICE_RULE_CHAIN_SIBLINGS,
        resolutions: &[
            class_miss("orders.calc-mid", 30, 45),
            CrossFileResolution {
                name: "rule-total",
                effect: CrossFileEffect::ResolvedSilently,
            },
            CrossFileResolution {
                name: "orders.price-rule",
                effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                    code: "LINT0001",
                    severity: Severity::Error,
                    source: DiagnosticSource::Lint,
                    start: 136,
                    end: 153,
                }),
            },
        ],
        source: "CLASS orders.my-calc INHERITS orders.calc-mid:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 rule-total().\n        \
                 DEFINE VARIABLE v-rule AS orders.price-rule NO-UNDO.\n        \
                 MESSAGE VALID-OBJECT(v-rule).\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "class",
                    target: "orders.calc-mid",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.calc-mid",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "class",
                    target: "orders.price-rule",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.price-rule",
                    reason: "absent_from_workspace",
                },
            },
        ],
    },
    // Bare names of the `Progress.Lang` classes, which the AVM imports into every
    // file. None is a workspace class, so none is a gap; the one real class in the
    // file is still claimed exactly.
    class_site_row! {
        name: "class_site_implicit_lang_import",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 117,
                end: 133,
            }),
        }],
        source: "DEFINE INPUT PARAMETER p-err AS AppError NO-UNDO.\n\
                 DEFINE VARIABLE v-obj AS Object NO-UNDO.\n\
                 DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n\
                 DO ON ERROR UNDO, THROW:\n    \
                 v-obj = NEW Object().\n    \
                 CATCH e-sys AS SysError:\n        \
                 MESSAGE VALID-OBJECT(e-sys) VALID-OBJECT(p-err) VALID-OBJECT(v-calc).\n    \
                 END CATCH.\nEND.\n\
                 MESSAGE VALID-OBJECT(v-obj).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A bare `Progress.Lang` parent. The chain walk asks about it under its
    // qualified name, which is shipped and so gives no row.
    class_site_row! {
        name: "class_site_implicit_lang_parent",
        root_file: "orders/my-error.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 110,
                end: 126,
            }),
        }],
        source: "CLASS orders.my-error INHERITS AppError:\n    \
                 METHOD PUBLIC VOID raise-it():\n        \
                 DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n        \
                 MESSAGE VALID-OBJECT(v-calc).\n        \
                 AddMessage(\"x\", 1).\n    \
                 END METHOD.\nEND CLASS.\n",
        // As for the qualified spelling: the inherited call resolves, and nothing is reported.
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // Receivers that are database objects, not classes, under a loaded schema: a
    // table with a field that is not there, a database-qualified table, and a
    // frame-qualified widget.
    ParityFixture {
        name: "class_site_receiver_schema_names",
        root_file: "report.p",
        siblings: &[],
        resolutions: &[],
        source: "DEFINE VARIABLE h-obj AS HANDLE NO-UNDO.\n\
                 FORM Customer.Name WITH FRAME f-cust.\n\
                 MESSAGE Customer.Nme:LABEL.\n\
                 MESSAGE sports.Customer:AVAILABLE.\n\
                 h-obj = f-cust.Name:HANDLE.\n\
                 MESSAGE h-obj.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::Schema],
        edges: &[EdgeExpectation::Always(ExpectedEdge {
            via: "schema_table",
            target: "customer",
        })],
    },
    // Receivers that name a query, a frame or a buffer the scope model does not
    // hold, in a file whose `USING` would let a class be named. The parser drops
    // the keyword in front of each, so only the text still says what it is. The
    // one real class is claimed exactly, so a row for any receiver fails the row.
    class_site_row! {
        name: "class_site_receiver_keyword_objects",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 83,
                end: 99,
            }),
        }],
        source: "USING orders.*.\n\
                 DEFINE VARIABLE h-obj AS HANDLE NO-UNDO.\n\
                 DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n\
                 DEFINE QUERY q-cust FOR cust-tab.\n\
                 h-obj = QUERY q-cust:HANDLE.\n\
                 h-obj = FRAME f-main:HANDLE.\n\
                 h-obj = BUFFER b-new:HANDLE.\n\
                 MESSAGE h-obj VALID-OBJECT(v-calc).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A name the class does not declare, in a class whose parent the workspace
    // holds but oxabl cannot read. The name is most likely one of the parent's
    // members, so it is no missing class; the parent itself is claimed.
    ParityFixture {
        name: "class_site_receiver_inherited_from_unusable_parent",
        root_file: "orders/my-child.cls",
        siblings: BROKEN_CLASS_SIBLING,
        resolutions: &[class_miss("orders.broken", 47, 60)],
        source: "USING orders.*.\n\
                 CLASS orders.my-child INHERITS orders.broken:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 v-inherited:describe().\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::LocatedButUnusable {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.broken",
            },
            row: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.broken",
                reason: "present_but_unusable",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.broken",
                reason: "absent_from_workspace",
            },
        }],
    },
    // Built-in types the parser reads as class names: abbreviations the lexer has
    // no entry for, and a keyword where `AS CLASS` found no name.
    class_site_row! {
        name: "class_site_builtin_type_names",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 150,
                end: 166,
            }),
        }],
        source: "DEFINE VARIABLE v-char AS cha NO-UNDO.\n\
                 DEFINE VARIABLE v-widget AS WIDGET NO-UNDO.\n\
                 DEFINE VARIABLE v-none AS CLASS NO-UNDO.\n\
                 DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n\
                 MESSAGE v-char v-widget v-none VALID-OBJECT(v-calc).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // A type whose name merely starts like a long type keyword is a class, not a
    // built-in: `Hand` abbreviates nothing.
    class_site_row! {
        name: "class_site_declared_type_not_abbreviation",
        root_file: "report.p",
        siblings: HAND_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.hand",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 42,
                end: 46,
            }),
        }],
        source: "USING orders.*.\n\
                 DEFINE VARIABLE v-hand AS Hand NO-UNDO.\n\
                 MESSAGE VALID-OBJECT(v-hand).\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.hand",
        withheld: "hand",
    },
    // A frame or query receiver in an unmodelled statement is no class, so the
    // edge set stays complete beside the one class that resolves.
    ParityFixture {
        name: "edges_put_widget_receivers_are_no_gap",
        root_file: "report.p",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 26,
                end: 42,
            }),
        }],
        source: "DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n\
                 DEFINE FRAME f-main WITH 1 DOWN.\n\
                 DEFINE QUERY q-cust FOR cust-tab.\n\
                 MESSAGE VALID-OBJECT(v-calc).\n\
                 PUT UNFORMATTED FRAME f-main:TITLE SKIP.\n\
                 PUT UNFORMATTED QUERY q-cust:NUM-RESULTS SKIP.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[EdgeExpectation::ResolvedWithSiblings {
            edge: ExpectedEdge {
                via: "class",
                target: "orders.calc-base",
            },
            withheld: ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.calc-base",
                reason: "absent_from_workspace",
            },
        }],
    },
    // A missing dotted receiver in a class under a shipped parent is still a gap,
    // and so is one under a parent oxabl cannot read: ABL reaches an inherited
    // member with a bare name, never a dotted one.
    ParityFixture {
        name: "class_site_dotted_receiver_shipped_parent",
        root_file: "orders/my-error.cls",
        siblings: &[],
        resolutions: &[],
        source: "USING orders.*.\n\
                 CLASS orders.my-error INHERITS Progress.Lang.AppError:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-num AS INTEGER NO-UNDO.\n        \
                 v-num = orders.gone:rate().\n        \
                 MESSAGE v-num.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::Schema],
        edges: &[EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
            via: "class",
            name: "orders.gone",
            reason: "absent_from_workspace",
        })],
    },
    // A bare missing receiver under a shipped parent: the shipped surface is not
    // the workspace's, so the name is a missing class.
    ParityFixture {
        name: "class_site_bare_receiver_shipped_parent",
        root_file: "orders/my-error.cls",
        siblings: &[],
        resolutions: &[],
        source: "USING orders.*.\n\
                 CLASS orders.my-error INHERITS Progress.Lang.AppError:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-num AS INTEGER NO-UNDO.\n        \
                 v-num = gone:rate().\n        \
                 MESSAGE v-num.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::Schema],
        edges: &[EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
            via: "class",
            name: "gone",
            reason: "absent_from_workspace",
        })],
    },
    ParityFixture {
        name: "class_site_dotted_receiver_unusable_parent",
        root_file: "orders/my-child.cls",
        siblings: BROKEN_CLASS_SIBLING,
        resolutions: &[class_miss("orders.broken", 47, 60)],
        source: "USING orders.*.\n\
                 CLASS orders.my-child INHERITS orders.broken:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-num AS INTEGER NO-UNDO.\n        \
                 v-num = orders.gone:rate().\n        \
                 MESSAGE v-num.\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::Schema],
        edges: &[
            EdgeExpectation::LocatedButUnusable {
                edge: ExpectedEdge {
                    via: "class",
                    target: "orders.broken",
                },
                row: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.broken",
                    reason: "present_but_unusable",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.broken",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
                via: "class",
                name: "orders.gone",
                reason: "absent_from_workspace",
            }),
        ],
    },
    // A define whose value names an include nothing supplies. The root writes the
    // substitution, so the gap is its own, as when the file is found.
    ParityFixture {
        name: "edges_unresolved_include_through_define",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "&SCOPED-DEFINE INC {gone.i}\n{&INC}\n",
        diagnostics: &[ExpectedDiagnostic {
            code: "PREPROC007",
            severity: Severity::Warning,
            source: DiagnosticSource::Preproc,
            start: 28,
            end: 34,
        }],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::IncludeResolution],
        edges: &[EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
            via: "direct_include",
            name: "gone.i",
            reason: "absent_from_workspace",
        })],
    },
    // A grandparent the parent names bare under its own wildcard `USING`. The
    // child's imports could not find it, so the walk once recorded a row under the
    // bare name and the real file was no edge. The call to the grandparent's
    // method resolves, and the receiver that no class supplies is a row, which
    // the false row had silenced.
    ParityFixture {
        name: "class_chain_grandparent_wildcard_using",
        root_file: "orders/my-child.cls",
        siblings: CHAIN_WILDCARD_SIBLINGS,
        resolutions: CHAIN_BASE_TOTAL,
        source: CHAIN_CHILD,
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: CHAIN_EDGES,
    },
    // The same grandparent through an explicit `USING` in the parent.
    ParityFixture {
        name: "class_chain_grandparent_explicit_using",
        root_file: "orders/my-child.cls",
        siblings: CHAIN_EXPLICIT_SIBLINGS,
        resolutions: CHAIN_BASE_TOTAL,
        source: CHAIN_CHILD,
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: CHAIN_EDGES,
    },
    // A parent that implements an interface its own `USING` names.
    ParityFixture {
        name: "class_chain_parent_implements_through_using",
        root_file: "orders/my-child.cls",
        siblings: &[
            SiblingFile {
                path: "orders/calc-mid.cls",
                source: "USING rules.*.\nCLASS orders.calc-mid IMPLEMENTS i-price:\nEND CLASS.\n",
            },
            SiblingFile {
                path: "rules/i-price.cls",
                source: "INTERFACE rules.i-price:\n    \
                         METHOD PUBLIC INTEGER base-total().\nEND INTERFACE.\n",
            },
        ],
        resolutions: &[
            class_miss("orders.calc-mid", 47, 62),
            CrossFileResolution {
                name: "rules.i-price",
                effect: CrossFileEffect::ResolvedSilently,
            },
        ],
        source: CHAIN_RECEIVER_CHILD,
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "class",
                    target: "orders.calc-mid",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.calc-mid",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
                via: "class",
                target: "rules.i-price",
            }),
            EdgeExpectation::UnresolvedOnlyWithSiblings(ExpectedUnresolvedEdge {
                via: "class",
                name: "gone",
                reason: "absent_from_workspace",
            }),
        ],
    },
    // A grandparent that no file supplies is a gap under the qualified name the
    // parent's `USING` gives it, not under the bare name no file has.
    ParityFixture {
        name: "class_chain_grandparent_absent_explicit_using",
        root_file: "orders/my-child.cls",
        siblings: &[SiblingFile {
            path: "orders/calc-mid.cls",
            source: "USING rules.price-base.\n\
                     CLASS orders.calc-mid INHERITS price-base:\nEND CLASS.\n",
        }],
        resolutions: &[
            class_miss("orders.calc-mid", 47, 62),
            CrossFileResolution {
                name: "rules.price-base",
                effect: CrossFileEffect::Unresolvable,
            },
        ],
        source: "USING orders.*.\n\
                 CLASS orders.my-child INHERITS orders.calc-mid:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 base-total().\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "class",
                    target: "orders.calc-mid",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.calc-mid",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::UnresolvedOnlyWithSiblings(ExpectedUnresolvedEdge {
                via: "class",
                name: "rules.price-base",
                reason: "absent_from_workspace",
            }),
        ],
    },
    // A parent whose imports may come from an include the index cannot find:
    // what its own parent is cannot be told, so it is unknowable, not absent.
    ParityFixture {
        name: "class_chain_parent_imports_in_include",
        root_file: "orders/my-child.cls",
        siblings: &[SiblingFile {
            path: "orders/calc-mid.cls",
            source: "{rules/usings.i}\nCLASS orders.calc-mid INHERITS price-base:\nEND CLASS.\n",
        }],
        resolutions: &[
            class_miss("orders.calc-mid", 47, 62),
            CrossFileResolution {
                name: "price-base",
                effect: CrossFileEffect::Unresolvable,
            },
        ],
        source: CHAIN_RECEIVER_CHILD,
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "class",
                    target: "orders.calc-mid",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.calc-mid",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::UnresolvedOnlyWithSiblings(ExpectedUnresolvedEdge {
                via: "class",
                name: "price-base",
                reason: "unknowable",
            }),
        ],
    },
    // A shipped parent named bare under a shipped wildcard `USING` is the AVM's to
    // supply, so the walk records no gap for it.
    class_site_row! {
        name: "class_chain_shipped_parent_through_wildcard",
        root_file: "orders/my-handler.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: &[CrossFileResolution {
            name: "orders.calc-base",
            effect: CrossFileEffect::ResolvedFromWorkspaceMiss(ExpectedDiagnostic {
                code: "LINT0001",
                severity: Severity::Error,
                source: DiagnosticSource::Lint,
                start: 134,
                end: 150,
            }),
        }],
        source: "USING OpenEdge.Web.*.\n\
                 CLASS orders.my-handler INHERITS WebHandler:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n        \
                 MESSAGE VALID-OBJECT(v-calc).\n        \
                 Gone:Foo().\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        needs: &[],
        target: "orders.calc-base",
        withheld: "orders.calc-base",
    },
    // The same name one level up: a workspace parent whose own parent is shipped.
    // The receiver no class supplies stays a row, because a shipped class is no
    // workspace type the index failed to read.
    ParityFixture {
        name: "class_chain_shipped_grandparent_through_wildcard",
        root_file: "orders/my-child.cls",
        siblings: &[SiblingFile {
            path: "orders/calc-mid.cls",
            source: "USING OpenEdge.Web.*.\nCLASS orders.calc-mid INHERITS WebHandler:\nEND CLASS.\n",
        }],
        resolutions: &[class_miss("orders.calc-mid", 47, 62)],
        source: CHAIN_RECEIVER_CHILD,
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: CHAIN_SHIPPED_EDGES,
    },
    // And a `Progress.Lang` parent, which no `USING` is needed for.
    ParityFixture {
        name: "class_chain_implicit_lang_grandparent",
        root_file: "orders/my-child.cls",
        siblings: &[SiblingFile {
            path: "orders/calc-mid.cls",
            source: "CLASS orders.calc-mid INHERITS AppError:\nEND CLASS.\n",
        }],
        resolutions: &[class_miss("orders.calc-mid", 47, 62)],
        source: CHAIN_RECEIVER_CHILD,
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: CHAIN_SHIPPED_EDGES,
    },
    // A parent that a .NET assembly supplies is no workspace gap either. The
    // receiver no class supplies is a row, as under a shipped parent.
    ParityFixture {
        name: "class_chain_assembly_parent",
        root_file: "orders/my-gauge.cls",
        siblings: CALC_BASE_SIBLING,
        resolutions: SILENT,
        source: "USING Dotnet.Gauge FROM ASSEMBLY.\n\
                 USING orders.*.\n\
                 CLASS orders.my-gauge INHERITS Gauge:\n    \
                 METHOD PUBLIC VOID run-it():\n        \
                 DEFINE VARIABLE v-calc AS orders.calc-base NO-UNDO.\n        \
                 MESSAGE VALID-OBJECT(v-calc).\n        \
                 Gone:Foo().\n    \
                 END METHOD.\nEND CLASS.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[],
        edges: &[
            EdgeExpectation::ResolvedWithSiblings {
                edge: ExpectedEdge {
                    via: "class",
                    target: "orders.calc-base",
                },
                withheld: ExpectedUnresolvedEdge {
                    via: "class",
                    name: "orders.calc-base",
                    reason: "absent_from_workspace",
                },
            },
            EdgeExpectation::AlwaysUnresolved(ExpectedUnresolvedEdge {
                via: "class",
                name: "gone",
                reason: "absent_from_workspace",
            }),
        ],
    },
    // Statements that name a schema table only as a record, never through a
    // field: each depends on its table as surely as a field access does. One
    // table per form, so a form that loses its edge fails the row.
    ParityFixture {
        name: "edges_record_only_tables",
        root_file: "main.p",
        siblings: &[],
        resolutions: &[],
        source: "FIND FIRST _File NO-LOCK.\n\
                 FIND LAST _Field NO-LOCK NO-ERROR.\n\
                 CREATE _User.\n\
                 DELETE _Sequence.\n\
                 RELEASE _Db.\n\
                 VALIDATE _View.\n\
                 DEFINE QUERY q-area FOR _Area.\n\
                 OPEN QUERY q-area FOR EACH _AreaExtent NO-LOCK.\n\
                 DEFINE TEMP-TABLE tt-index NO-UNDO LIKE _Index.\n\
                 DEFINE VARIABLE v-seq LIKE _Codepage._Codepage-Name NO-UNDO.\n\
                 FOR EACH _File-Trig NO-LOCK, EACH _Field-Trig NO-LOCK:\n\
                 END.\n\
                 DO FOR _Collation:\n\
                 END.\n\
                 FIND FIRST _Index-Field OF _StorageObject NO-LOCK NO-ERROR.\n\
                 EXPORT _Word-rule.\n\
                 MESSAGE v-seq.\n",
        diagnostics: &[],
        format: ExpectedFormat::Unchanged,
        needs: &[Capability::Schema],
        edges: &[
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_area",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_areaextent",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_codepage",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_collation",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_db",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_field",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_field-trig",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_file",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_file-trig",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_index",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_index-field",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_sequence",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_storageobject",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_user",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_view",
            }),
            EdgeExpectation::Always(ExpectedEdge {
                via: "schema_table",
                target: "_word-rule",
            }),
        ],
    },
];

/// The rows whose edge set must report itself degraded, and for what. Every other
/// row that claims an edge set must report it complete, so a degradation that
/// leaks onto a clean file fails the suite as surely as one that goes missing.
const DEGRADED_FIXTURES: &[(&str, Degraded)] = &[
    // The reasons with the siblings supplied, then withheld.
    (
        "unresolvable_include",
        Degraded(&["unresolved_include"], &["unresolved_include"]),
    ),
    (
        "edges_nested_unresolved_include",
        Degraded(&["unresolved_include"], &["unresolved_include"]),
    ),
    // Withholding the intermediate include makes the root's own include the gap.
    (
        "edges_nested_include",
        Degraded(&[], &["unresolved_include"]),
    ),
    (
        "unterminated_include_reference",
        Degraded(
            &["parse_recovered", "unresolved_include"],
            &["parse_recovered", "unresolved_include"],
        ),
    ),
    (
        "edges_spaced_include_references",
        Degraded(&[], &["unresolved_include"]),
    ),
    (
        "edges_predefined_environment_branches",
        Degraded(&[], &["unresolved_include"]),
    ),
    (
        "edges_recovered_parse",
        Degraded(&["parse_recovered"], &["parse_recovered"]),
    ),
    (
        "edges_unmodelled_statement_unattributed",
        Degraded(&["unmodelled_statement"], &["unmodelled_statement"]),
    ),
    (
        "edges_valueless_predefined_branch",
        Degraded(
            &["preprocessor_loss"],
            &["unresolved_include", "preprocessor_loss"],
        ),
    ),
    (
        "edges_unclosed_conditional",
        Degraded(
            &["preprocessor_loss"],
            &["unresolved_include", "preprocessor_loss"],
        ),
    ),
    (
        "edges_include_through_define",
        Degraded(&[], &["unresolved_include"]),
    ),
    (
        "edges_unresolved_include_through_define",
        Degraded(&["unresolved_include"], &["unresolved_include"]),
    ),
    (
        "edges_quoted_brace_in_include_argument",
        Degraded(&[], &["unresolved_include"]),
    ),
    (
        "edges_quoted_brace_ends_the_include_reference",
        Degraded(&[], &["unresolved_include"]),
    ),
    (
        "edges_unterminated_include_of_located_file",
        Degraded(
            &["parse_recovered", "unresolved_include"],
            &["parse_recovered", "unresolved_include"],
        ),
    ),
];

/// The degraded reasons a row expects, with its siblings supplied and withheld.
struct Degraded(&'static [&'static str], &'static [&'static str]);

/// The parent class two cross-file rows resolve to: one public method with a
/// return type, and nothing else. Synthetic.
const CALC_BASE: &str = "CLASS orders.calc-base:\n    \
                         METHOD PUBLIC INTEGER calc-total():\n        \
                         RETURN 0.\n    \
                         END METHOD.\nEND CLASS.\n";

/// A class whose name starts like a built-in type keyword.
const HAND_SIBLING: &[SiblingFile] = &[SiblingFile {
    path: "orders/hand.cls",
    source: "CLASS orders.hand:\nEND CLASS.\n",
}];

/// A class whose only member is static, named through a static member access.
const TAX_UTIL: &str = "CLASS orders.tax-util:\n    \
                        METHOD PUBLIC STATIC INTEGER rate():\n        \
                        RETURN 2.\n    \
                        END METHOD.\nEND CLASS.\n";

/// A class in the unnamed package, at the root of the search path.
const SESSION_STATE: &str = "CLASS session-state:\n    \
                             METHOD PUBLIC STATIC INTEGER current-id():\n        \
                             RETURN 1.\n    \
                             END METHOD.\nEND CLASS.\n";

/// A class whose name is a keyword, with one static member.
const COLOR_UTIL: &str = "CLASS orders.color:\n    \
                          METHOD PUBLIC STATIC INTEGER rate():\n        \
                          RETURN 2.\n    \
                          END METHOD.\nEND CLASS.\n";

/// An interface with one method, for the `IMPLEMENTS` row.
const I_CALC: &str = "INTERFACE orders.i-calc:\n    \
                      METHOD PUBLIC INTEGER calc-total().\nEND INTERFACE.\n";

/// A workspace error class, for the `CATCH` row. Its own parent is shipped.
const CALC_ERROR: &str = "CLASS orders.calc-error INHERITS Progress.Lang.AppError:\nEND CLASS.\n";

/// A class whose file name carries capitals. A case-sensitive file system finds
/// it only for the exact spelling of its name; the folded spelling misses.
const PRICE_RULE: &str = "CLASS orders.Price-Rule:\n    \
                          METHOD PUBLIC INTEGER rule-total():\n        \
                          RETURN 0.\n    \
                          END METHOD.\nEND CLASS.\n";

const PRICE_RULE_SIBLING: &[SiblingFile] = &[SiblingFile {
    path: "orders/Price-Rule.cls",
    source: PRICE_RULE,
}];

/// A class that inherits the one above, and that one: a chain of two.
const PRICE_RULE_CHAIN_SIBLINGS: &[SiblingFile] = &[
    SiblingFile {
        path: "orders/calc-mid.cls",
        source: "CLASS orders.calc-mid INHERITS orders.Price-Rule:\nEND CLASS.\n",
    },
    SiblingFile {
        path: "orders/Price-Rule.cls",
        source: PRICE_RULE,
    },
];

/// A class file that is located and cannot be parsed.
const BROKEN_CLASS_SIBLING: &[SiblingFile] = &[SiblingFile {
    path: "orders/broken.cls",
    source: "\u{1}\u{2}\u{3} 0x9f 0x00 ((( %%% .\n",
}];

/// A child of `orders.calc-mid` that calls a method only the grandparent
/// declares, and names a receiver no class supplies.
const CHAIN_CHILD: &str = "USING orders.*.\n\
                           CLASS orders.my-child INHERITS orders.calc-mid:\n    \
                           METHOD PUBLIC VOID run-it():\n        \
                           base-total().\n        \
                           Gone:Foo().\n    \
                           END METHOD.\nEND CLASS.\n";

/// `CHAIN_CHILD` without the call, for a parent whose chain has no method to find.
const CHAIN_RECEIVER_CHILD: &str = "USING orders.*.\n\
                                    CLASS orders.my-child INHERITS orders.calc-mid:\n    \
                                    METHOD PUBLIC VOID run-it():\n        \
                                    Gone:Foo().\n    \
                                    END METHOD.\nEND CLASS.\n";

/// The grandparent `CHAIN_CHILD` reaches through `orders.calc-mid`.
const RULES_PRICE_BASE: SiblingFile = SiblingFile {
    path: "rules/price-base.cls",
    source: "CLASS rules.price-base:\n    \
             METHOD PUBLIC INTEGER base-total():\n        \
             RETURN 0.\n    \
             END METHOD.\nEND CLASS.\n",
};

const CHAIN_WILDCARD_SIBLINGS: &[SiblingFile] = &[
    SiblingFile {
        path: "orders/calc-mid.cls",
        source: "USING rules.*.\nCLASS orders.calc-mid INHERITS price-base:\nEND CLASS.\n",
    },
    RULES_PRICE_BASE,
];

const CHAIN_EXPLICIT_SIBLINGS: &[SiblingFile] = &[
    SiblingFile {
        path: "orders/calc-mid.cls",
        source: "USING rules.price-base.\n\
                 CLASS orders.calc-mid INHERITS price-base:\nEND CLASS.\n",
    },
    RULES_PRICE_BASE,
];

/// The call `CHAIN_CHILD` makes resolves once the grandparent is found, and is
/// unknowable while the parent is unread.
const CHAIN_BASE_TOTAL: &[CrossFileResolution] = &[
    CrossFileResolution {
        name: "base-total",
        effect: CrossFileEffect::ResolvedSilently,
    },
    class_miss("orders.calc-mid", 47, 62),
];

/// What `CHAIN_CHILD` claims over a parent that reaches the grandparent: the
/// parent and the grandparent, and the receiver that no class supplies.
///
/// The receiver is a row only when the whole chain is known. Withheld, the parent
/// is a workspace type the index could not read, and the receiver may be one of
/// its members.
const CHAIN_EDGES: &[EdgeExpectation] = &[
    EdgeExpectation::ResolvedWithSiblings {
        edge: ExpectedEdge {
            via: "class",
            target: "orders.calc-mid",
        },
        withheld: ExpectedUnresolvedEdge {
            via: "class",
            name: "orders.calc-mid",
            reason: "absent_from_workspace",
        },
    },
    EdgeExpectation::OnlyWithSiblings(ExpectedEdge {
        via: "class",
        target: "rules.price-base",
    }),
    EdgeExpectation::UnresolvedOnlyWithSiblings(ExpectedUnresolvedEdge {
        via: "class",
        name: "gone",
        reason: "absent_from_workspace",
    }),
];

/// `CHAIN_EDGES` for a parent whose own parent is shipped: no grandparent edge.
const CHAIN_SHIPPED_EDGES: &[EdgeExpectation] = &[
    EdgeExpectation::ResolvedWithSiblings {
        edge: ExpectedEdge {
            via: "class",
            target: "orders.calc-mid",
        },
        withheld: ExpectedUnresolvedEdge {
            via: "class",
            name: "orders.calc-mid",
            reason: "absent_from_workspace",
        },
    },
    EdgeExpectation::UnresolvedOnlyWithSiblings(ExpectedUnresolvedEdge {
        via: "class",
        name: "gone",
        reason: "absent_from_workspace",
    }),
];

/// Look a fixture up by name, panicking on a typo rather than silently skipping.
pub fn fixture(name: &str) -> &'static ParityFixture {
    FIXTURES
        .iter()
        .find(|f| f.name == name)
        .unwrap_or_else(|| panic!("no parity fixture named `{name}`"))
}
