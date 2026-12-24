//! Parsing a run of statements once, and pasting it where the same bytes come
//! again. The expanded text of a source holds the text of its includes, and
//! most of it is text that another source expanded to before.
//!
//! A run is a chain of sibling statements that lie in one region of the text.
//! It is pasted where a statement starts at the same place of the same region
//! bytes, over the same tokens and in the same parser state. The statement
//! after the run lies in the region too and is parsed, so what a statement of
//! the run reads ahead is what it read before. A region that is wrong or does
//! not fit its text costs a miss, never another tree; a debug build checks
//! that with a full parse.

use std::collections::VecDeque;
use std::hash::BuildHasher;
use std::ops::Range;
use std::sync::atomic::{AtomicBool, Ordering::Relaxed};
use std::sync::{Arc, PoisonError, RwLock, RwLockReadGuard, RwLockWriteGuard};

use oxabl_ast::{Paste, PoolMark, PoolRun, RunMark, Span};
use oxabl_lexer::{Kind, Token};
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};

use super::Parser;
#[cfg(debug_assertions)]
use super::Program;

/// The limits of [`StatementCache::shared`]. A run costs its region's text and
/// its nodes. 3 MiB keeps the peak memory of a check within 5% of one with no
/// cache; 4 MiB and more did not (`docs/performance.md`). Regions under 2 KiB
/// saved nothing that could be measured.
const SHARED_LIMITS: StatementCacheLimits = StatementCacheLimits {
    held_bytes_max: 3 << 20,
    region_bytes_min: 2 << 10,
};

/// The most that one run may take of the limit, so that one large region does
/// not push out all others.
const RUN_SHARE_MAX: usize = 4;

/// The regions met once, and those whose run is too large to keep, that a
/// cache remembers. It forgets each set when full.
const SEEN_MAX: usize = 1 << 14;

static SHARED: StatementCache = StatementCache::new(SHARED_LIMITS);

/// What a [`StatementCache`] may hold.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StatementCacheLimits {
    /// The most bytes of region text and nodes that the cache keeps.
    pub held_bytes_max: usize,
    /// The least size of a region that the cache looks up.
    pub region_bytes_min: u32,
}

/// The statements of regions of text met more than once, found by the bytes of
/// the region. Threads share it. When it is full, the run that was used longest
/// ago, about, makes room.
#[derive(Debug)]
pub struct StatementCache {
    limits: StatementCacheLimits,
    runs: RwLock<Runs>,
    /// The runs that were pasted.
    pastes: std::sync::atomic::AtomicUsize,
}

#[derive(Debug)]
struct Runs {
    /// By the hash of the region's text.
    held: FxHashMap<u64, Entry>,
    /// The hashes of `held`, the next to drop first.
    order: VecDeque<u64>,
    /// The hashes of regions met once, which are not recorded yet.
    seen: FxHashSet<u64>,
    /// The hashes of regions whose run is too large to keep, so that no parse
    /// records one again.
    refused: FxHashSet<u64>,
    held_bytes: usize,
}

#[derive(Debug)]
struct Entry {
    run: Arc<Run>,
    /// Whether the run was used since it was last passed over.
    used: AtomicBool,
}

/// The parser state that changes how a statement parses and that lasts longer
/// than one statement.
#[derive(Debug)]
struct State {
    in_interface: bool,
    /// The short names that `USING` statements imported.
    imports: Box<[Box<str>]>,
}

/// The statements of one region, as one parse made them.
#[derive(Debug)]
struct Run {
    /// The text of the whole region.
    text: Box<str>,
    state: State,
    /// What the parse of the run asked of the method names of its file.
    method_words: Box<[(Kind, bool)]>,
    /// Where the first statement of the run starts in the region, and where
    /// the statement after the run does.
    start: u32,
    end: u32,
    /// The tokens from the one to the other.
    tokens: usize,
    kinds_hash: u64,
    /// How many nesting levels the run goes below the one it starts at.
    depth: u32,
    case_ends: u32,
    /// The ranges the parse dropped, from the start of the region.
    dropped: Box<[Span]>,
    pool: PoolRun,
}

enum Met {
    Held(Arc<Run>),
    Again,
    First,
}

impl StatementCache {
    pub const fn new(limits: StatementCacheLimits) -> Self {
        StatementCache {
            limits,
            runs: RwLock::new(Runs {
                held: FxHashMap::with_hasher(FxBuildHasher),
                order: VecDeque::new(),
                seen: FxHashSet::with_hasher(FxBuildHasher),
                refused: FxHashSet::with_hasher(FxBuildHasher),
                held_bytes: 0,
            }),
            pastes: std::sync::atomic::AtomicUsize::new(0),
        }
    }

    /// The cache of the process.
    pub fn shared() -> &'static StatementCache {
        &SHARED
    }

    /// The bytes of region text and nodes that the cache keeps.
    pub fn held_bytes(&self) -> usize {
        self.read().runs_held_bytes()
    }

    /// The runs that were pasted so far.
    pub fn pastes(&self) -> usize {
        self.pastes.load(Relaxed)
    }

    fn met(&self, text: &str) -> (u64, Met) {
        let hash = FxBuildHasher.hash_one(text);
        if let Some(entry) = self.read().held.get(&hash) {
            if *entry.run.text != *text {
                return (hash, Met::First);
            }
            entry.used.store(true, Relaxed);
            return (hash, Met::Held(Arc::clone(&entry.run)));
        }
        let met = if self.write().met_before(hash) {
            Met::Again
        } else {
            Met::First
        };
        (hash, met)
    }

    fn keep(&self, hash: u64, run: Run) {
        self.write()
            .keep(hash, Arc::new(run), self.limits.held_bytes_max);
    }

    fn read(&self) -> RwLockReadGuard<'_, Runs> {
        self.runs.read().unwrap_or_else(PoisonError::into_inner)
    }

    fn write(&self) -> RwLockWriteGuard<'_, Runs> {
        self.runs.write().unwrap_or_else(PoisonError::into_inner)
    }
}

impl Runs {
    fn runs_held_bytes(&self) -> usize {
        self.held_bytes
    }

    fn met_before(&mut self, hash: u64) -> bool {
        if self.refused.contains(&hash) {
            return false;
        }
        if self.seen.contains(&hash) {
            return true;
        }
        remember(&mut self.seen, hash);
        false
    }

    fn keep(&mut self, hash: u64, run: Arc<Run>, held_bytes_max: usize) {
        let cost = run.cost_bytes();
        if cost > held_bytes_max / RUN_SHARE_MAX {
            remember(&mut self.refused, hash);
            return;
        }
        if self.held.contains_key(&hash) {
            return;
        }
        // A run is passed over once before it is dropped, so this ends.
        while self.held_bytes + cost > held_bytes_max {
            let Some(oldest) = self.order.pop_front() else {
                break;
            };
            let entry = &self.held[&oldest];
            if entry.used.swap(false, Relaxed) {
                self.order.push_back(oldest);
            } else {
                self.held_bytes -= entry.run.cost_bytes();
                self.held.remove(&oldest);
            }
        }
        self.held_bytes += cost;
        assert!(self.held_bytes <= held_bytes_max);
        self.order.push_back(hash);
        let used = AtomicBool::new(false);
        self.held.insert(hash, Entry { run, used });
    }
}

fn remember(hashes: &mut FxHashSet<u64>, hash: u64) {
    if hashes.len() >= SEEN_MAX {
        hashes.clear();
    }
    hashes.insert(hash);
}

impl Run {
    fn cost_bytes(&self) -> usize {
        self.text.len()
            + self.pool.held_bytes()
            + std::mem::size_of_val(&*self.method_words)
            + std::mem::size_of_val(&*self.dropped)
            + std::mem::size_of::<Run>()
    }
}

/// What a parser with regions keeps while it parses.
#[derive(Debug)]
pub(super) struct Sharing<'a> {
    cache: &'a StatementCache,
    /// By start. One may lie in another.
    regions: Vec<Range<u32>>,
    /// The first region whose start the cursor has not reached.
    next: usize,
    recording: bool,
    /// While recording: each keyword the parse asked whether a method of the
    /// file has it for its name, with the answer.
    method_words: Vec<(Kind, bool)>,
    pasted: bool,
}

/// The loop that takes the statements: the one of the program, which calls its
/// `between` before each, or the one of a block body.
pub(super) enum Level<'b> {
    Top(&'b mut dyn FnMut()),
    Block,
}

/// The parser at one statement boundary of a recording.
#[derive(Clone, Copy)]
struct Boundary {
    mark: RunMark,
    current: usize,
    byte: u32,
    siblings: usize,
    case_ends: u32,
    dropped_ranges: usize,
}

/// What must not change while a run is recorded: a run that adds to any of
/// these is not kept.
#[derive(Clone, Copy, PartialEq, Eq)]
struct Untouched {
    errors: usize,
    unclosed_blocks: usize,
    unclosed_pending: u32,
    imports: usize,
    trigger_phrases: usize,
    too_deep: bool,
}

/// A hash of the kinds of `tokens`. The bytes of the text are compared on
/// their own, so this tells the lexes of one text apart.
fn hash_kinds(tokens: &[Token]) -> u64 {
    const MIX: u64 = 0x2545_f491_4f6c_dd1d;
    let mix = |hash: u64, word: u64| (hash.rotate_left(5) ^ word).wrapping_mul(MIX);
    let pack = |four: &[Token]| {
        four.iter()
            .fold(0u64, |word, token| (word << 16) | token.kind as u64)
    };
    let (fours, rest) = tokens.as_chunks::<4>();
    let hash = fours.iter().fold(0, |hash, four| mix(hash, pack(four)));
    mix(hash, pack(rest))
}

impl<'a> Parser<'a> {
    /// Take the statements of `regions` from `cache` where it holds them.
    /// `regions` are byte ranges of the source in the order of their starts;
    /// one may lie in another. The program is that of a parse with no regions,
    /// whatever the regions are.
    #[must_use]
    pub fn with_shared_regions(
        mut self,
        cache: &'a StatementCache,
        regions: impl IntoIterator<Item = Range<u32>>,
    ) -> Self {
        let min = cache.limits.region_bytes_min;
        let regions: Vec<Range<u32>> = regions
            .into_iter()
            .filter(|region| region.end.saturating_sub(region.start) >= min)
            .collect();
        debug_assert!(regions.is_sorted_by_key(|region| region.start));
        self.next_region = regions.first().map_or(u32::MAX, |region| region.start);
        self.sharing = (!regions.is_empty()).then(|| {
            Box::new(Sharing {
                cache,
                regions,
                next: 0,
                recording: false,
                method_words: Vec::new(),
                pasted: false,
            })
        });
        self
    }

    /// Whether the cursor reached the start of a region not looked at yet.
    /// Never in a browser: it holds one program, so the cache saves nothing
    /// there and only makes the module larger.
    #[inline(always)]
    pub(super) fn at_region(&self) -> bool {
        !cfg!(target_family = "wasm") && self.cur.start >= self.next_region
    }

    /// At a statement boundary where [`at_region`](Self::at_region) holds:
    /// paste the run of a region, or record one by parsing its statements.
    /// True when statements were parsed, so the loop looks at where it stands
    /// again; false when it parses the statement at the cursor, which a paste
    /// may have moved.
    #[cold]
    #[inline(never)]
    pub(super) fn share_run(&mut self, level: &mut Level<'_>) -> bool {
        let Some(sharing) = self.sharing.as_mut() else {
            return false;
        };
        let cache = sharing.cache;
        let recording = sharing.recording;
        let first = sharing.next;
        let at = self.cur.start;
        let passed = sharing.regions[first..].partition_point(|region| region.start <= at);
        sharing.next = first + passed;
        let next = sharing.regions.get(sharing.next);
        self.next_region = next.map_or(u32::MAX, |region| region.start);
        for index in first..first + passed {
            let Some(region) = self.sharing.as_ref().map(|s| s.regions[index].clone()) else {
                return false;
            };
            let source = self.source;
            let Some(text) = source.get(region.start as usize..region.end as usize) else {
                continue;
            };
            if region.end <= at || !self.is_boundary_clean() {
                continue;
            }
            match cache.met(text) {
                (_, Met::Held(run)) => {
                    if self.paste_run(&run, region.start) {
                        cache.pastes.fetch_add(1, Relaxed);
                        return false;
                    }
                }
                (hash, Met::Again) if !recording => {
                    return self.record_run(level, (cache, hash), region);
                }
                (_, Met::Again | Met::First) => {}
            }
        }
        false
    }

    /// Whether nothing of an earlier statement waits for the next one.
    fn is_boundary_clean(&self) -> bool {
        self.dropped.is_empty()
            && self.unclosed_pending == 0
            && !self.trigger_phrase_open
            && self.current >= self.case_end_limit
    }

    fn sharing_state(&self) -> State {
        let imports = self
            .imported_classes
            .iter()
            .map(|&(start, end)| self.slice(start, end).into())
            .collect();
        State {
            in_interface: self.in_interface,
            imports,
        }
    }

    /// Whether the statements of `run` parse here as they did where it was
    /// recorded.
    fn fits_state(&mut self, run: &Run) -> bool {
        let imports = self.imported_classes.iter();
        self.in_interface == run.state.in_interface
            && self.imported_classes.len() == run.state.imports.len()
            && imports
                .zip(&run.state.imports)
                .all(|(&(start, end), name)| *self.slice(start, end) == **name)
            && run
                .method_words
                .iter()
                .all(|&(kind, declared)| self.declares_method_named(kind) == declared)
    }

    /// Keep the answer to a question about the method names of the file, for
    /// the run that is being recorded.
    pub(super) fn note_method_word(&mut self, kind: Kind, declared: bool) {
        if let Some(sharing) = self.sharing.as_mut()
            && sharing.recording
            && !sharing.method_words.contains(&(kind, declared))
        {
            sharing.method_words.push((kind, declared));
        }
    }

    /// Paste `run`, which `region_start` places in this text, when the cursor
    /// fits it.
    fn paste_run(&mut self, run: &Run, region_start: u32) -> bool {
        let first = self.current;
        let start = self.cur.start;
        if start != region_start + run.start
            || self.nesting + run.depth > Self::MAX_NESTING
            || !self.fits_state(run)
        {
            return false;
        }
        let end = first + run.tokens;
        let after = self.tokens.get(end);
        if after.is_none_or(|token| token.start != region_start + run.end)
            || hash_kinds(&self.tokens[first..end]) != run.kinds_hash
        {
            return false;
        }
        let at = Paste {
            node_id: self.node_ids.alloc_run(run.pool.node_ids()),
            byte: start,
        };
        let pools = (&mut self.exprs, &mut self.stmts, &mut self.names);
        run.pool.paste(pools, at, &mut self.scratch);
        self.deepest = self.deepest.max(self.nesting + run.depth);
        self.dropped_ranges
            .extend(run.dropped.iter().map(|span| Span {
                start: span.start + region_start,
                end: span.end + region_start,
            }));
        self.seek(end);
        self.case_ends += run.case_ends;
        self.case_end_limit = end;
        if let Some(sharing) = self.sharing.as_mut() {
            sharing.pasted = true;
        }
        #[cfg(feature = "test-counters")]
        crate::uncount_bytes(run.end - run.start);
        true
    }

    fn boundary(&self) -> Boundary {
        Boundary {
            mark: RunMark {
                pools: PoolMark::of(&self.exprs, &self.stmts),
                node_ids: self.node_ids.count(),
                names: self.names.log().len(),
            },
            current: self.current,
            byte: self.cur.start,
            siblings: self.scratch.len(),
            case_ends: self.case_ends,
            dropped_ranges: self.dropped_ranges.len(),
        }
    }

    fn untouched(&self) -> Untouched {
        Untouched {
            errors: self.errors.len(),
            unclosed_blocks: self.unclosed_blocks.len(),
            unclosed_pending: self.unclosed_pending,
            imports: self.imported_classes.len(),
            trigger_phrases: self.trigger_phrases.len(),
            too_deep: self.limit_error.is_some() || self.too_deep_recorded,
        }
    }

    /// Parse the statements of `region` from the cursor as the loop of
    /// `level` does, and keep those before the last one as its run.
    fn record_run(
        &mut self,
        level: &mut Level<'_>,
        (cache, hash): (&StatementCache, u64),
        region: Range<u32>,
    ) -> bool {
        let state = self.sharing_state();
        self.set_recording(true);
        let log_start = self.names.start_log();
        let mut start = self.boundary();
        start.mark.names = log_start;
        let untouched = self.untouched();
        let deepest = std::mem::replace(&mut self.deepest, self.nesting);
        // The boundary before the last statement that the region holds whole.
        let mut last = None;
        let mut run_depth = 0;
        // `WHEN` and `OTHERWISE` end a branch of a `CASE`, whose loop must see
        // them. No run holds a statement that starts with one.
        while !self.at_end()
            && !matches!(self.cur.kind, Kind::End | Kind::When | Kind::Otherwise)
            && self.cur.start < region.end
        {
            if self.errors.len() >= Self::MAX_ERRORS {
                break;
            }
            if self.current != start.current {
                if let Level::Top(between) = level {
                    between();
                }
                if self.at_region() && self.share_run(level) {
                    continue;
                }
                if self.untouched() != untouched {
                    break;
                }
            }
            let before = self.boundary();
            let depth_before = self.deepest - self.nesting;
            if !self.parse_sibling(level) {
                break;
            }
            if self.untouched() != untouched
                || !self.dropped.is_empty()
                || self.prev_end() > region.end
            {
                break;
            }
            if before.siblings > start.siblings {
                run_depth = depth_before;
                last = Some(before);
            }
        }
        self.deepest = self.deepest.max(deepest);
        // The depth is that of a run in a block body, whose statements are one
        // level below those of the program.
        if let Level::Top(_) = level {
            run_depth += 1;
        }
        if let Some(end) = last {
            let run = self.cut_run((start, end), (state, run_depth), &region);
            if let Some(run) = run {
                cache.keep(hash, run);
            }
        }
        self.names.end_log();
        self.set_recording(false);
        self.current != start.current
    }

    fn set_recording(&mut self, recording: bool) {
        if let Some(sharing) = self.sharing.as_mut() {
            sharing.recording = recording;
            sharing.method_words.clear();
        }
    }

    fn cut_run(
        &self,
        (start, end): (Boundary, Boundary),
        (state, depth): (State, u32),
        region: &Range<u32>,
    ) -> Option<Run> {
        let siblings = &self.scratch[start.siblings..end.siblings];
        let pools = (&self.exprs, &self.stmts, &self.names);
        let pool = PoolRun::cut(pools, (start.mark, end.mark), siblings, start.byte)?;
        let dropped = self.dropped_ranges[start.dropped_ranges..end.dropped_ranges]
            .iter()
            .map(|span| {
                Some(Span {
                    start: span.start.checked_sub(region.start)?,
                    end: span.end.checked_sub(region.start)?,
                })
            })
            .collect::<Option<Box<[Span]>>>()?;
        let tokens = &self.tokens[start.current..end.current];
        Some(Run {
            text: self.source[region.start as usize..region.end as usize].into(),
            state,
            method_words: self.sharing.as_ref()?.method_words.as_slice().into(),
            start: start.byte - region.start,
            end: end.byte - region.start,
            tokens: tokens.len(),
            kinds_hash: hash_kinds(tokens),
            depth,
            case_ends: end.case_ends - start.case_ends,
            dropped,
            pool,
        })
    }

    /// One statement as the loop of `level` takes it, with what follows it.
    /// True when it parsed.
    fn parse_sibling(&mut self, level: &Level<'_>) -> bool {
        let parsed = match level {
            Level::Top(_) => self.parse_top_statement(),
            Level::Block => self.parse_block_statement(),
        };
        if parsed {
            self.skip_stray_comma();
            if self.trigger_phrase_open {
                self.parse_trigger_phrase();
            }
        }
        parsed
    }

    /// Whether a run was pasted into this parse.
    #[cfg(debug_assertions)]
    pub(super) fn has_pasted(&self) -> bool {
        self.sharing.as_ref().is_some_and(|sharing| sharing.pasted)
    }

    /// Fail when `program`, which holds pasted runs, is not what a parse of
    /// every statement gives: the pools, the node ids, the spans and the names.
    #[cfg(debug_assertions)]
    pub(super) fn assert_full_parse(&self, program: &Program) {
        let mut full = Parser::new(self.tokens, self.source);
        full.collect_comments = self.collect_comments;
        let full = full.read_program(|| {});
        let (pasted, full) = (format!("{program:?}"), format!("{full:?}"));
        let differ = pasted.bytes().zip(full.bytes()).position(|(a, b)| a != b);
        let from = differ.unwrap_or(0).saturating_sub(200);
        assert!(
            pasted == full,
            "the pasted runs give another tree, from byte {from}:\n{}\n{}",
            &pasted[pasted.floor_char_boundary(from)..pasted.floor_char_boundary(from + 400)],
            &full[full.floor_char_boundary(from)..full.floor_char_boundary(from + 400)],
        );
    }
}

#[cfg(test)]
mod tests;
