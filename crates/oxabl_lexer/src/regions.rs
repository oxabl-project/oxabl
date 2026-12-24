//! Lexing a region of text once, and copying its tokens where the same bytes
//! come again. The expanded text of a source holds the text of its includes,
//! and most of it is text that another source expanded to before.
//!
//! The lexer reads forward only, and its state between two tokens is its
//! position and two flags. So once it has read the first token of a kept run,
//! at the same bytes and in the same state, the rest of the run is what it
//! would read next. A run ends before the last line of its region that is not
//! blank: no scan of a token or of a gap before that line reads past the
//! region, whatever follows the region. The last line is lexed where it stands.
//! A region that is wrong or does not fit its source costs a miss, never a
//! wrong token.

use std::collections::VecDeque;
use std::hash::BuildHasher;
use std::ops::Range;
use std::sync::atomic::{AtomicBool, Ordering::Relaxed};
use std::sync::{Arc, PoisonError, RwLock, RwLockReadGuard, RwLockWriteGuard};

use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};

use crate::{Kind, Lexer, Token, offset_u32};

/// The limits of the cache of [`TokenCache::shared`]. A run costs its text and
/// 12 bytes for each token, about 3 bytes for each byte of text. The check of a
/// large generated workspace gets every hit with 2 MiB. 8 MiB leaves room for a
/// codebase with more includes, and costs under 5% of the peak memory of that
/// check (`docs/performance.md`). Regions under 2 KiB saved nothing that could
/// be measured.
const SHARED_LIMITS: CacheLimits = CacheLimits {
    held_bytes_max: 8 << 20,
    region_bytes_min: 2 << 10,
};

/// The most that one run may take of the limit, so that one large region does
/// not push out all others.
const RUN_SHARE_MAX: usize = 4;

/// The regions met once that a cache remembers. It forgets them all when full.
const SEEN_MAX: usize = 1 << 14;

static SHARED: TokenCache = TokenCache::new(SHARED_LIMITS);

/// What a [`TokenCache`] may hold.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CacheLimits {
    /// The most bytes of region text and tokens that the cache keeps.
    pub held_bytes_max: usize,
    /// The least size of a region that the cache looks up.
    pub region_bytes_min: u32,
}

/// The tokens of regions of text met more than once, found by their bytes.
/// Threads share it. When it is full, the run that was used longest ago, about,
/// makes room.
#[derive(Debug)]
pub struct TokenCache {
    limits: CacheLimits,
    runs: RwLock<Runs>,
    /// The regions whose tokens were copied.
    #[cfg(test)]
    pub(crate) copies: std::sync::atomic::AtomicUsize,
}

#[derive(Debug)]
struct Runs {
    /// By the hash of the text.
    held: FxHashMap<u64, Entry>,
    /// The hashes of `held`, the next to drop first.
    order: VecDeque<u64>,
    /// The hashes of regions met once, which are not kept yet.
    seen: FxHashSet<u64>,
    held_bytes: usize,
}

#[derive(Debug)]
struct Entry {
    text: Box<str>,
    run: Arc<Run>,
    /// Whether the run was used since it was last passed over.
    used: AtomicBool,
}

/// The tokens of a region lexed alone, up to its last line.
#[derive(Debug)]
struct Run {
    /// Offsets from the start of the region. Never empty.
    tokens: Box<[Token]>,
    /// The state of the lexer after the first token, and after the last one.
    after_first: State,
    after_last: State,
}

/// The state of a lexer between two tokens, besides its position.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct State {
    in_directive: bool,
    in_condition: bool,
}

impl Lexer<'_> {
    fn state(&self) -> State {
        State {
            in_directive: self.in_directive,
            in_condition: self.in_condition,
        }
    }
}

impl Token {
    fn shifted(self, offset: u32) -> Token {
        Token {
            kind: self.kind,
            start: self.start + offset,
            end: self.end + offset,
        }
    }
}

impl TokenCache {
    pub const fn new(limits: CacheLimits) -> Self {
        TokenCache {
            limits,
            runs: RwLock::new(Runs {
                held: FxHashMap::with_hasher(FxBuildHasher),
                order: VecDeque::new(),
                seen: FxHashSet::with_hasher(FxBuildHasher),
                held_bytes: 0,
            }),
            #[cfg(test)]
            copies: std::sync::atomic::AtomicUsize::new(0),
        }
    }

    /// The cache of the process.
    pub fn shared() -> &'static TokenCache {
        &SHARED
    }

    /// The bytes of region text and tokens that the cache keeps.
    pub fn held_bytes(&self) -> usize {
        self.read().held_bytes
    }

    /// Keep the run of `text` where the run of `other` belongs, as two texts
    /// with one hash would.
    #[cfg(test)]
    pub(crate) fn keep_under_the_hash_of(&self, other: &str, text: &str) {
        let run = Arc::new(Run::lex(text).expect("a text with a run"));
        let hash = FxBuildHasher.hash_one(other);
        self.write()
            .keep(hash, text, &run, self.limits.held_bytes_max);
    }

    #[cfg(test)]
    pub(crate) fn holds(&self, text: &str) -> bool {
        let runs = self.read();
        let entry = runs.held.get(&FxBuildHasher.hash_one(text));
        entry.is_some_and(|entry| *entry.text == *text)
    }

    /// [`tokenize`](crate::tokenize), with the tokens of a region that the
    /// cache holds copied and not lexed. `regions` are byte ranges of `source`
    /// in the order of their starts; one may lie in another. The tokens are
    /// those of `tokenize` whatever the regions are.
    pub fn tokenize(
        &self,
        source: &str,
        regions: impl IntoIterator<Item = Range<u32>>,
    ) -> Vec<Token> {
        #[cfg(feature = "test-counters")]
        crate::TOKENIZES.fetch_add(1, Relaxed);
        let min = self.limits.region_bytes_min;
        let mut regions = regions
            .into_iter()
            .filter(|region| region.end.saturating_sub(region.start) >= min);
        let mut next = regions.next();
        let mut lexer = Lexer::new(source);
        let mut tokens = Vec::with_capacity((source.len() / 5).max(1));
        loop {
            let token = lexer.read_next_token();
            tokens.push(token);
            if token.kind == Kind::Eof {
                break;
            }
            // `token` is the first at or after the start of each such region.
            while let Some(region) = next.take_if(|region| region.start <= token.start) {
                next = regions.next();
                if token.start < region.end && self.splice(&mut lexer, &mut tokens, region) {
                    // The regions that start in the copied text are done.
                    let done = offset_u32(lexer.pos);
                    while next.take_if(|region| region.start < done).is_some() {
                        next = regions.next();
                    }
                }
            }
        }
        debug_assert!(
            tokens.iter().copied().eq(Lexer::uncounted(source)),
            "the copied tokens are not those of the text"
        );
        tokens
    }

    /// Copy the rest of the run of `region` when the last of `tokens`, which
    /// `lexer` just read, is the first of the run.
    fn splice(&self, lexer: &mut Lexer<'_>, tokens: &mut Vec<Token>, region: Range<u32>) -> bool {
        let bytes = region.start as usize..region.end as usize;
        let Some(run) = lexer.source.get(bytes).and_then(|text| self.run(text)) else {
            return false;
        };
        let Some((first, rest)) = run.tokens.split_first() else {
            return false;
        };
        if tokens.last() != Some(&first.shifted(region.start)) || run.after_first != lexer.state() {
            return false;
        }
        let Some(last) = rest.last() else {
            return false;
        };
        tokens.extend(rest.iter().map(|token| token.shifted(region.start)));
        let end = (region.start + last.end) as usize;
        debug_assert!(end >= lexer.pos);
        #[cfg(feature = "test-counters")]
        crate::LEXED_BYTES.fetch_sub(end - lexer.pos, Relaxed);
        #[cfg(test)]
        self.copies.fetch_add(1, Relaxed);
        lexer.pos = end;
        lexer.in_directive = run.after_last.in_directive;
        lexer.in_condition = run.after_last.in_condition;
        true
    }

    /// The run of `text`, from the cache or lexed now and kept. `None` the
    /// first time a text is met, and for a text with no run.
    fn run(&self, text: &str) -> Option<Arc<Run>> {
        let hash = FxBuildHasher.hash_one(text);
        if let Some(entry) = self.read().held.get(&hash) {
            if *entry.text != *text {
                return None;
            }
            entry.used.store(true, Relaxed);
            return Some(Arc::clone(&entry.run));
        }
        if !self.write().met_before(hash) {
            return None;
        }
        // Lexed with no lock held: two threads may both do it, and one keeps it.
        let run = Arc::new(Run::lex(text)?);
        self.write()
            .keep(hash, text, &run, self.limits.held_bytes_max);
        Some(run)
    }

    fn read(&self) -> RwLockReadGuard<'_, Runs> {
        self.runs.read().unwrap_or_else(PoisonError::into_inner)
    }

    fn write(&self) -> RwLockWriteGuard<'_, Runs> {
        self.runs.write().unwrap_or_else(PoisonError::into_inner)
    }
}

impl Runs {
    fn met_before(&mut self, hash: u64) -> bool {
        if self.seen.contains(&hash) {
            return true;
        }
        if self.seen.len() >= SEEN_MAX {
            self.seen.clear();
        }
        self.seen.insert(hash);
        false
    }

    fn keep(&mut self, hash: u64, text: &str, run: &Arc<Run>, held_bytes_max: usize) {
        let cost = cost_bytes(text, run);
        if cost > held_bytes_max / RUN_SHARE_MAX || self.held.contains_key(&hash) {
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
                self.held_bytes -= cost_bytes(&entry.text, &entry.run);
                self.held.remove(&oldest);
            }
        }
        self.held_bytes += cost;
        assert!(self.held_bytes <= held_bytes_max);
        self.order.push_back(hash);
        self.held.insert(
            hash,
            Entry {
                text: text.into(),
                run: Arc::clone(run),
                used: AtomicBool::new(false),
            },
        );
    }
}

fn cost_bytes(text: &str, run: &Run) -> usize {
    text.len() + std::mem::size_of_val(&*run.tokens) + std::mem::size_of::<Entry>()
}

impl Run {
    /// Lex `text` up to the start of its last line that is not blank.
    fn lex(text: &str) -> Option<Run> {
        let cut = memchr::memrchr(b'\n', text.trim_ascii_end().as_bytes())?;
        let mut lexer = Lexer::new(text);
        let mut tokens = Vec::with_capacity(text.len() / 5 + 1);
        let mut after_first = lexer.state();
        let mut after_last = after_first;
        loop {
            let token = lexer.read_next_token();
            if token.kind == Kind::Eof || token.end as usize > cut {
                break;
            }
            after_last = lexer.state();
            if tokens.is_empty() {
                after_first = after_last;
            }
            tokens.push(token);
        }
        (!tokens.is_empty()).then(|| Run {
            tokens: tokens.into_boxed_slice(),
            after_first,
            after_last,
        })
    }
}
