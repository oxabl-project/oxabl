//! The bases of code completion: for each open document and include context,
//! the newest analysis that completion reads. See `docs/design/completion.md`.
//!
//! A completion request never waits for an analysis when a base exists. It
//! reads the newest base, which can be of an older text (stale), and when it
//! is stale it starts one refresh in the background for the next request. A
//! document that opens gets its first base in the background too (`prewarm`);
//! a request that comes before it is ready makes its own base on the
//! request's thread.
//!
//! No base is made under a database snapshot. Salsa checks for cancellation
//! only at query boundaries, and an analysis has none inside it, so a snapshot
//! held through one makes the next edit of any buffer wait until it ends. A
//! base is made from copied inputs instead (the text, the configuration, the
//! open buffers) with the pipeline's own run index, and a request reads it
//! with no snapshot either.

mod listing;
mod prewarm;
pub use self::listing::{MAX_ENTRIES as MAX_CLASS_LISTING_ENTRIES, WalkedCatalog};
pub use self::prewarm::{MAX_PREWARM_BYTES, PREWARM_SITE, PrewarmJob};

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, OnceLock};

use oxabl_pipeline::completion::{
    CachedListing, CallArguments, ClassCatalog, ClassMemo, CompletionBase, CompletionList,
    CompletionRequest, DeclaredCallees, DirListing, ListingCache, Prior, Token, complete,
    keyword_documentation, lex, member_documentation, needs, path_documentation,
    reference_documentation, symbol_documentation, table_documentation,
};
use oxabl_pipeline::relations::Relations;
use oxabl_pipeline::{Expansion, ItemDoc, LintPipeline, Navigation, NavigationModel};
use oxabl_workspace::{Excludes, FileSystem};

use self::listing::{Catalog, ClassListings};
use self::prewarm::Prewarm;
use crate::db::{AnalysisConfig, OverlayFs, spelled_as_expanded};
use crate::relations::{NameRelationsSlot, UsageSource};
use crate::session::canonical_path;

/// The hold-marker site of a refresh, for the tests that show a request does
/// not wait for it.
pub const REFRESH_SITE: &str = "completion.refresh";

/// The hold-marker site of the first, synchronous base of a document, for the
/// tests that show a request needs no base.
pub const BASE_SITE: &str = "completion.base";

/// Which base: a document, and the root it is analysed in when that is not
/// the document itself.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct BaseKey {
    /// The session's key of the document (its URI for an editor).
    pub document: String,
    /// The selected root of an include, `None` for a document analysed as
    /// its own root.
    pub root: Option<PathBuf>,
}

/// One analysis that completion reads.
pub struct Base {
    id: u64,
    /// The text of the document that the analysis read.
    text: Arc<str>,
    /// The root that was analysed, as the expansion names it.
    root: PathBuf,
    /// The text of the root, for a base made in a selected root context.
    root_text: Option<Arc<str>>,
    /// The open buffers the analysis read over the disk (root contexts).
    overlay: HashMap<PathBuf, Arc<str>>,
    model: Arc<NavigationModel>,
    expansion: Arc<Expansion>,
    /// The configuration the analysis ran under.
    config: AnalysisConfig,
    generation: (u64, u32),
    /// The tokens of `text`, lexed once: a request lexes only what differs
    /// from them. A refresh fills them before it keeps the base.
    tokens: OnceLock<Vec<Token>>,
    /// What the requests of this base learned about other classes, so none
    /// reads a class file that an earlier one read.
    classes: ClassMemo,
    /// The declarations of the routines, for the call fill. A refresh fills
    /// them before it keeps the base, because they parse the unit again.
    callees: OnceLock<DeclaredCallees>,
    /// An include that the analysis read from disk changed after the
    /// analysis began: the base is stale, as for a changed text.
    disk_changed: AtomicBool,
}

impl Base {
    fn disk_changed(&self) -> bool {
        self.disk_changed.load(Ordering::SeqCst)
    }

    /// Whether a change of a file at `paths` may change the expansion. A file
    /// name is compared, not a path, so a new file that hides an include on
    /// the include path counts too; an include that did not resolve may
    /// resolve now.
    fn may_read(&self, paths: &[PathBuf]) -> bool {
        !self.expansion.unresolved_includes().is_empty()
            || self.expansion.dependency_paths().iter().any(|read| {
                paths
                    .iter()
                    .any(|path| match (read.file_name(), path.file_name()) {
                        (Some(read), Some(path)) => read.eq_ignore_ascii_case(path),
                        _ => false,
                    })
            })
    }

    fn tokens(&self) -> &[Token] {
        self.tokens.get_or_init(|| lex(&self.text))
    }

    fn callees(&self, navigation: &Navigation<'_, '_>) -> &DeclaredCallees {
        self.callees.get_or_init(|| DeclaredCallees::of(navigation))
    }

    /// The text and tokens of this base, for a request that reads only what
    /// differs from them.
    fn prior(&self) -> Prior<'_> {
        Prior {
            text: &self.text,
            tokens: self.tokens(),
        }
    }
}

/// The newest bases of each document, and the refresh that runs for it.
#[derive(Default)]
struct Slot {
    newest: Option<Arc<Base>>,
    /// The base before the newest, which a resolve of an older list reads.
    previous: Option<Arc<Base>>,
    /// The id of the base that the running refresh makes, its claim token.
    refreshing: Option<u64>,
    /// The same for the running prewarm job. It is a claim of its own, so a
    /// job that runs for seconds does not stop a refresh that a request asks for.
    prewarming: Option<u64>,
    /// The number of the open that queued the job: the order that decides
    /// which unread bases stay.
    opened: u64,
    /// The newest base came from a prewarm job and no request has read it.
    unread: bool,
}

/// The completion bases of one session.
#[derive(Default)]
pub struct Bases {
    slots: Mutex<HashMap<BaseKey, Slot>>,
    listings: ListingCache,
    classes: ClassListings,
    /// Numbers the bases in the order their analysis started.
    sequence: AtomicU64,
    /// Counts the changes of files on disk, which make the answers about
    /// classes of every base wrong, and may change the includes it read.
    class_epoch: AtomicU64,
    /// The first bases of the documents that opened, made in the background.
    prewarm: Prewarm,
    /// The relations that name matches give, for a request when the session
    /// has no usage.
    names: NameRelationsSlot,
}

impl Bases {
    fn slots(&self) -> MutexGuard<'_, HashMap<BaseKey, Slot>> {
        self.slots.lock().unwrap_or_else(|e| e.into_inner())
    }

    fn next_id(&self) -> u64 {
        self.sequence.fetch_add(1, Ordering::SeqCst) + 1
    }

    /// Drop the bases of a closed document. A refresh that ends later keeps
    /// nothing.
    pub fn forget(&self, document: &str) {
        self.prewarm.cancel(document);
        self.slots().retain(|key, _| key.document != document);
    }

    /// Drop the directory listings that a change of `paths` makes wrong: the
    /// listing of the directory that holds each path, and the listings
    /// of the directories under it.
    pub fn forget_listings(&self, paths: &[PathBuf]) {
        // A class file that changed, or came, or went: no base keeps what it
        // learned about classes.
        self.class_epoch.fetch_add(1, Ordering::SeqCst);
        self.listings.forget(paths);
        // A base stored after the bump sees the new epoch (`mark_if_changed`).
        for slot in self.slots().values() {
            if let Some(base) = &slot.newest
                && base.may_read(paths)
            {
                base.disk_changed.store(true, Ordering::SeqCst);
            }
        }
    }

    /// The epoch to give the store of a base whose analysis starts now.
    fn epoch(&self) -> u64 {
        self.class_epoch.load(Ordering::SeqCst)
    }

    /// Mark `base` stale when a file changed on disk after its analysis
    /// began at `epoch`: no path tells whether it read the file. Called under
    /// the lock of the slots, as `forget_listings` marks under it.
    fn mark_if_changed(&self, base: &Base, epoch: u64) {
        if self.epoch() != epoch {
            base.disk_changed.store(true, Ordering::SeqCst);
        }
    }

    /// Drop the class listings that class files or folders at `paths`,
    /// created or deleted, make wrong.
    pub fn forget_classes(&self, paths: &[PathBuf]) {
        let canonical: Vec<PathBuf> = paths.iter().map(|path| canonical_path(path)).collect();
        self.classes.forget(paths);
        self.classes.forget(&canonical);
    }

    /// Bring the class listings up to date with the class files at `paths`
    /// that changed.
    pub fn refresh_classes(&self, paths: &[PathBuf]) {
        // One call for both spellings: a second call would read each file again.
        let mut spellings = paths.to_vec();
        spellings.extend(
            paths
                .iter()
                .map(|path| canonical_path(path))
                .filter(|canonical| !paths.contains(canonical)),
        );
        self.classes.refresh(&spellings);
    }

    /// Set the `[workspace.sources].exclude` patterns that the class listing
    /// walks apply. A configuration install calls this before
    /// [`clear`](Self::clear).
    pub fn set_excludes(&self, root: Option<PathBuf>, excludes: Excludes) {
        self.classes.set_excludes(root, excludes);
    }

    /// Drop every base and listing: the configuration or the schema changed.
    pub fn clear(&self) {
        self.class_epoch.fetch_add(1, Ordering::SeqCst);
        self.slots().clear();
        self.listings.clear();
        self.classes.clear();
        // The jobs would find no slot. A caller that still holds open documents
        // queues them again.
        self.prewarm.clear();
    }

    /// Verify that every retained completion slot belongs to a currently open buffer.
    pub(crate) fn check_invariants(
        &self,
        open_keys: &std::collections::HashSet<String>,
    ) -> Result<usize, String> {
        let slots = self.slots();
        for (key, slot) in slots.iter() {
            if !open_keys.contains(&key.document) {
                return Err(format!(
                    "completion base leaked for closed document `{}`",
                    key.document
                ));
            }
            if slot.newest.is_none() && slot.previous.is_some() {
                return Err(format!(
                    "completion slot for `{}` has previous base without newest",
                    key.document
                ));
            }
        }
        Ok(slots.len())
    }

    /// The newest base of `key` that was made under `generation`.
    fn newest(&self, key: &BaseKey, generation: (u64, u32)) -> Option<Arc<Base>> {
        self.slots()
            .get(key)?
            .newest
            .clone()
            .filter(|base| base.generation == generation)
    }

    /// Keep `base`, made on the request's thread, as the newest of `key`. The
    /// bases of the document in another root context go: only the selected
    /// context asks.
    fn store_made(&self, key: &BaseKey, base: Arc<Base>, epoch: u64) {
        self.prewarm.cancel(&key.document);
        let mut slots = self.slots();
        self.mark_if_changed(&base, epoch);
        slots.retain(|other, _| other.document != key.document || other == key);
        let slot = slots.entry(key.clone()).or_default();
        Self::keep(slot, base);
    }

    /// Keep `base`, made by the job that holds claim `token`, unless the slot
    /// of `key` is gone (the document closed, or the configuration changed),
    /// belongs to another claim (the document closed and opened again), or
    /// holds a newer base. A prewarmed base that fills an empty slot is unread
    /// until a request reads it, and only the newest [`prewarm::MAX_UNREAD`]
    /// unread bases stay.
    fn store_refreshed(&self, key: &BaseKey, token: u64, base: Arc<Base>, epoch: u64) {
        let mut slots = self.slots();
        self.mark_if_changed(&base, epoch);
        let Some(slot) = slots.get_mut(key) else {
            return;
        };
        let prewarmed = slot.prewarming == Some(token);
        if !prewarmed && slot.refreshing != Some(token) {
            return;
        }
        let was_empty = slot.newest.is_none();
        Self::keep(slot, base);
        if prewarmed && was_empty {
            slot.unread = true;
            evict_unread(&mut slots);
        }
    }

    /// Whether [`prewarm::MAX_UNREAD`] unread bases of documents opened after
    /// `key` are kept, so a base of `key` would be dropped at once.
    fn outranked(&self, key: &BaseKey) -> bool {
        let slots = self.slots();
        let Some(slot) = slots.get(key) else {
            return true;
        };
        let newer = slots
            .values()
            .filter(|other| other.unread && other.opened > slot.opened)
            .count();
        newer >= prewarm::MAX_UNREAD
    }

    /// The newest base of `key` that was made under `generation`, read by a
    /// request: it stays as any other base. One lock does both, so a job that
    /// stores another unread base cannot evict the base between the read and
    /// the mark.
    fn newest_read(&self, key: &BaseKey, generation: (u64, u32)) -> Option<Arc<Base>> {
        let mut slots = self.slots();
        let slot = slots.get_mut(key)?;
        let base = slot
            .newest
            .clone()
            .filter(|base| base.generation == generation)?;
        slot.unread = false;
        Some(base)
    }

    fn keep(slot: &mut Slot, base: Arc<Base>) {
        match &slot.newest {
            // A base that ends after a newer one (a request and a prewarm job
            // that ran at the same time) is the one its own answer's items
            // name, so a resolve still finds it as the second base.
            Some(newest) if newest.id > base.id => {
                if slot
                    .previous
                    .as_ref()
                    .is_none_or(|previous| previous.id < base.id)
                {
                    slot.previous = Some(base);
                }
            }
            _ => slot.previous = slot.newest.replace(base),
        }
    }

    /// Claim the refresh of `key`, and the id of the base it makes, which is
    /// the claim's token. `None` when one runs or the slot is gone.
    fn claim_refresh(&self, key: &BaseKey) -> Option<u64> {
        let mut slots = self.slots();
        let slot = slots.get_mut(key)?;
        if slot.refreshing.is_some() {
            return None;
        }
        let token = self.next_id();
        slot.refreshing = Some(token);
        Some(token)
    }

    /// Claim the prewarm of `key`, as [`claim_refresh`](Self::claim_refresh)
    /// claims the refresh.
    fn claim_prewarm(&self, key: &BaseKey) -> Option<u64> {
        let mut slots = self.slots();
        let slot = slots.get_mut(key)?;
        if slot.prewarming.is_some() {
            return None;
        }
        let token = self.next_id();
        slot.prewarming = Some(token);
        Some(token)
    }

    /// End the claim that holds `token`. The slot of a document that closed
    /// and opened again belongs to a newer claim, which this leaves running.
    fn end_claim(&self, key: &BaseKey, token: u64) {
        if let Some(slot) = self.slots().get_mut(key) {
            if slot.refreshing == Some(token) {
                slot.refreshing = None;
            }
            if slot.prewarming == Some(token) {
                slot.prewarming = None;
            }
        }
    }

    /// The base numbered `id`, while it is one of the two newest of its
    /// document.
    fn by_id(&self, id: u64) -> Option<Arc<Base>> {
        self.slots().values().find_map(|slot| {
            [&slot.newest, &slot.previous]
                .into_iter()
                .flatten()
                .find(|base| base.id == id)
                .cloned()
        })
    }
}

/// Drop the bases of the oldest-opened documents whose newest base no request
/// has read, until [`prewarm::MAX_UNREAD`] are left.
fn evict_unread(slots: &mut HashMap<BaseKey, Slot>) {
    let mut unread: Vec<(u64, BaseKey)> = slots
        .iter()
        .filter(|(_, slot)| slot.unread)
        .map(|(key, slot)| (slot.opened, key.clone()))
        .collect();
    unread.sort_unstable_by_key(|(opened, _)| *opened);
    let excess = unread.len().saturating_sub(prewarm::MAX_UNREAD);
    for (_, key) in unread.into_iter().take(excess) {
        if let Some(slot) = slots.get_mut(&key) {
            if let Some(base) = slot.newest.take() {
                prewarm::report(&base.text, "evicted", &key.document);
            }
            slot.previous = None;
            slot.unread = false;
        }
    }
    assert!(slots.values().filter(|slot| slot.unread).count() <= prewarm::MAX_UNREAD);
}

/// The claim of a refresh or a prewarm job, ended when it drops: a panic after
/// the claim must not leave the slot claimed, or no later request could start
/// a refresh for the document.
struct ClaimGuard {
    bases: Arc<Bases>,
    key: BaseKey,
    token: u64,
}

impl ClaimGuard {
    fn new(bases: &Arc<Bases>, key: &BaseKey, token: u64) -> Self {
        ClaimGuard {
            bases: Arc::clone(bases),
            key: key.clone(),
            token,
        }
    }
}

impl Drop for ClaimGuard {
    fn drop(&mut self) {
        self.bases.end_claim(&self.key, self.token);
    }
}

/// One completion request, as the client's thread reads it. It holds no
/// database handle.
pub struct CompletionQuery {
    pub key: BaseKey,
    /// The document's path, canonical.
    pub path: PathBuf,
    /// The text of the document, as the editor holds it.
    pub text: Arc<str>,
    /// The byte of the cursor in `text`.
    pub offset: u32,
    /// The client takes snippet items.
    pub snippets: bool,
    /// What a call item inserts after its name.
    pub call_arguments: CallArguments,
    /// The character the person typed that made the client ask.
    pub trigger: Option<char>,
    /// The open buffers, by canonical path, for a document in a selected root.
    pub overlay: HashMap<PathBuf, Arc<str>>,
    /// The session's configuration.
    pub config: AnalysisConfig,
    /// The session's configuration generation and schema revision.
    pub generation: (u64, u32),
    /// The folder whose file events the client reports, when it reports
    /// them: the class listings under it are kept until an event drops them.
    pub watched: Option<PathBuf>,
    /// Where the relations between tables come from, for the join items. A
    /// request that is not at such a place never reads them.
    pub usage: Option<UsageSource>,
}

impl CompletionQuery {
    /// Whether a call item may get its fill from the base.
    fn fills(&self) -> bool {
        self.snippets && self.call_arguments != CallArguments::None
    }
}

/// The answer to a [`CompletionQuery`]: the list, or `None` when oxabl does
/// not know the context, and the number of the base it read (0 for none).
pub struct CompletionAnswer {
    pub list: Option<CompletionList>,
    pub base: u64,
}

/// The engine's request for `query`, with the file `path` as the document.
fn request<'q>(
    query: &'q CompletionQuery,
    path: &'q Path,
    listing: &'q dyn DirListing,
    classes: &'q dyn ClassCatalog,
    relations: Option<&'q Relations>,
) -> CompletionRequest<'q> {
    CompletionRequest {
        text: &query.text,
        offset: query.offset,
        path,
        keyword_case: query.config.pipeline.style.keyword_case,
        snippets: query.snippets,
        call_arguments: query.call_arguments,
        trigger: query.trigger,
        config: &query.config.pipeline,
        listing,
        classes: Some(classes),
        relations,
    }
}

/// The class listing of a session for a request that must have an answer, such
/// as a quick fix: it asks for the listing as [`compute_completion`] does, and
/// waits, until `deadline`, for each entry that has no list yet, and for an
/// entry whose list is stale only when `wait_for_stale` is set. A listing that
/// is not whole because it met its bounds is returned at once.
pub struct WaitingCatalog<'a> {
    pub bases: &'a Bases,
    pub fs: &'a Arc<dyn oxabl_workspace::FileSystem>,
    pub watched: Option<&'a Path>,
    pub deadline: std::time::Instant,
    pub wait_for_stale: bool,
}

impl WaitingCatalog<'_> {
    /// The listing of `entries`, and whether an entry is still awaiting its
    /// list after the wait: the answer is then not final.
    pub fn listed(&self, entries: &[PathBuf]) -> (oxabl_pipeline::completion::ListedClasses, bool) {
        let listings = &self.bases.classes;
        loop {
            // Read before the question: a walk that ends in between wakes the wait.
            let seen = listings.walks_ended();
            let (listed, awaiting) = listings.ask(self.fs, entries, self.watched);
            let left = self
                .deadline
                .saturating_duration_since(std::time::Instant::now());
            let must_wait = awaiting.no_list || (self.wait_for_stale && awaiting.stale);
            if !must_wait || left.is_zero() {
                return (listed, awaiting.any());
            }
            listings.wait_change(seen, left);
        }
    }
}

impl ClassCatalog for WaitingCatalog<'_> {
    fn classes(&self, entries: &[PathBuf]) -> oxabl_pipeline::completion::ListedClasses {
        self.listed(entries).0
    }
}

impl Bases {
    /// How many class listing walks have ended in this session.
    pub fn class_walks_ended(&self) -> u64 {
        self.classes.walks_ended()
    }

    /// Block until the number of ended walks is not `seen`, or `limit` has
    /// passed. Returns the number then.
    pub fn wait_class_walks(&self, seen: u64, limit: std::time::Duration) -> u64 {
        self.classes.wait_change(seen, limit)
    }

    /// Whether a class listing walk runs for some entry of `entries`.
    pub fn class_walking(&self, entries: &[PathBuf]) -> bool {
        self.classes.walking(entries)
    }
}

/// Answer `query`. `Err` when the root of an include cannot be read.
/// Unguarded: run it inside a panic guard.
pub fn compute_completion(
    bases: &Arc<Bases>,
    query: &CompletionQuery,
) -> Result<CompletionAnswer, String> {
    let listing = CachedListing {
        fs: &*query.config.fs,
        cache: &bases.listings,
    };
    let listing: &dyn DirListing = &listing;
    let catalog = Catalog {
        listings: &bases.classes,
        fs: &query.config.fs,
        watched: query.watched.as_deref(),
    };
    let classes: &dyn ClassCatalog = &catalog;
    // A position that reads no analysis needs no base: a `.` that ends a
    // statement must not start one.
    let newest = bases.newest(&query.key, query.generation);
    let needed = needs(
        &request(query, &query.path, listing, classes, None),
        newest.as_deref().map(Base::prior),
    );
    let relations = needed
        .relations
        .then(|| relations_of(bases, query))
        .flatten();
    let relations = relations.as_deref();
    if !needed.base {
        return Ok(CompletionAnswer {
            list: complete(
                &request(query, &query.path, listing, classes, relations),
                None,
            ),
            // A resolve of a class or a table item reads the newest base.
            base: newest.map_or(0, |base| base.id),
        });
    }
    let found = match &query.key.root {
        None => own_base(bases, query),
        Some(root) => context_base(bases, query, root)?,
    };
    let Some((base, stale)) = found else {
        let list = match query.key.root {
            // The root no longer reads the include: no list.
            Some(_) => None,
            None => complete(
                &request(query, &query.path, listing, classes, relations),
                None,
            ),
        };
        return Ok(CompletionAnswer { list, base: 0 });
    };
    let document = match &query.key.root {
        None => base.root.clone(),
        Some(_) => spelled_as_expanded(&base.expansion, &base.root, &query.path),
    };
    let list = with_base(&base, |navigation| {
        let fragment = query.key.root.is_none() && oxabl_workspace::is_include_fragment(&document);
        // Answers about classes that a file change made wrong are dropped.
        let memo = base.classes.at(bases.class_epoch.load(Ordering::SeqCst));
        let completion = CompletionBase {
            navigation,
            text: &base.text,
            fragment,
            stale,
            tokens: Some(base.tokens()),
            classes: Some(memo),
            callees: query.fills().then(|| base.callees(navigation)),
        };
        complete(
            &request(query, &document, listing, classes, relations),
            Some(&completion),
        )
    })
    .flatten();
    Ok(CompletionAnswer {
        list,
        base: base.id,
    })
}

/// The relations between tables that the join items of `query` read.
fn relations_of(bases: &Bases, query: &CompletionQuery) -> Option<Arc<Relations>> {
    crate::relations::for_completion(
        query.usage.as_ref()?,
        &bases.names,
        &query.config.pipeline,
        query.generation.1,
    )
}

/// The base of a document that is its own root: the newest one, made now
/// when there is none. A stale one starts a refresh. `None` when the
/// preprocessing of the document failed.
fn own_base(bases: &Arc<Bases>, query: &CompletionQuery) -> Option<(Arc<Base>, bool)> {
    if let Some(base) = bases.newest_read(&query.key, query.generation) {
        let disk_changed = base.disk_changed();
        if (disk_changed || base.text != query.text)
            && let Some(token) = bases.claim_refresh(&query.key)
        {
            let config = query.config.clone();
            let path = query.path.clone();
            let text = Arc::clone(&query.text);
            let generation = query.generation;
            refresh(
                bases,
                RefreshJob {
                    key: &query.key,
                    token,
                    text: Arc::clone(&query.text),
                    callees: query.fills(),
                },
                move |id| make_own_base(&config, &path, text, id, generation),
            );
        }
        return Some((base, disk_changed));
    }
    oxabl_common::hold_if_injected(BASE_SITE, &query.text);
    let epoch = bases.epoch();
    let base = Arc::new(make_own_base(
        &query.config,
        &query.path,
        Arc::clone(&query.text),
        bases.next_id(),
        query.generation,
    )?);
    bases.store_made(&query.key, Arc::clone(&base), epoch);
    Some((base, false))
}

/// The analysis of `text`, the document at `path` as its own root. Its
/// includes are read from disk, as diagnostics read them.
fn make_own_base(
    config: &AnalysisConfig,
    path: &Path,
    text: Arc<str>,
    id: u64,
    generation: (u64, u32),
) -> Option<Base> {
    let run = config.lint_pipeline().with_define_record(true);
    let handle = run.with_file(path);
    let expansion = handle.expand(&text);
    let model = handle.navigation_model(&expansion)?;
    Some(Base {
        id,
        text,
        root: path.to_path_buf(),
        root_text: None,
        overlay: HashMap::new(),
        model: Arc::new(model),
        expansion: Arc::new(expansion),
        config: config.clone(),
        generation,
        tokens: OnceLock::new(),
        classes: ClassMemo::default(),
        callees: OnceLock::new(),
        disk_changed: AtomicBool::new(false),
    })
}

/// Make a fresh base, numbered `token`, in the background with `make` and
/// keep it.
struct RefreshJob<'a> {
    key: &'a BaseKey,
    token: u64,
    text: Arc<str>,
    callees: bool,
}

fn refresh(
    bases: &Arc<Bases>,
    job: RefreshJob<'_>,
    make: impl FnOnce(u64) -> Option<Base> + Send + 'static,
) {
    let RefreshJob {
        key,
        token,
        text,
        callees,
    } = job;
    let claim = ClaimGuard::new(bases, key, token);
    // A thread that cannot start drops the closure and so the claim.
    oxabl_common::stack::builder()
        .name("oxabl-completion-refresh".to_string())
        .spawn({
            let bases = Arc::clone(bases);
            let key = key.clone();
            move || {
                let _claim = claim;
                oxabl_common::hold_if_injected(REFRESH_SITE, &text);
                let stored = oxabl_common::catch_panic(|| {
                    oxabl_common::panic_if_injected(REFRESH_SITE, &text);
                    build_and_store(&bases, &key, token, callees, make);
                });
                if let Err(panic) = stored {
                    crate::stderr::log(&format!("oxabl: a completion refresh failed: {panic}"));
                }
            }
        })
        .ok();
}

/// Make a base with `make`, give it what a request reads first, and keep it as
/// the newest of `key` when the claim of `token` still holds the slot. The
/// caller's guard ends the claim.
fn build_and_store(
    bases: &Arc<Bases>,
    key: &BaseKey,
    token: u64,
    callees: bool,
    make: impl FnOnce(u64) -> Option<Base>,
) {
    let epoch = bases.epoch();
    if let Ok(Some(base)) = oxabl_common::catch_panic(|| make(token)) {
        base.tokens();
        if callees {
            with_base(&base, |navigation| {
                base.callees(navigation);
            });
        }
        bases.store_refreshed(key, token, Arc::new(base), epoch);
    }
}

/// The base of an include in the selected root `root`, and whether it is
/// older than a file it read. `Ok(None)` when no base can be made: the
/// preprocessing of the root failed, or it no longer reads the include, and
/// then the answer is `null`.
///
/// A base whose root or other open includes changed is still read, marked
/// stale, while a refresh makes the new one: only the preprocessing runs on
/// the request's thread, to see that the root still reads the include.
fn context_base(
    bases: &Arc<Bases>,
    query: &CompletionQuery,
    root: &Path,
) -> Result<Option<(Arc<Base>, bool)>, String> {
    let fs = OverlayFs {
        overlay: query.overlay.clone(),
        inner: Arc::clone(&query.config.fs),
    };
    let root_text = fs
        .read(root)
        .map_err(|error| format!("cannot read {}: {error}", root.display()))?;
    if let Some(base) = bases.newest(&query.key, query.generation) {
        let others_changed = base.root_text.as_deref() != Some(&*root_text)
            || base.disk_changed()
            || includes_changed(&base, &query.overlay, &query.path);
        if others_changed && !still_reads(&query.config, &fs, root, &root_text, &query.path) {
            return Ok(None);
        }
        if (others_changed || base.text != query.text)
            && let Some(token) = bases.claim_refresh(&query.key)
        {
            let config = query.config.clone();
            let path = query.path.clone();
            let root = root.to_path_buf();
            let generation = query.generation;
            refresh(
                bases,
                RefreshJob {
                    key: &query.key,
                    token,
                    text: Arc::clone(&query.text),
                    callees: query.fills(),
                },
                move |id| make_context_base(&config, &path, &root, fs, id, generation),
            );
        }
        return Ok(Some((base, others_changed)));
    }
    let epoch = bases.epoch();
    let made = make_context_base(
        &query.config,
        &query.path,
        root,
        fs,
        bases.next_id(),
        query.generation,
    );
    let Some(base) = made else {
        return Ok(None);
    };
    let base = Arc::new(base);
    bases.store_made(&query.key, Arc::clone(&base), epoch);
    Ok(Some((base, false)))
}

/// Whether an include of `base` other than the document is open now with
/// text other than the analysis read.
fn includes_changed(base: &Base, overlay: &HashMap<PathBuf, Arc<str>>, document: &Path) -> bool {
    let document = canonical_path(document);
    base.expansion
        .dependency_paths()
        .iter()
        .map(|path| canonical_path(path))
        .filter(|path| *path != document)
        .any(|path| base.overlay.get(&path) != overlay.get(&path))
}

/// Whether `root_text` still reads the include at `path`: the preprocessing
/// alone, with no analysis.
fn still_reads(
    config: &AnalysisConfig,
    fs: &OverlayFs,
    root: &Path,
    root_text: &str,
    path: &Path,
) -> bool {
    let run = LintPipeline::new(&config.pipeline, fs).with_preprocess(config.preprocess);
    let expansion = run.with_file(root).expand(root_text);
    reads(&expansion, path)
}

fn reads(expansion: &Expansion, path: &Path) -> bool {
    let include = canonical_path(path);
    !expansion.preprocessing_failed()
        && expansion
            .dependency_paths()
            .iter()
            .any(|path| canonical_path(path) == include)
}

fn make_context_base(
    config: &AnalysisConfig,
    path: &Path,
    root: &Path,
    fs: OverlayFs,
    id: u64,
    generation: (u64, u32),
) -> Option<Base> {
    let root_text = fs.read(root).ok()?;
    let run = LintPipeline::new(&config.pipeline, &fs)
        .with_preprocess(config.preprocess)
        .with_branch_tracking(true)
        .with_define_record(true);
    let handle = run.with_file(root);
    let expansion = handle.expand(&root_text);
    if !reads(&expansion, path) {
        return None;
    }
    let spelled = spelled_as_expanded(&expansion, root, path);
    let text = fs.read(&spelled).ok()?;
    let model = handle.navigation_model(&expansion)?;
    drop(handle);
    drop(run);
    Some(Base {
        id,
        text,
        root: root.to_path_buf(),
        root_text: Some(root_text),
        overlay: fs.overlay,
        model: Arc::new(model),
        expansion: Arc::new(expansion),
        config: config.clone(),
        generation,
        tokens: OnceLock::new(),
        classes: ClassMemo::default(),
        callees: OnceLock::new(),
        disk_changed: AtomicBool::new(false),
    })
}

/// Run `answer` over a [`Navigation`] of `base`, with the pipeline's own run
/// index. `None` when the base's expansion has no text.
fn with_base<T>(base: &Base, answer: impl FnOnce(&Navigation<'_, '_>) -> T) -> Option<T> {
    let fs = OverlayFs {
        overlay: base.overlay.clone(),
        inner: Arc::clone(&base.config.fs),
    };
    let run = LintPipeline::new(&base.config.pipeline, &fs).with_preprocess(base.config.preprocess);
    let handle = run.with_file(&base.root);
    let file_of = |_| None;
    let navigation = handle.navigation_with(&base.expansion, Arc::clone(&base.model), &file_of)?;
    Some(answer(&navigation))
}

/// What `completionItem/resolve` asks for one item.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ResolveQuery {
    /// An entry of the keyword documentation index.
    Doc(u16),
    /// An attribute or a method of a handle type, or a member of a built-in
    /// class (`ItemData::Reference`).
    Reference(String),
    /// A symbol of base `base`.
    Symbol { base: u64, symbol: u32 },
    /// A table of the schema of base `base`, by its raw id.
    Table { base: u64, table: u32 },
    /// Field `field` of a table of the schema of base `base`.
    Field { base: u64, table: u32, field: u32 },
    /// A program or include file, as the item writes it, under an include
    /// path entry. `base` reads the doc of its header.
    Path {
        base: Option<u64>,
        path: String,
        entry: PathBuf,
    },
    /// A class of the workspace by its full name, in the include paths of
    /// base `base`.
    Class { base: u64, name: String },
    /// The member `name` (of a kind that `ItemData::Member` names) of the
    /// class `class` of the workspace, in the include paths of base `base`.
    Member {
        base: u64,
        class: String,
        kind: String,
        name: String,
    },
}

/// What resolve adds to an item.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Resolved {
    /// The Markdown documentation: none when there is none, or the base of a
    /// symbol or a table is no longer kept.
    pub documentation: Option<String>,
    /// Every declaration of the name says that it is deprecated.
    pub deprecated: bool,
}

/// The documentation of an item, its doc comment last. Unguarded: run it
/// inside a panic guard.
pub fn compute_resolve(bases: &Bases, query: ResolveQuery) -> Resolved {
    let plain = |documentation| Resolved {
        documentation,
        deprecated: false,
    };
    match query {
        ResolveQuery::Doc(doc) => plain(keyword_documentation(doc)),
        ResolveQuery::Reference(key) => plain(reference_documentation(&key)),
        ResolveQuery::Table { base, table } => plain(
            bases
                .by_id(base)
                .and_then(|base| table_documentation(&base.config.pipeline.schema, table, None)),
        ),
        ResolveQuery::Field { base, table, field } => plain(bases.by_id(base).and_then(|base| {
            table_documentation(&base.config.pipeline.schema, table, Some(field))
        })),
        ResolveQuery::Symbol { base, symbol } => resolved_in(bases, Some(base), |navigation| {
            let shown = symbol_documentation(navigation, symbol);
            (shown, navigation.symbol_item_doc(symbol))
        }),
        ResolveQuery::Member {
            base,
            class,
            kind,
            name,
        } => resolved_in(bases, Some(base), |navigation| {
            let shown = member_documentation(navigation, &class, &kind, &name);
            (shown, navigation.member_item_doc(&class, &kind, &name))
        }),
        ResolveQuery::Class { base, name } => resolved_in(bases, Some(base), |navigation| {
            (None, navigation.class_item_doc(&name))
        }),
        ResolveQuery::Path { base, path, entry } => {
            let shown = path_documentation(&path, &entry);
            let file = entry.join(&path);
            let mut resolved = resolved_in(bases, base, |navigation| {
                (Some(shown.clone()), navigation.program_item_doc(&file))
            });
            resolved.documentation.get_or_insert(shown);
            resolved
        }
    }
}

/// What `answer` reads in base `base`: the text of the item and its doc.
fn resolved_in(
    bases: &Bases,
    base: Option<u64>,
    answer: impl FnOnce(&Navigation<'_, '_>) -> (Option<String>, ItemDoc),
) -> Resolved {
    let Some(base) = base.and_then(|base| bases.by_id(base)) else {
        return Resolved::default();
    };
    let Some((shown, doc)) = with_base(&base, answer) else {
        return Resolved::default();
    };
    let parts: Vec<String> = [shown, doc.markdown].into_iter().flatten().collect();
    Resolved {
        documentation: (!parts.is_empty()).then(|| parts.join("\n\n---\n\n")),
        deprecated: doc.deprecated,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn key() -> BaseKey {
        BaseKey {
            document: "file:///a.p".to_string(),
            root: None,
        }
    }

    fn open(bases: &Bases) {
        bases.slots().insert(key(), Slot::default());
    }

    /// A file system that counts the reads of its files.
    struct Counted {
        files: std::sync::Mutex<oxabl_workspace::InMemoryFileSystem>,
        reads: std::sync::atomic::AtomicUsize,
    }

    impl FileSystem for Counted {
        fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
            self.reads.fetch_add(1, Ordering::SeqCst);
            self.files.lock().unwrap().read(path)
        }
        fn exists(&self, path: &Path) -> bool {
            self.files.lock().unwrap().exists(path)
        }
        fn list_dir(&self, dir: &Path) -> Option<Vec<oxabl_workspace::DirEntry>> {
            self.files.lock().unwrap().list_dir(dir)
        }
    }

    #[test]
    fn a_changed_class_file_is_read_once_for_each_listing_above_it() {
        let mut files = oxabl_workspace::InMemoryFileSystem::default();
        files.insert(PathBuf::from("/w/app/Util.cls"), "CLASS app.Util:\n");
        let counted = Arc::new(Counted {
            files: std::sync::Mutex::new(files),
            reads: Default::default(),
        });
        let fs: Arc<dyn FileSystem> = counted.clone();
        let bases = Bases::default();
        let seen = bases.class_walks_ended();
        bases.classes.classes(&fs, &[PathBuf::from("/w")], None);
        let ended = bases
            .classes
            .wait_change(seen, std::time::Duration::from_secs(60));
        assert!(ended > seen, "the walk did not end");
        let walked = counted.reads.load(Ordering::SeqCst);
        bases.refresh_classes(&[PathBuf::from("/w/app/Util.cls")]);
        assert_eq!(counted.reads.load(Ordering::SeqCst) - walked, 1);
    }

    #[test]
    fn a_refresh_of_a_closed_document_leaves_the_new_claim_running() {
        let bases = Bases::default();
        open(&bases);
        let old = bases.claim_refresh(&key()).expect("the first claim");
        assert_eq!(bases.claim_refresh(&key()), None, "one refresh at a time");
        bases.forget(&key().document);
        assert_eq!(bases.claim_refresh(&key()), None, "no slot after a close");
        open(&bases);
        let new = bases
            .claim_refresh(&key())
            .expect("a claim of the new slot");
        bases.end_claim(&key(), old);
        assert_eq!(
            bases.claim_refresh(&key()),
            None,
            "the old refresh ended the new one's claim"
        );
        bases.end_claim(&key(), new);
        assert!(bases.claim_refresh(&key()).is_some());
    }

    #[test]
    fn a_base_older_than_four_unread_ones_is_outranked() {
        let bases = Bases::default();
        let key_of = |n: u64| BaseKey {
            document: format!("file:///d{n}.p"),
            root: None,
        };
        for n in 0..5 {
            let slot = Slot {
                opened: n + 1,
                unread: n >= 1,
                ..Slot::default()
            };
            bases.slots().insert(key_of(n), slot);
        }
        assert!(bases.outranked(&key_of(0)), "four newer unread bases");
        assert!(!bases.outranked(&key_of(1)), "three newer unread bases");
        // A base that a request read holds no place.
        bases.slots().get_mut(&key_of(4)).unwrap().unread = false;
        assert!(!bases.outranked(&key_of(0)));
        assert!(bases.outranked(&key_of(99)), "no slot: nothing to make");
    }

    #[test]
    fn a_base_that_ends_after_a_newer_one_is_still_found_by_its_id() {
        let bases = Bases::default();
        bases.slots().insert(key(), Slot::default());
        // The job that started later ends first.
        bases.store_made(&key(), made(4), 0);
        bases.store_made(&key(), made(2), 0);
        assert!(bases.by_id(2).is_some(), "the request's own base is lost");
        assert!(bases.by_id(4).is_some());
        assert_eq!(bases.newest(&key(), (0, 0)).unwrap().id, 4);
        bases.store_made(&key(), made(3), 0);
        assert!(
            bases.by_id(3).is_some(),
            "the newer of two late bases stays"
        );
        assert_eq!(bases.newest(&key(), (0, 0)).unwrap().id, 4);
    }

    fn made(id: u64) -> Arc<Base> {
        let config = AnalysisConfig::default();
        let path = PathBuf::from("/nowhere/a.p");
        let text: Arc<str> = Arc::from("DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
        Arc::new(make_own_base(&config, &path, text, id, (0, 0)).expect("a base"))
    }

    #[test]
    fn a_base_that_a_request_read_holds_no_place_even_when_a_job_stores_next() {
        let bases = Bases::default();
        let key_of = |n: u64| BaseKey {
            document: format!("file:///d{n}.p"),
            root: None,
        };
        // Five unread bases, d0 the oldest opened.
        for n in 0..5 {
            let slot = Slot {
                opened: n + 1,
                unread: true,
                newest: Some(made(n + 1)),
                ..Slot::default()
            };
            bases.slots().insert(key_of(n), slot);
        }
        assert!(bases.newest_read(&key_of(0), (0, 0)).is_some());
        assert!(
            bases.newest_read(&key_of(0), (9, 9)).is_none(),
            "other generation"
        );
        // A sixth job stores: the oldest unread base goes, and not d0's.
        bases.slots().insert(
            key_of(5),
            Slot {
                opened: 6,
                prewarming: Some(77),
                ..Slot::default()
            },
        );
        bases.store_refreshed(&key_of(5), 77, made(9), 0);
        assert!(
            bases.newest(&key_of(0), (0, 0)).is_some(),
            "the base that a request read was evicted"
        );
        assert!(
            bases.newest(&key_of(1), (0, 0)).is_none(),
            "the oldest unread base stays"
        );
    }
}
