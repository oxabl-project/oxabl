//! The first base of a document, made in the background when it opens, so the
//! first completion request finds one (`docs/design/completion.md`, "The base").
//!
//! A job waits in a queue of at most [`MAX_QUEUED`]. The newest document runs
//! first, and a ninth job drops the oldest. At most [`MAX_RUNNING`] jobs run at
//! once, each on a thread that ends when the queue is empty. A request never
//! waits for a job: with no base it makes its own, as before. A job that starts
//! after that base exists, or after the document closed or the configuration
//! changed, makes nothing. A text over [`MAX_PREWARM_BYTES`] gets no job, and
//! the bases that no request has read are kept for the newest
//! [`MAX_UNREAD`] documents only (`Bases::store_refreshed`).
//!
//! A running job holds its own claim on the slot (`Slot::prewarming`), not the
//! refresh claim, so a request that finds a stale base can still start a
//! refresh. The claim ends in a drop guard: a panic cannot leave it held.

use std::collections::VecDeque;
use std::path::PathBuf;
use std::sync::{Arc, Mutex, MutexGuard};

use super::{BASE_SITE, BaseKey, Bases, ClaimGuard, build_and_store, make_own_base};
use crate::db::AnalysisConfig;

/// The hold-marker site of a prewarm job, for the tests that show a request
/// does not wait for it. It also reports a finished job (`OXABL-TEST-COUNT`).
pub const PREWARM_SITE: &str = "completion.prewarm";

/// The count-marker site of the progress lines of a job: it makes a test build
/// log `oxabl-test: completion prewarm queued <uri>` when a job is queued and
/// `... held <uri>` when its hold begins, and a hold ends early when the file
/// `<path>.release` exists, so a test waits on facts and not on time.
pub const PREWARM_EVENTS_SITE: &str = "completion.prewarm-events";

/// The most jobs that analyse at the same time.
const MAX_RUNNING: usize = 2;

/// The most jobs that wait.
const MAX_QUEUED: usize = 8;

/// The most documents whose base no request has read that keep it, the newest
/// opened first. A base of about 10 MB per 10,000 lines would otherwise stay
/// for each open document, used or not.
pub(super) const MAX_UNREAD: usize = 4;

/// The longest text that gets a job. An analysis costs about 10 ms for each
/// 1,000 lines in a release build, so this keeps one job near a second of CPU
/// (`docs/design/completion.md`, "The first base"). A larger document gets its
/// base from its first request.
pub const MAX_PREWARM_BYTES: usize = 1 << 20;

const _: () = assert!(MAX_RUNNING >= 1 && MAX_RUNNING <= MAX_QUEUED);
const _: () = assert!(MAX_UNREAD >= 1 && MAX_UNREAD <= MAX_QUEUED);

/// The inputs of the base of one document, copied from the client's thread.
pub struct PrewarmJob {
    pub key: BaseKey,
    /// The document's path, canonical.
    pub path: PathBuf,
    pub text: Arc<str>,
    pub config: AnalysisConfig,
    /// The session's configuration generation and schema revision.
    pub generation: (u64, u32),
    /// The client takes the call fill, so the base keeps its callees.
    pub callees: bool,
}

#[derive(Default)]
struct State {
    /// Oldest first.
    queue: VecDeque<PrewarmJob>,
    running: usize,
}

#[derive(Default)]
pub(super) struct Prewarm {
    state: Mutex<State>,
}

impl Prewarm {
    fn state(&self) -> MutexGuard<'_, State> {
        self.state.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Queue `job`, instead of an older one for the same document. `true`
    /// when the caller must start a worker.
    fn submit(&self, job: PrewarmJob) -> bool {
        let mut state = self.state();
        state.queue.retain(|queued| queued.key != job.key);
        state.queue.push_back(job);
        if state.queue.len() > MAX_QUEUED {
            state.queue.pop_front();
        }
        assert!(state.queue.len() <= MAX_QUEUED);
        assert!(state.running <= MAX_RUNNING);
        if state.running < MAX_RUNNING {
            state.running += 1;
            return true;
        }
        false
    }

    /// The newest job, or `None` and the worker is counted out.
    fn next(&self) -> Option<PrewarmJob> {
        let mut state = self.state();
        let job = state.queue.pop_back();
        if job.is_none() {
            assert!(state.running > 0, "a worker that is not counted asked");
            state.running -= 1;
        }
        assert!(state.running <= MAX_RUNNING);
        job
    }

    fn worker_failed(&self) {
        let mut state = self.state();
        assert!(state.running > 0, "a worker that is not counted failed");
        state.running -= 1;
    }

    /// Drop every waiting job: the slots they would store into are gone.
    pub(super) fn clear(&self) {
        self.state().queue.clear();
    }

    /// Drop the waiting jobs of `document`.
    pub(super) fn cancel(&self, document: &str) {
        self.state()
            .queue
            .retain(|queued| queued.key.document != document);
    }
}

impl Bases {
    /// Make the base of a document that just opened, in the background. A
    /// text over [`MAX_PREWARM_BYTES`] gets none.
    pub fn prewarm(self: &Arc<Self>, job: PrewarmJob) {
        if job.text.len() > MAX_PREWARM_BYTES {
            return;
        }
        // The slot is what a finished job stores into: a close removes it.
        let opened = self.next_id();
        self.slots().entry(job.key.clone()).or_default().opened = opened;
        log_event(&job.text, "queued", &job.key.document);
        if !self.prewarm.submit(job) {
            return;
        }
        let bases = Arc::clone(self);
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-completion-prewarm".to_string())
            .spawn(move || {
                while let Some(job) = bases.prewarm.next() {
                    // A panic of one job must not end the worker. No client
                    // waits for the job, so the log is the only report.
                    if let Err(panic) = oxabl_common::catch_panic(|| run(&bases, job)) {
                        crate::stderr::log(&format!("oxabl: a completion prewarm failed: {panic}"));
                    }
                }
            });
        if spawned.is_err() {
            self.prewarm.worker_failed();
        }
    }

    /// Drop the waiting prewarm job of an edited document: a request makes
    /// the base of the text it reads. A job that runs already ends as a base
    /// of the older text, which a request maps its cursor into.
    pub fn cancel_prewarm(&self, document: &str) {
        self.prewarm.cancel(document);
    }
}

fn run(bases: &Arc<Bases>, job: PrewarmJob) {
    let PrewarmJob {
        key,
        path,
        text,
        config,
        generation,
        callees,
    } = job;
    let Some(token) = bases.claim_prewarm(&key) else {
        return;
    };
    let _claim = ClaimGuard::new(bases, &key, token);
    oxabl_common::hold_if_injected(BASE_SITE, &text);
    oxabl_common::hold_if_injected_unless(
        PREWARM_SITE,
        &text,
        || log_event(&text, "held", &key.document),
        || released(&path),
    );
    oxabl_common::panic_if_injected(PREWARM_SITE, &text);
    // A request that came meanwhile made its own base, or the base would not
    // stay: newer documents hold the places of the unread bases.
    if bases.newest(&key, generation).is_some() || bases.outranked(&key) {
        report(&text, "not needed", &key.document);
        return;
    }
    build_and_store(bases, &key, token, callees, {
        let text = Arc::clone(&text);
        move |id| make_own_base(&config, &path, text, id, generation)
    });
    report(&text, "made", &key.document);
}

/// Whether the test made the file `<path>.release`, which ends a hold.
fn released(path: &std::path::Path) -> bool {
    let mut name = path.as_os_str().to_owned();
    name.push(".release");
    std::path::Path::new(&name).exists()
}

/// Tell a test that asks for it (`OXABL-TEST-COUNT:completion.prewarm-events`)
/// that `document` was queued or that its job is held.
fn log_event(text: &str, event: &str, document: &str) {
    if oxabl_common::count_requested(PREWARM_EVENTS_SITE, text) {
        crate::stderr::log(&format!(
            "oxabl-test: completion prewarm {event} {document}"
        ));
    }
}

/// Tell a test that asks for it (`OXABL-TEST-COUNT:completion.prewarm`) how a
/// job ended, or that the base of `document` was dropped.
pub(super) fn report(text: &str, outcome: &str, document: &str) {
    if oxabl_common::count_requested(PREWARM_SITE, text) {
        crate::stderr::log(&format!(
            "oxabl-test: completion base prewarm {outcome} {document}"
        ));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn job(document: &str) -> PrewarmJob {
        PrewarmJob {
            key: BaseKey {
                document: document.to_string(),
                root: None,
            },
            path: PathBuf::from(document),
            text: Arc::from(""),
            config: AnalysisConfig::default(),
            generation: (0, 0),
            callees: false,
        }
    }

    fn documents(prewarm: &Prewarm) -> Vec<String> {
        prewarm
            .state()
            .queue
            .iter()
            .map(|job| job.key.document.clone())
            .collect()
    }

    #[test]
    fn the_newest_document_runs_first_and_the_ninth_drops_the_oldest() {
        let prewarm = Prewarm::default();
        let started: Vec<bool> = (0..10)
            .map(|n| prewarm.submit(job(&format!("d{n}"))))
            .collect();
        assert_eq!(
            started.iter().filter(|started| **started).count(),
            MAX_RUNNING
        );
        assert_eq!(documents(&prewarm).len(), MAX_QUEUED);
        assert_eq!(documents(&prewarm)[0], "d2", "d0 and d1 were dropped");
        assert_eq!(prewarm.next().unwrap().key.document, "d9");
        assert_eq!(prewarm.next().unwrap().key.document, "d8");
    }

    #[test]
    fn a_second_job_of_a_document_replaces_the_first_and_a_cancel_drops_it() {
        let prewarm = Prewarm::default();
        prewarm.submit(job("a"));
        prewarm.submit(job("b"));
        prewarm.submit(job("a"));
        assert_eq!(documents(&prewarm), ["b", "a"]);
        prewarm.cancel("b");
        assert_eq!(documents(&prewarm), ["a"]);
    }

    #[test]
    fn a_worker_that_finds_no_job_is_counted_out() {
        let prewarm = Prewarm::default();
        assert!(prewarm.submit(job("a")));
        assert!(prewarm.next().is_some());
        assert!(prewarm.next().is_none());
        assert!(prewarm.submit(job("b")), "a new worker may start");
    }

    #[test]
    #[should_panic(expected = "not counted")]
    fn a_worker_that_was_never_counted_cannot_fail() {
        Prewarm::default().worker_failed();
    }

    #[test]
    #[should_panic(expected = "not counted")]
    fn a_worker_that_was_never_counted_cannot_ask_for_a_job() {
        Prewarm::default().next();
    }

    #[test]
    fn a_clear_of_the_bases_drops_every_waiting_job() {
        let bases = Bases::default();
        bases.prewarm.submit(job("a"));
        bases.prewarm.submit(job("b"));
        bases.prewarm.submit(job("c"));
        bases.clear();
        assert!(documents(&bases.prewarm).is_empty());
    }
}
