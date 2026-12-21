//! Which `.df` jobs run now (`docs/design/df-documents.md`, "Bounds").
//!
//! A job is the lint of a document or the parse of its text. The rules:
//!
//! - At most one job of a kind runs for each document. A job that is due while
//!   one runs marks the document dirty, and it starts again when the running one
//!   ends, with the newest text.
//! - At most `cap` jobs of a kind run at the same time. The others wait in a
//!   queue, and the one that asked last starts first, because it holds the text
//!   that the editor shows now.
//!
//! The type holds no thread and no text: the caller starts what [`Jobs::request`]
//! and [`Jobs::finished`] name, and says when each ended.

use std::collections::{HashSet, VecDeque};

use lsp_types::Uri;

pub(crate) struct Jobs {
    cap: usize,
    running: HashSet<Uri>,
    /// Documents that asked again while their job ran.
    dirty: HashSet<Uri>,
    /// Documents that wait for a place, the newest last.
    queue: VecDeque<Uri>,
}

impl Jobs {
    pub(crate) fn new(cap: usize) -> Self {
        assert!(cap > 0);
        Jobs {
            cap,
            running: HashSet::new(),
            dirty: HashSet::new(),
            queue: VecDeque::new(),
        }
    }

    /// `uri` needs a job. Gives the documents whose job starts now: not `uri`
    /// when its job runs (it starts again when that one ends) or when no place is
    /// free.
    #[must_use]
    pub(crate) fn request(&mut self, uri: Uri) -> Vec<Uri> {
        self.enqueue(uri);
        self.start()
    }

    /// The job of `uri` ended, and so did its place. Gives the documents whose job
    /// starts now.
    #[must_use]
    pub(crate) fn finished(&mut self, uri: &Uri) -> Vec<Uri> {
        let was_running = self.running.remove(uri);
        assert!(was_running, "a job ended that was not running");
        if self.dirty.remove(uri) {
            self.enqueue(uri.clone());
        }
        self.start()
    }

    /// The document is closed: nothing waits for it. A job that runs is left to
    /// end, and the caller drops its result.
    pub(crate) fn forget(&mut self, uri: &Uri) {
        self.dirty.remove(uri);
        self.queue.retain(|waiting| waiting != uri);
    }

    /// Whether a job of `uri` runs, waits or will start again.
    pub(crate) fn pending(&self, uri: &Uri) -> bool {
        self.running.contains(uri) || self.dirty.contains(uri) || self.queue.contains(uri)
    }

    /// The jobs that run now.
    #[cfg(test)]
    pub(crate) fn running(&self) -> usize {
        self.running.len()
    }

    fn enqueue(&mut self, uri: Uri) {
        if self.running.contains(&uri) {
            self.dirty.insert(uri);
            return;
        }
        self.queue.retain(|waiting| *waiting != uri);
        self.queue.push_back(uri);
    }

    fn start(&mut self) -> Vec<Uri> {
        let mut starts = Vec::new();
        while self.running.len() < self.cap {
            let Some(uri) = self.queue.pop_back() else {
                break;
            };
            self.running.insert(uri.clone());
            starts.push(uri);
        }
        assert!(self.running.len() <= self.cap);
        starts
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::str::FromStr;

    fn uri(name: &str) -> Uri {
        Uri::from_str(&format!("file:///{name}.df")).unwrap()
    }

    #[test]
    fn a_request_while_the_job_runs_starts_one_more_when_it_ends() {
        let mut jobs = Jobs::new(2);
        assert_eq!(jobs.request(uri("a")), [uri("a")]);
        for _ in 0..10 {
            assert!(jobs.request(uri("a")).is_empty());
        }
        assert_eq!(jobs.finished(&uri("a")), [uri("a")], "one more, not ten");
        assert!(jobs.finished(&uri("a")).is_empty());
        assert!(!jobs.pending(&uri("a")));
    }

    #[test]
    fn at_most_cap_jobs_run_and_the_newest_waiting_one_starts_first() {
        let mut jobs = Jobs::new(2);
        assert_eq!(jobs.request(uri("a")), [uri("a")]);
        assert_eq!(jobs.request(uri("b")), [uri("b")]);
        for name in ["c", "d", "e"] {
            assert!(jobs.request(uri(name)).is_empty());
        }
        assert_eq!(jobs.running(), 2);
        assert_eq!(jobs.finished(&uri("a")), [uri("e")]);
        assert_eq!(jobs.finished(&uri("b")), [uri("d")]);
        assert_eq!(jobs.running(), 2);
    }

    #[test]
    fn a_waiting_document_that_asks_again_waits_once() {
        let mut jobs = Jobs::new(1);
        let _ = jobs.request(uri("a"));
        assert!(jobs.request(uri("b")).is_empty());
        assert!(jobs.request(uri("c")).is_empty());
        assert!(jobs.request(uri("b")).is_empty());
        // `b` asked last, so it starts first, and only once.
        assert_eq!(jobs.finished(&uri("a")), [uri("b")]);
        assert_eq!(jobs.finished(&uri("b")), [uri("c")]);
        assert!(jobs.finished(&uri("c")).is_empty());
    }

    #[test]
    fn a_closed_document_waits_no_more_and_a_running_job_is_left_to_end() {
        let mut jobs = Jobs::new(1);
        let _ = jobs.request(uri("a"));
        let _ = jobs.request(uri("a"));
        let _ = jobs.request(uri("b"));
        jobs.forget(&uri("a"));
        jobs.forget(&uri("b"));
        assert!(jobs.pending(&uri("a")), "its job still runs");
        assert!(!jobs.pending(&uri("b")));
        assert!(
            jobs.finished(&uri("a")).is_empty(),
            "no restart after close"
        );
    }
}
