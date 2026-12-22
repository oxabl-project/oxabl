//! `fetch`: the client's stream of outcomes, delivered one by one.

use oxabl_common::test_tally;
use std::collections::BTreeMap;
use std::path::Path;

use oxabl_build::cache::{FetchOutcome, FetchRequest, MissReason};
use oxabl_cache_client as client;

use crate::RemoteCache;
use crate::convert::{client_key, client_path, miss_reason, origin, seam_key, seam_path};

/// A request the client can take, or the miss that the build records for it.
fn request(request: &FetchRequest) -> Result<client::FetchRequest, FetchOutcome> {
    let expect: Option<Vec<_>> = request.expect.iter().map(client_path).collect();
    match expect {
        Some(expect) => Ok(client::FetchRequest {
            key: client_key(request.key),
            expect: Some(expect),
        }),
        None => Err(FetchOutcome::Miss {
            key: request.key,
            reason: MissReason::PathMismatch,
        }),
    }
}

fn outcome(outcome: client::FetchOutcome) -> FetchOutcome {
    match outcome {
        client::FetchOutcome::Installed {
            key,
            files,
            provenance,
        } => FetchOutcome::Installed {
            key: seam_key(key),
            files: files.iter().map(|file| seam_path(&file.path)).collect(),
            origin: origin(&provenance),
        },
        client::FetchOutcome::Miss { key, reason } => FetchOutcome::Miss {
            key: seam_key(key),
            reason: miss_reason(reason),
        },
    }
}

/// One line about the misses that are not plain absence.
fn trouble(misses: &BTreeMap<&'static str, usize>, asked: usize) -> Option<String> {
    let total: usize = misses.values().sum();
    if total == 0 {
        return None;
    }
    let parts: Vec<String> = misses
        .iter()
        .map(|(reason, count)| format!("{count} {reason}"))
        .collect();
    Some(format!(
        "the remote cache could not give {total} of {asked} keys ({}); those units compile",
        parts.join(", ")
    ))
}

fn name(reason: MissReason) -> Option<&'static str> {
    match reason {
        MissReason::NotFound | MissReason::PathMismatch => None,
        MissReason::Corrupt => Some("corrupt"),
        MissReason::Untrusted => Some("untrusted"),
        MissReason::InstallFailed => Some("install failed"),
        MissReason::Unreadable => Some("unreadable"),
        MissReason::Unavailable => Some("unavailable"),
        MissReason::Timeout => Some("timed out"),
    }
}

pub fn run(
    remote: &RemoteCache,
    requests: Vec<FetchRequest>,
    stage: &Path,
    on_outcome: &mut dyn FnMut(FetchOutcome),
) {
    let asked = requests.len();
    let mut taken = Vec::with_capacity(asked);
    for one in &requests {
        match request(one) {
            Ok(request) => taken.push(request),
            Err(miss) => on_outcome(miss),
        }
    }
    let mut options = client::FetchOptions::new(stage.to_path_buf());
    options.durability = client::Durability::Caller;
    options.idle_timeout = remote.idle_timeout;
    test_tally::within(
        || format!("{}ms", options.idle_timeout.as_millis()),
        || test_tally::count("remote.fetch_idle_timeout"),
    );
    let mut misses: BTreeMap<&'static str, usize> = BTreeMap::new();
    let taken_count = taken.len();
    let (mut answered, mut cancelled) = (0, false);
    remote.runtime.block_on(async {
        // The client counts the time it waits for room in its outcome buffer as
        // progress, so a slow reader here never times the fetch out.
        let mut fetch = remote.cache.fetch(taken, options);
        loop {
            let next = tokio::select! {
                next = fetch.next() => next,
                () = remote.cancel.notified() => {
                    cancelled = true;
                    None
                }
            };
            let Some(next) = next else { break };
            answered += 1;
            let next = outcome(next);
            if let FetchOutcome::Miss { reason, .. } = &next
                && let Some(reason) = name(*reason)
            {
                *misses.entry(reason).or_default() += 1;
            }
            on_outcome(next);
        }
    });
    if let Some(note) = trouble(&misses, asked) {
        remote.notes.push(note);
    }
    // The client answers every key it takes once, so a key without an answer
    // is a fault of the client, never a plain miss.
    if !cancelled && answered < taken_count {
        remote.notes.push(format!(
            "the remote cache gave no answer for {} of {asked} keys; those units compile",
            taken_count - answered
        ));
    }
}
