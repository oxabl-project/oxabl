//! The installer: moves fetched sets from the stage to their final paths, one
//! batch at a time, after one flush of the batch (`syncfs` on Unix).

use std::fs::File;
use std::io::Read;
use std::path::Path;
use std::sync::mpsc::{Receiver, Sender};

use super::next_batch;
use crate::cache::{
    ArtifactFileRef, ArtifactPath, ArtifactSetRef, CompileKey, Origin, RemoteOrigin,
};
use crate::files::flush_batch;
use crate::output::promote;
use crate::refresh::parallel;
use crate::run::context::{Ctx, FetchPlan};
use crate::run::types::{Hit, Msg};
use crate::store::decode_messages;
use crate::worker::compile::CompilerMessage;

/// A set the cache installed in the stage with the expected files.
pub struct Arrival {
    pub unit: u32,
    pub key: CompileKey,
    pub origin: Origin,
}

/// Installs every batch from `arrived` and answers each of its units. A set
/// reaches its final paths only after its bytes are durable: a batch whose
/// flush fails is a miss for each unit. After a cancel, nothing more is
/// installed or answered.
pub fn run(
    ctx: &Ctx<'_>,
    plan: &FetchPlan,
    tx: &Sender<Msg>,
    arrived: &Receiver<Arrival>,
    fills: &Sender<(ArtifactSetRef, RemoteOrigin)>,
) {
    while let Some(batch) = next_batch(arrived) {
        if ctx.cancel.is_cancelled() {
            return;
        }
        let durable = flush_batch(&plan.stage, [plan.stage.clone()]).is_ok();
        let installed = parallel::map(&batch, |arrival| {
            match (ctx.cancel.is_cancelled(), durable) {
                (true, _) => None,
                (false, true) => Some(install(ctx, plan, arrival)),
                (false, false) => Some(None),
            }
        });
        for (arrival, installed) in batch.iter().zip(installed) {
            let Some(installed) = installed else {
                continue;
            };
            let hit = installed.map(|(hit, fill)| {
                if let Some(fill) = fill {
                    let _ = fills.send(fill);
                }
                hit
            });
            let _ = tx.send(Msg::Fetched {
                unit: arrival.unit,
                hit,
            });
        }
    }
}

/// The largest messages file of a set that a build reads: the most messages
/// a set keeps, each at the length of the longest line of the protocol.
const MAX_MESSAGES_BYTES: u64 = 16 * 1024 * 1024;

/// The messages of a set in the stage, with the size and hash of the file.
/// `None` when the file cannot be read or is not a messages file: the set is
/// then a miss.
fn staged_messages(file: &Path) -> Option<(Vec<CompilerMessage>, u64, [u8; 32])> {
    let mut bytes = Vec::new();
    File::open(file)
        .ok()?
        .take(MAX_MESSAGES_BYTES + 1)
        .read_to_end(&mut bytes)
        .ok()?;
    let size = u64::try_from(bytes.len()).ok()?;
    if size > MAX_MESSAGES_BYTES {
        return None;
    }
    let messages = decode_messages(&bytes).ok()?;
    Some((messages, size, *blake3::hash(&bytes).as_bytes()))
}

/// Moves one set to its final paths. A remote hit comes with what the
/// filler stores. The messages file stays in the stage: the store keeps the
/// messages, and the filler reads the file there.
fn install(
    ctx: &Ctx<'_>,
    plan: &FetchPlan,
    arrival: &Arrival,
) -> Option<(Hit, Option<(ArtifactSetRef, RemoteOrigin)>)> {
    let info = &ctx.infos[&arrival.unit];
    let messages_file = plan.stage.join(&info.messages_artifact);
    let (messages, size, hash) = staged_messages(&messages_file)?;
    let outputs = promote::promote(ctx.root, &plan.stage, &info.expected, |e| &e.artifact).ok()?;
    let fill = match &arrival.origin {
        Origin::Remote(remote) => {
            let mut files: Vec<ArtifactFileRef> = info
                .expected
                .iter()
                .zip(&outputs)
                .map(|(expected, row)| ArtifactFileRef {
                    path: ArtifactPath(expected.artifact.clone()),
                    disk_path: ctx.root.join(&row.path),
                    size: row.size,
                    blake3: row.hash,
                })
                .collect();
            files.push(ArtifactFileRef {
                path: ArtifactPath(info.messages_artifact.clone()),
                disk_path: messages_file,
                size,
                blake3: hash,
            });
            Some((
                ArtifactSetRef {
                    key: arrival.key,
                    files,
                },
                remote.clone(),
            ))
        }
        Origin::Local { .. } => None,
    };
    let origin = arrival.origin.clone();
    Some((
        Hit {
            outputs,
            origin,
            messages,
        },
        fill,
    ))
}
