//! The seam between the build and a cache of compile outputs.

use std::path::{Path, PathBuf};

/// A 32-byte key under which a cache files a set. The build only gives a cache
/// a [`set_key`], made from the compile key of a unit; the type keeps its name
/// from the time the two were the same.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct CompileKey(pub [u8; 32]);

/// The context of [`set_key`]. A change of what a set holds, or of the
/// encoding of its messages, needs a new context.
const SET_KEY_CONTEXT: &str = "oxabl 2026-12 artifact set with messages v2";

/// The key that a cache files the set of a unit under, made from the unit's
/// compile key. A set holds the compiler messages beside the outputs since
/// this key: a set made before it, filed under the compile key itself, is
/// never read, so no unit is fetched without its messages.
pub fn set_key(compile_key: &[u8; 32]) -> CompileKey {
    let key = *crate::key::encode::derive(SET_KEY_CONTEXT, compile_key).as_bytes();
    assert!(&key != compile_key);
    CompileKey(key)
}

impl CompileKey {
    /// The key as 64 lower-case hex digits.
    pub fn hex(&self) -> String {
        blake3::Hash::from_bytes(self.0).to_hex().to_string()
    }
}

/// A file's place in the artifact tree: relative, `/`-separated, and below one
/// of `r`, `xref`, `dbg`, `lst` or `msg`.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ArtifactPath(pub String);

impl ArtifactPath {
    /// Whether the path is relative, has no `.` or `..` component and starts
    /// below one of the five artifact kinds.
    pub fn is_valid(&self) -> bool {
        let mut parts = self.0.split('/');
        let kind_ok = matches!(parts.next(), Some("r" | "xref" | "dbg" | "lst" | "msg"));
        let mut any = false;
        let rest_ok = parts.all(|part| {
            any = true;
            !part.is_empty() && part != "." && part != ".." && !part.contains('\0')
        });
        kind_ok && any && rest_ok
    }
}

/// One output file of a compiled unit.
#[derive(Clone, Debug)]
pub struct ArtifactFileRef {
    pub path: ArtifactPath,
    /// Where the file is now, in its configured output directory.
    pub disk_path: PathBuf,
    pub size: u64,
    pub blake3: [u8; 32],
}

/// The outputs of one compiled unit.
#[derive(Clone, Debug)]
pub struct ArtifactSetRef {
    /// The set key of the unit ([`set_key`]).
    pub key: CompileKey,
    pub files: Vec<ArtifactFileRef>,
}

/// What a cache did with one set.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StoreOutcome {
    Stored,
    AlreadyPresent,
    NotStored(NotStoredReason),
}

/// Why a set was not stored.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NotStoredReason {
    ChangedOnDisk,
    Unreadable,
    Rejected,
    TooLarge,
    QuotaExceeded,
    Unavailable,
}

/// One key to look up and the artifact paths the build requires of its set.
#[derive(Clone, Debug)]
pub struct FetchRequest {
    /// The set key of the unit ([`set_key`]), never its compile key.
    pub key: CompileKey,
    pub expect: Vec<ArtifactPath>,
}

/// The tier and the signer a remote cache names for an entry.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RemoteOrigin {
    pub tier: String,
    pub signer: String,
}

/// Where an installed set came from.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Origin {
    /// The local cache. `recorded` is what the entry's manifest says about a
    /// remote origin: nothing authenticates it.
    Local {
        recorded: Option<RemoteOrigin>,
    },
    Remote(RemoteOrigin),
}

/// Why a key is a miss.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MissReason {
    NotFound,
    /// The entry failed a check and was set aside.
    Corrupt,
    /// The signer of the entry is not accepted.
    Untrusted,
    /// The set could not be installed in the stage.
    InstallFailed,
    /// The entry holds other artifact paths than the build requires.
    PathMismatch,
    Unreadable,
    Unavailable,
    Timeout,
}

/// The answer for one key.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FetchOutcome {
    /// The set is complete and verified at `stage/<artifact path>`.
    Installed {
        key: CompileKey,
        files: Vec<ArtifactPath>,
        origin: Origin,
    },
    Miss {
        key: CompileKey,
        reason: MissReason,
    },
}

/// Takes the outputs of units that compiled and passed verification, one set
/// at a time while the build runs.
pub trait ArtifactUploader: Send {
    fn push(&mut self, set: ArtifactSetRef);

    /// Flushes and reports what happened to each key.
    fn finish(self: Box<Self>) -> Vec<(CompileKey, StoreOutcome)>;
}

/// A cache of compile outputs. A failure is a miss or a failed store, never
/// an error.
pub trait ArtifactCache: Send + Sync {
    fn label(&self) -> &str;

    /// Whether `uploader` stores anything. A build that no cache writes to
    /// skips verification.
    fn writes(&self) -> bool {
        true
    }

    /// Looks up all `requests` at once and calls `on_outcome` once per key as
    /// each completes. Every key is installed below `stage`, at its artifact
    /// paths; an installed set stays installed whatever happens to later keys.
    /// A key that is never reported is a miss.
    fn fetch(
        &self,
        requests: Vec<FetchRequest>,
        stage: &Path,
        on_outcome: &mut dyn FnMut(FetchOutcome),
    );

    fn uploader(&self) -> Box<dyn ArtifactUploader>;

    /// Names the keys that must stay on this machine: a set under one of them
    /// is never given to a remote tier and never fetched from one. The build
    /// calls it before the first fetch.
    fn keep_local(&self, _keys: &[CompileKey]) {}

    /// Names sets that a fetch installed and the build could not use (its
    /// messages file is refused). A local cache sets the entries aside, so the
    /// next compile can store a good set under the key; a remote tier keeps
    /// what it has.
    fn reject(&self, _keys: &[CompileKey]) {}

    /// Ends a `fetch` that runs on another thread, at once: the keys it has
    /// not reported are misses.
    fn cancel_fetch(&self) {}

    /// Warnings the cache collected since the last call, each one a line for
    /// the user. Taking them clears them.
    fn notes(&self) -> Vec<String> {
        Vec::new()
    }

    /// Stores sets that a remote tier gave, from their final paths, where they
    /// are nearer the machine. The build calls it with batches, on a thread of
    /// its own. Best effort.
    fn fill(&self, _sets: Vec<(ArtifactSetRef, RemoteOrigin)>) {}
}

#[cfg(test)]
mod tests {
    use super::SET_KEY_CONTEXT;
    use crate::store::{MAX_KEPT_MESSAGES, MAX_MESSAGES_BYTES, MESSAGES_VERSION, encode_messages};
    use crate::worker::compile::CompilerMessage;

    /// One row for each set key context: the fingerprint of the messages
    /// encoding that sets under it hold. A row never changes. A change of the
    /// encoding, of its version byte or of its bounds is a new context, so no
    /// build reads a set that an older build wrote and fails on it for good.
    const ENCODINGS: &[(&str, &str)] = &[
        (
            "oxabl 2026-12 artifact set with messages v1",
            "cfacbb020438c970e85afd99762c305d6fbab272cbb904e8341600f58733050e",
        ),
        // The file names of the messages became canonical (`$DLC/...`).
        (
            "oxabl 2026-12 artifact set with messages v2",
            "cfacbb020438c970e85afd99762c305d6fbab272cbb904e8341600f58733050e",
        ),
    ];

    fn fingerprint() -> String {
        let message = |at: usize| CompilerMessage {
            kind: "warning".to_string(),
            number: "214".to_string(),
            file: format!("src/a{at}.p"),
            row: at.to_string(),
            column: "7".to_string(),
            text: format!("text {at} \u{e9}"),
        };
        let messages: Vec<CompilerMessage> = (1..4).map(message).collect();
        let mut hasher = blake3::Hasher::new();
        hasher.update(&[MESSAGES_VERSION]);
        hasher.update(&encode_messages(&messages));
        hasher.update(&(MAX_KEPT_MESSAGES as u64).to_le_bytes());
        hasher.update(&MAX_MESSAGES_BYTES.to_le_bytes());
        hasher.finalize().to_hex().to_string()
    }

    #[test]
    fn the_messages_encoding_of_the_current_set_key_context_is_the_one_pinned() {
        let row = ENCODINGS
            .iter()
            .find(|(context, _)| *context == SET_KEY_CONTEXT)
            .unwrap_or_else(|| {
                panic!("SET_KEY_CONTEXT {SET_KEY_CONTEXT:?} has no row in ENCODINGS")
            });
        assert_eq!(
            row.1,
            fingerprint(),
            "the messages encoding changed: give SET_KEY_CONTEXT a new name and add a row"
        );
    }
}
