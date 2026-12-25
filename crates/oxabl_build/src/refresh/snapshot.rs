use std::collections::{BTreeSet, HashMap, HashSet};
use std::io::{self, Read};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, RwLock};

use oxabl_common::test_tally;
use oxabl_workspace::{EncodedFileSystem, FileSystem, SourceDecoding};

use super::probe::{directory_hash, unreadable_hash};
use crate::store::{ContentWords, words_of};
use oxabl_pipeline::tokens::{TokenKey, may_hide_text, token_hash};

/// What the refresh knows about the bytes of one file: their hash, and the
/// token hash of their text when it has one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Known {
    pub hash: [u8; 32],
    pub tokens: Option<[u8; 32]>,
}

/// The files of one refresh as it hashed them. A read hashes the bytes it
/// returns and compares the hash with what the refresh knows: the stored hash
/// of a file whose stat did not change, or the hash of the first read. A file
/// whose bytes differ from that changed during the refresh; it is recorded in
/// [`drift`](Self::take_drift) and the analyses that read it run again.
pub struct SnapshotFs {
    inner: EncodedFileSystem,
    decoding: SourceDecoding,
    key: TokenKey,
    known: RwLock<HashMap<PathBuf, Known>>,
    /// The content hashes whose words the store holds.
    stored_words: HashSet<[u8; 32]>,
    /// The words of the other contents that this refresh read.
    words: Mutex<HashMap<[u8; 32], Vec<u8>>>,
    drift: Mutex<BTreeSet<PathBuf>>,
}

impl SnapshotFs {
    pub fn new(decoding: SourceDecoding, key: TokenKey, stored_words: HashSet<[u8; 32]>) -> Self {
        SnapshotFs {
            inner: EncodedFileSystem::new(decoding),
            decoding,
            key,
            known: RwLock::default(),
            stored_words,
            words: Mutex::default(),
            drift: Mutex::default(),
        }
    }

    /// The words of the contents that the store does not hold, sorted by hash.
    pub fn take_words(&self) -> Vec<ContentWords> {
        let words = std::mem::take(&mut *self.words.lock().unwrap_or_else(|e| e.into_inner()));
        let mut words: Vec<_> = words.into_iter().collect();
        words.sort_unstable_by_key(|(hash, _)| *hash);
        words
    }

    /// Keep what `bytes`, which hash to `hash`, show about schema names. A
    /// compile key reads it, so it is taken from the bytes that were hashed.
    fn learn_words(&self, hash: [u8; 32], bytes: &[u8]) {
        let lock = || self.words.lock().unwrap_or_else(|e| e.into_inner());
        if self.stored_words.contains(&hash) || lock().contains_key(&hash) {
            return;
        }
        let words = words_of(bytes);
        lock().insert(hash, words);
    }

    /// Record what the refresh knows of `path`.
    pub fn learn(&self, path: PathBuf, known: Known) {
        self.known
            .write()
            .unwrap_or_else(|e| e.into_inner())
            .insert(path, known);
    }

    /// What the refresh knows of `path`.
    pub fn known(&self, path: &Path) -> Option<Known> {
        self.known
            .read()
            .unwrap_or_else(|e| e.into_inner())
            .get(path)
            .copied()
    }

    /// The paths read with bytes other than the ones the refresh knew, since
    /// the last call.
    pub fn take_drift(&self) -> BTreeSet<PathBuf> {
        std::mem::take(&mut *self.drift.lock().unwrap_or_else(|e| e.into_inner()))
    }

    /// The hash of the bytes at `path` and the token hash of their text. A
    /// directory and an unreadable file have their own marker hashes and no
    /// token hash.
    pub fn hash_file(&self, path: &Path, is_dir: bool) -> Known {
        if is_dir {
            return Known {
                hash: directory_hash(),
                tokens: None,
            };
        }
        match std::fs::read(path) {
            Ok(bytes) => {
                let hash = *blake3::hash(&bytes).as_bytes();
                self.learn_words(hash, &bytes);
                let tokens = self.tokens_of_bytes(bytes);
                Known { hash, tokens }
            }
            Err(_) => Known {
                hash: unreadable_hash(),
                tokens: None,
            },
        }
    }

    fn tokens_of_bytes(&self, bytes: Vec<u8>) -> Option<[u8; 32]> {
        if may_hide_text(&bytes) {
            return None;
        }
        let text = self.decoding.decode(bytes).ok()?.text;
        token_hash(&self.key, &text)
    }

    /// Record the token hash of the text of `path`, read for the first time
    /// in this refresh with the bytes that hash to `hash`.
    fn learn_tokens(&self, path: &Path, hash: [u8; 32], raw_hides_text: bool, text: &str) {
        let tokens = if raw_hides_text {
            None
        } else {
            token_hash(&self.key, text)
        };
        let mut known = self.known.write().unwrap_or_else(|e| e.into_inner());
        if let Some(entry) = known.get_mut(path)
            && entry.hash == hash
        {
            entry.tokens = tokens;
        }
    }

    /// The raw bytes of `path` and their hash, compared with what is known,
    /// and whether this read is the first one of `path` in this refresh.
    fn read_bytes(&self, path: &Path) -> io::Result<(Vec<u8>, [u8; 32], bool)> {
        test_tally::count_path(path, test_tally::FILE_READ);
        let mut file = std::fs::File::open(path)?;
        let mut bytes = Vec::with_capacity(file.metadata()?.len() as usize);
        file.read_to_end(&mut bytes)?;
        let hash = *blake3::hash(&bytes).as_bytes();
        self.learn_words(hash, &bytes);
        let agrees = self
            .known
            .read()
            .unwrap_or_else(|e| e.into_inner())
            .get(path)
            .map(|known| known.hash == hash);
        let mut first = false;
        match agrees {
            Some(true) => {}
            Some(false) => {
                self.drift
                    .lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .insert(path.to_path_buf());
            }
            None => {
                let mut known = self.known.write().unwrap_or_else(|e| e.into_inner());
                if !known.contains_key(path) {
                    known.insert(path.to_path_buf(), Known { hash, tokens: None });
                    first = true;
                }
            }
        }
        Ok((bytes, hash, first))
    }

    /// The text of `bytes`, read from `path`, and the token hash of a first
    /// read recorded.
    fn decode_read(
        &self,
        path: &Path,
        bytes: Vec<u8>,
        hash: [u8; 32],
        first: bool,
    ) -> io::Result<Arc<str>> {
        let hides = first && may_hide_text(&bytes);
        let text: Arc<str> = Arc::from(self.decoding.decode(bytes)?.text);
        if first {
            self.learn_tokens(path, hash, hides, &text);
        }
        Ok(text)
    }

    /// The text of `path` as the analysis of that file reads it, and the hash
    /// of its bytes. The hash is that of an unreadable file when the read
    /// fails.
    pub fn read_hashed(&self, path: &Path) -> (io::Result<Arc<str>>, [u8; 32]) {
        match self.read_bytes(path) {
            Ok((bytes, hash, first)) => (self.decode_read(path, bytes, hash, first), hash),
            Err(e) => (Err(e), unreadable_hash()),
        }
    }
}

impl FileSystem for SnapshotFs {
    fn read(&self, path: &Path) -> io::Result<Arc<str>> {
        let (bytes, hash, first) = self.read_bytes(path)?;
        self.decode_read(path, bytes, hash, first)
    }

    fn exists(&self, path: &Path) -> bool {
        path.exists()
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        self.inner.resolve_existing_in(dir, relative)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        self.inner.find_ignoring_case(dir, relative)
    }

    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        self.inner.find_ignoring_case_listing(dir, relative, listed)
    }
}
