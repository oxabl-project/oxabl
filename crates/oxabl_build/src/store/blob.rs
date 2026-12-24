//! The encoding of the blobs of the `analyses` table, of the observed
//! closures and of the compiler messages of a result.
//!
//! A blob starts with one byte, the blob version. A `varint` is unsigned
//! LEB128. Edges and observations are sorted by `(kind, path id)`, and each
//! path id is stored as the difference to the previous one of its kind.

use std::collections::BTreeSet;

use super::StoreError;
use super::rows::{
    Analysis, Edge, Observation, ObservedClosure, StoredAnalysis, UnmodelledPlace, Unresolved,
};
use crate::kinds::{EdgeKind, ObservationKind};
use crate::schema_use::{FileWords, ValueEnds, WholeSchema, file_words};
use crate::signature::{ClassSignature, NoSignature};
use crate::worker::compile::CompilerMessage;

const VERSION: u8 = 1;

/// The version byte of the messages encoding. It is not [`VERSION`]: a change
/// of an analysis blob must not make every cached set unreadable. A change of
/// this encoding needs a new `SET_KEY_CONTEXT` in `cache/seam.rs`, whose test
/// fails otherwise.
pub const MESSAGES_VERSION: u8 = 1;

/// The largest messages file of a set: the most messages a set keeps, each at
/// the length of the longest line of the protocol. A build offers no larger
/// set and reads no larger file.
pub const MAX_MESSAGES_BYTES: u64 = 16 * 1024 * 1024;

fn put_varint(out: &mut Vec<u8>, mut value: u64) {
    while value >= 0x80 {
        out.push((value as u8 & 0x7f) | 0x80);
        value >>= 7;
    }
    out.push(value as u8);
}

fn put_text(out: &mut Vec<u8>, text: &str) {
    put_varint(out, text.len() as u64);
    out.extend_from_slice(text.as_bytes());
}

struct Reader<'a> {
    bytes: &'a [u8],
    at: usize,
}

impl<'a> Reader<'a> {
    fn new(bytes: &'a [u8]) -> Result<Self, StoreError> {
        Self::versioned(bytes, VERSION)
    }

    fn versioned(bytes: &'a [u8], version: u8) -> Result<Self, StoreError> {
        match bytes.first() {
            Some(&found) if found == version => Ok(Reader { bytes, at: 1 }),
            _ => Err(corrupt("unknown blob version")),
        }
    }

    fn byte(&mut self) -> Result<u8, StoreError> {
        let byte = *self
            .bytes
            .get(self.at)
            .ok_or_else(|| corrupt("short blob"))?;
        self.at += 1;
        Ok(byte)
    }

    fn varint(&mut self) -> Result<u64, StoreError> {
        let mut value = 0u64;
        for shift in (0..64).step_by(7) {
            let byte = self.byte()?;
            value |= u64::from(byte & 0x7f) << shift;
            if byte & 0x80 == 0 {
                return Ok(value);
            }
        }
        Err(corrupt("overlong varint"))
    }

    fn text(&mut self) -> Result<String, StoreError> {
        let length = self.varint()? as usize;
        let end = self
            .at
            .checked_add(length)
            .filter(|end| *end <= self.bytes.len())
            .ok_or_else(|| corrupt("short blob"))?;
        let text = std::str::from_utf8(&self.bytes[self.at..end])
            .map_err(|_| corrupt("name is not UTF-8"))?;
        self.at = end;
        Ok(text.to_string())
    }

    fn finish(self) -> Result<(), StoreError> {
        if self.at == self.bytes.len() {
            Ok(())
        } else {
            Err(corrupt("trailing bytes in blob"))
        }
    }
}

fn corrupt(message: &str) -> StoreError {
    StoreError::Corrupt(message.to_string())
}

/// Encode `edges`, in any order.
pub fn encode_edges(edges: &[Edge]) -> Vec<u8> {
    let mut sorted: Vec<&Edge> = edges.iter().collect();
    sorted.sort();
    sorted.dedup();
    let mut out = vec![VERSION];
    put_varint(&mut out, sorted.len() as u64);
    let mut previous: Option<(EdgeKind, u32)> = None;
    for edge in sorted {
        let base = match previous {
            Some((kind, target)) if kind == edge.kind => target,
            _ => 0,
        };
        out.push(edge.kind.code());
        put_varint(&mut out, u64::from(edge.target - base));
        if edge.kind.carries_name() {
            put_text(&mut out, edge.name.as_deref().unwrap_or(""));
        }
        previous = Some((edge.kind, edge.target));
    }
    out
}

pub fn decode_edges(bytes: &[u8]) -> Result<Vec<Edge>, StoreError> {
    let mut reader = Reader::new(bytes)?;
    let count = reader.varint()? as usize;
    let mut edges = Vec::with_capacity(count.min(bytes.len()));
    let mut previous: Option<(EdgeKind, u32)> = None;
    for _ in 0..count {
        let kind = EdgeKind::from_code(reader.byte()?).ok_or_else(|| corrupt("edge kind"))?;
        let base = match previous {
            Some((last, target)) if last == kind => target,
            _ => 0,
        };
        let target = u32::try_from(u64::from(base) + reader.varint()?)
            .map_err(|_| corrupt("path id out of range"))?;
        let name = match kind.carries_name() {
            true => Some(reader.text()?).filter(|name| !name.is_empty()),
            false => None,
        };
        edges.push(Edge { kind, target, name });
        previous = Some((kind, target));
    }
    reader.finish()?;
    Ok(edges)
}

/// Encode `observations`, in any order.
pub fn encode_observations(observations: &[Observation]) -> Vec<u8> {
    let mut sorted = observations.to_vec();
    sorted.sort();
    sorted.dedup();
    let mut out = vec![VERSION];
    put_varint(&mut out, sorted.len() as u64);
    let mut previous: Option<Observation> = None;
    for observation in sorted {
        let base = match previous {
            Some(last) if last.kind == observation.kind => last.path,
            _ => 0,
        };
        out.push(observation.kind.code());
        put_varint(&mut out, u64::from(observation.path - base));
        previous = Some(observation);
    }
    out
}

pub fn decode_observations(bytes: &[u8]) -> Result<Vec<Observation>, StoreError> {
    let mut reader = Reader::new(bytes)?;
    let count = reader.varint()? as usize;
    let mut observations = Vec::with_capacity(count.min(bytes.len()));
    let mut previous: Option<Observation> = None;
    for _ in 0..count {
        let kind = ObservationKind::from_code(reader.byte()?)
            .ok_or_else(|| corrupt("observation kind"))?;
        let base = match previous {
            Some(last) if last.kind == kind => last.path,
            _ => 0,
        };
        let path = u32::try_from(u64::from(base) + reader.varint()?)
            .map_err(|_| corrupt("path id out of range"))?;
        let observation = Observation { kind, path };
        observations.push(observation);
        previous = Some(observation);
    }
    reader.finish()?;
    Ok(observations)
}

/// Encode `unresolved`, in any order.
pub fn encode_unresolved(unresolved: &[Unresolved]) -> Vec<u8> {
    let mut sorted: Vec<&Unresolved> = unresolved.iter().collect();
    sorted.sort_by(|a, b| (a.kind, &a.name, a.reason).cmp(&(b.kind, &b.name, b.reason)));
    sorted.dedup();
    let mut out = vec![VERSION];
    put_varint(&mut out, sorted.len() as u64);
    for entry in sorted {
        out.push(entry.kind.code());
        out.push(entry.reason);
        put_text(&mut out, &entry.name);
    }
    out
}

pub fn decode_unresolved(bytes: &[u8]) -> Result<Vec<Unresolved>, StoreError> {
    let mut reader = Reader::new(bytes)?;
    let count = reader.varint()? as usize;
    let mut unresolved = Vec::with_capacity(count.min(bytes.len()));
    for _ in 0..count {
        let kind = EdgeKind::from_code(reader.byte()?).ok_or_else(|| corrupt("unresolved kind"))?;
        let reason = reader.byte()?;
        let name = reader.text()?;
        unresolved.push(Unresolved { kind, name, reason });
    }
    reader.finish()?;
    Ok(unresolved)
}

/// Encode the degraded reasons; an empty list is a complete analysis.
pub fn encode_completeness(reasons: &[u8]) -> Vec<u8> {
    let mut sorted = reasons.to_vec();
    sorted.sort_unstable();
    sorted.dedup();
    let mut out = vec![VERSION];
    put_varint(&mut out, sorted.len() as u64);
    out.extend_from_slice(&sorted);
    out
}

pub fn decode_completeness(bytes: &[u8]) -> Result<Vec<u8>, StoreError> {
    let mut reader = Reader::new(bytes)?;
    let count = reader.varint()? as usize;
    let reasons = (0..count)
        .map(|_| reader.byte())
        .collect::<Result<_, _>>()?;
    reader.finish()?;
    Ok(reasons)
}

/// Encode the places of the unmodelled statements, sorted by path, line and
/// column. An empty list is one count of zero.
pub fn encode_unmodelled(places: &[UnmodelledPlace]) -> Vec<u8> {
    let mut sorted: Vec<&UnmodelledPlace> = places.iter().collect();
    sorted.sort();
    sorted.dedup();
    let mut out = vec![VERSION];
    put_varint(&mut out, sorted.len() as u64);
    for place in sorted {
        put_text(&mut out, &place.path);
        put_varint(&mut out, u64::from(place.line));
        put_varint(&mut out, u64::from(place.column));
    }
    out
}

pub fn decode_unmodelled(bytes: &[u8]) -> Result<Vec<UnmodelledPlace>, StoreError> {
    let mut reader = Reader::new(bytes)?;
    let count = usize::try_from(reader.varint()?)
        .map_err(|_| corrupt("unmodelled site count out of range"))?;
    let mut places = Vec::with_capacity(count.min(bytes.len()));
    for _ in 0..count {
        let path = reader.text()?;
        let line = u32::try_from(reader.varint()?).map_err(|_| corrupt("line out of range"))?;
        let column = u32::try_from(reader.varint()?).map_err(|_| corrupt("column out of range"))?;
        places.push(UnmodelledPlace { path, line, column });
    }
    reader.finish()?;
    Ok(places)
}

/// Encode an observed closure: `varint count`, then each entry as `u8 kind`
/// (`1` file, `2` absent path, `3` listed class source) and its canonical
/// path, sorted by kind and path.
pub fn encode_observed(closure: &ObservedClosure) -> Vec<u8> {
    let mut entries: Vec<(ObservationKind, &str)> = closure
        .files
        .iter()
        .map(|path| (ObservationKind::Read, path.as_str()))
        .chain(
            closure
                .absent
                .iter()
                .map(|path| (ObservationKind::Absent, path.as_str())),
        )
        .chain(
            closure
                .classes
                .iter()
                .map(|path| (ObservationKind::Listed, path.as_str())),
        )
        .collect();
    entries.sort();
    entries.dedup();
    let mut out = vec![VERSION];
    put_varint(&mut out, entries.len() as u64);
    for (kind, path) in entries {
        out.push(kind.code());
        put_text(&mut out, path);
    }
    out
}

pub fn decode_observed(bytes: &[u8]) -> Result<ObservedClosure, StoreError> {
    let mut reader = Reader::new(bytes)?;
    let count = reader.varint()? as usize;
    let mut closure = ObservedClosure::default();
    for _ in 0..count {
        let kind = reader.byte()?;
        let path = reader.text()?;
        match ObservationKind::from_code(kind) {
            Some(ObservationKind::Read) => closure.files.push(path),
            Some(ObservationKind::Absent) => closure.absent.push(path),
            Some(ObservationKind::Listed) => closure.classes.push(path),
            None => return Err(corrupt("observed closure kind")),
        }
    }
    reader.finish()?;
    Ok(closure)
}

fn put_set(out: &mut Vec<u8>, set: &BTreeSet<String>) {
    put_varint(out, set.len() as u64);
    for text in set {
        put_text(out, text);
    }
}

fn read_set(reader: &mut Reader<'_>) -> Result<BTreeSet<String>, StoreError> {
    let count = reader.varint()?;
    let mut set = BTreeSet::new();
    for _ in 0..count {
        set.insert(reader.text()?);
    }
    Ok(set)
}

fn read_flag(reader: &mut Reader<'_>) -> Result<bool, StoreError> {
    match reader.byte()? {
        0 => Ok(false),
        1 => Ok(true),
        _ => Err(corrupt("flag of the words of a file")),
    }
}

/// What a file shows about schema names: its words behind a 0, or the code of
/// why they cannot be read.
pub fn encode_words(words: &Result<FileWords, WholeSchema>) -> Vec<u8> {
    let found = match words {
        Ok(found) => found,
        Err(why) => return vec![VERSION, why.code()],
    };
    let mut out = vec![VERSION, 0];
    put_set(&mut out, &found.words);
    put_set(&mut out, &found.parts);
    out.push(u8::from(found.value_ends.is_some()));
    if let Some(ends) = &found.value_ends {
        put_set(&mut out, &ends.names);
        out.push(u8::from(ends.from_a_reference));
    }
    out.push(u8::from(found.references));
    out
}

pub fn decode_words(bytes: &[u8]) -> Result<Result<FileWords, WholeSchema>, StoreError> {
    let mut reader = Reader::new(bytes)?;
    let code = reader.byte()?;
    if code != 0 {
        reader.finish()?;
        let why = WholeSchema::from_code(code).ok_or_else(|| corrupt("words of a file"))?;
        return Ok(Err(why));
    }
    let words = read_set(&mut reader)?;
    let parts = read_set(&mut reader)?;
    let value_ends = match read_flag(&mut reader)? {
        true => Some(ValueEnds {
            names: read_set(&mut reader)?,
            from_a_reference: read_flag(&mut reader)?,
        }),
        false => None,
    };
    let references = read_flag(&mut reader)?;
    reader.finish()?;
    Ok(Ok(FileWords {
        words,
        parts,
        value_ends,
        references,
    }))
}

/// The encoded words of `text`: the bytes of a file, or a class signature.
pub(crate) fn words_of(text: &[u8]) -> Vec<u8> {
    encode_words(&file_words(text))
}

/// A digest behind a 0, or the code of why there is none.
fn encode_signature(signature: ClassSignature) -> Vec<u8> {
    match signature {
        Ok(digest) => std::iter::once(0).chain(digest).collect(),
        Err(why) => vec![why.code()],
    }
}

fn decode_signature(bytes: &[u8]) -> Result<ClassSignature, StoreError> {
    let signature = match bytes {
        [0, digest @ ..] => <[u8; 32]>::try_from(digest).ok().map(Ok),
        [code] => NoSignature::from_code(*code).map(Err),
        _ => None,
    };
    signature.ok_or_else(|| corrupt("class signature"))
}

impl Analysis {
    pub fn encode(&self) -> StoredAnalysis {
        StoredAnalysis {
            analysed_gen: self.analysed_gen,
            content_hash: self.content_hash,
            completeness: encode_completeness(&self.completeness),
            unmodelled_sites: encode_unmodelled(&self.unmodelled_sites),
            edges: encode_edges(&self.edges),
            unresolved: encode_unresolved(&self.unresolved),
            observations: encode_observations(&self.observations),
            signature: self.signature.map(encode_signature),
            signature_words: self.signature_words.clone(),
        }
    }
}

impl StoredAnalysis {
    pub fn decode(&self) -> Result<Analysis, StoreError> {
        Ok(Analysis {
            analysed_gen: self.analysed_gen,
            content_hash: self.content_hash,
            completeness: decode_completeness(&self.completeness)?,
            unmodelled_sites: decode_unmodelled(&self.unmodelled_sites)?,
            edges: decode_edges(&self.edges)?,
            unresolved: decode_unresolved(&self.unresolved)?,
            observations: decode_observations(&self.observations)?,
            signature: self
                .signature
                .as_deref()
                .map(decode_signature)
                .transpose()?,
            signature_words: self.signature_words.clone(),
        })
    }
}

/// The most messages of one unit that a result or a cache entry keeps. A
/// unit with more keeps the first `MAX_KEPT_MESSAGES - 1` and one message
/// of oxabl that counts the others.
pub const MAX_KEPT_MESSAGES: usize = 500;

/// The start of the text of the message of oxabl that counts the messages a
/// capped unit does not show.
const CAP_NOTICE: &str = "oxabl keeps ";

/// Whether `message` is the message of oxabl that [`kept_messages`] adds to a
/// capped list: it is not a message of the compiler and no count includes it.
pub fn is_cap_notice(message: &CompilerMessage) -> bool {
    message.kind == "warning" && message.number == "0" && message.text.starts_with(CAP_NOTICE)
}

/// The messages of a unit as a result and a cache entry keep them: at most
/// [`MAX_KEPT_MESSAGES`], the last of a longer list a count of the rest.
pub fn kept_messages(unit: &str, messages: &[CompilerMessage]) -> Vec<CompilerMessage> {
    if messages.len() <= MAX_KEPT_MESSAGES {
        return messages.to_vec();
    }
    let shown = MAX_KEPT_MESSAGES - 1;
    let mut kept = messages[..shown].to_vec();
    kept.push(CompilerMessage {
        kind: "warning".to_string(),
        number: "0".to_string(),
        file: unit.to_string(),
        row: "0".to_string(),
        column: "0".to_string(),
        text: format!(
            "{CAP_NOTICE}{shown} messages of a unit; {} more messages of the compiler are not shown",
            messages.len() - shown
        ),
    });
    assert!(kept.len() == MAX_KEPT_MESSAGES);
    kept
}

/// Encode the compiler messages of one unit, in their order: `varint count`,
/// then each message as six texts (type, number, file, row, column, text).
/// The list must be kept ([`kept_messages`]).
pub fn encode_messages(messages: &[CompilerMessage]) -> Vec<u8> {
    assert!(messages.len() <= MAX_KEPT_MESSAGES);
    let mut out = vec![MESSAGES_VERSION];
    put_varint(&mut out, messages.len() as u64);
    for message in messages {
        for text in [
            &message.kind,
            &message.number,
            &message.file,
            &message.row,
            &message.column,
            &message.text,
        ] {
            put_text(&mut out, text);
        }
    }
    out
}

/// [`encode_messages`], or `None` when the file is larger than a build reads
/// ([`MAX_MESSAGES_BYTES`]): a set with such a file is never offered.
pub fn encode_offered_messages(messages: &[CompilerMessage]) -> Option<Vec<u8>> {
    let bytes = encode_messages(messages);
    (bytes.len() as u64 <= MAX_MESSAGES_BYTES).then_some(bytes)
}

pub fn decode_messages(bytes: &[u8]) -> Result<Vec<CompilerMessage>, StoreError> {
    let mut reader = Reader::versioned(bytes, MESSAGES_VERSION)?;
    let count = usize::try_from(reader.varint()?)
        .ok()
        .filter(|count| *count <= MAX_KEPT_MESSAGES)
        .ok_or_else(|| corrupt("message count out of range"))?;
    let mut messages = Vec::with_capacity(count);
    for _ in 0..count {
        messages.push(CompilerMessage {
            kind: reader.text()?,
            number: reader.text()?,
            file: reader.text()?,
            row: reader.text()?,
            column: reader.text()?,
            text: reader.text()?,
        });
    }
    reader.finish()?;
    Ok(messages)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn message(at: usize) -> CompilerMessage {
        CompilerMessage {
            kind: "warning".to_string(),
            number: "214".to_string(),
            file: "src/a.p".to_string(),
            row: at.to_string(),
            column: "1".to_string(),
            text: format!("text {at}"),
        }
    }

    #[test]
    fn messages_round_trip_in_their_order() {
        let messages: Vec<CompilerMessage> = (0..3).rev().map(message).collect();
        let decoded = decode_messages(&encode_messages(&messages)).unwrap();
        assert_eq!(decoded, messages);
        assert_eq!(decode_messages(&encode_messages(&[])).unwrap(), Vec::new());
    }

    #[test]
    fn a_long_list_keeps_its_first_messages_and_counts_the_rest() {
        let messages: Vec<CompilerMessage> = (0..MAX_KEPT_MESSAGES + 7).map(message).collect();
        let kept = kept_messages("src/a.p", &messages);
        assert_eq!(kept.len(), MAX_KEPT_MESSAGES);
        assert_eq!(
            kept[..MAX_KEPT_MESSAGES - 1],
            messages[..MAX_KEPT_MESSAGES - 1]
        );
        assert!(kept[MAX_KEPT_MESSAGES - 1].text.contains("8 more messages"));
        assert!(is_cap_notice(&kept[MAX_KEPT_MESSAGES - 1]));
        assert!(!kept[..MAX_KEPT_MESSAGES - 1].iter().any(is_cap_notice));
        let short: Vec<CompilerMessage> = (0..MAX_KEPT_MESSAGES).map(message).collect();
        assert_eq!(kept_messages("src/a.p", &short), short);
    }

    #[test]
    fn a_set_the_reader_would_refuse_is_not_offered() {
        let mut messages: Vec<CompilerMessage> = (0..MAX_KEPT_MESSAGES).map(message).collect();
        let offered = encode_offered_messages(&messages).unwrap();
        assert_eq!(decode_messages(&offered).unwrap(), messages);
        // Each text of the stream code page can grow when it is decoded.
        for message in &mut messages {
            message.text = "\u{20ac}".repeat(15_000);
        }
        assert!(encode_messages(&messages).len() as u64 > MAX_MESSAGES_BYTES);
        assert!(encode_offered_messages(&messages).is_none());
    }

    #[test]
    fn a_damaged_messages_blob_is_refused() {
        let encoded = encode_messages(&[message(1)]);
        assert!(decode_messages(&encoded[..encoded.len() - 1]).is_err());
        let mut long = vec![MESSAGES_VERSION];
        put_varint(&mut long, (MAX_KEPT_MESSAGES + 1) as u64);
        assert!(decode_messages(&long).is_err());
        assert!(decode_messages(&[]).is_err());
    }
}
