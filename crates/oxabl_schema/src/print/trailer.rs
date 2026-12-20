//! The trailer that ends a dump: a `.`, `PSC`, the code page stream, a `.`
//! and a count.

use super::LineEnd;

/// The count of a trailer for a dump whose text before the trailer is
/// `text_before_trailer`: the bytes of the file through the first `.` of the
/// trailer and its line feed, which is the length of that text plus 2.
///
/// `dump_df.p` of OpenEdge 12.8.9 writes this count, in bytes of the file as
/// written (a multi-byte character counts each of its bytes), and `load_df.p`
/// does not read it. With CRLF line ends the count is still the length of the
/// text plus 2, one byte for the `.` and one for the line end, so it is one less
/// than the bytes through the CRLF; a dump made on Windows has not been measured. The reader of this crate ignores the
/// count.
pub fn trailer_count(text_before_trailer: &str) -> u64 {
    trailer_count_of_len(text_before_trailer.len())
}

/// [`trailer_count`] for text before the trailer of `len` bytes as written, for
/// a file that is not UTF-8.
pub fn trailer_count_of_len(len: usize) -> u64 {
    u64::try_from(len).map_or(u64::MAX, |len| len.saturating_add(2))
}

/// The trailer lines for code page `codepage` and `count`, each ended with
/// `line_end`. The count has at least 10 digits. A control character in
/// `codepage` is left out, so that the name stays on its line.
pub fn trailer(codepage: &str, count: u64, line_end: LineEnd) -> String {
    let nl = line_end.as_str();
    let name: String = codepage.chars().filter(|ch| !ch.is_control()).collect();
    format!(".{nl}PSC{nl}cpstream={name}{nl}.{nl}{count:010}{nl}")
}
