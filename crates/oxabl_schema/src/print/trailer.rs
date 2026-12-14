//! The trailer that ends a dump: a `.`, `PSC`, the code page stream, a `.`
//! and a count.

use super::LineEnd;

/// The count of a trailer for a dump whose text before the trailer is
/// `text_before_trailer`: its length in bytes, which is the offset of the first
/// `.` of the trailer.
///
/// What the OpenEdge dump counts is not confirmed: the count of the fixture
/// `sp2k.df` is not the length of its text. Until the dump says otherwise this
/// is the only count that the printer writes. The reader of this crate ignores
/// the count.
// pending OpenEdge confirmation (step TR01)
pub fn trailer_count(text_before_trailer: &str) -> u64 {
    u64::try_from(text_before_trailer.len()).unwrap_or(u64::MAX)
}

/// The trailer lines for code page `codepage` and `count`, each ended with
/// `line_end`. The count has at least 10 digits. A control character in
/// `codepage` is left out, so that the name stays on its line.
pub fn trailer(codepage: &str, count: u64, line_end: LineEnd) -> String {
    let nl = line_end.as_str();
    let name: String = codepage.chars().filter(|ch| !ch.is_control()).collect();
    format!(".{nl}PSC{nl}cpstream={name}{nl}.{nl}{count:010}{nl}")
}
