//! Which names are clearly near a misspelled one, and the bounded search for them
//! (`docs/design/finding-hints.md`).

use std::hash::Hash;
use std::rc::Rc;

use oxabl_common::{Diagnostic, Edit, FileSpan, Fix};
use rustc_hash::FxHashMap;

/// A longer name has no hint, and is no candidate.
const NAME_CHARS_MAX: usize = 64;
/// A larger set of candidates gives no hint.
const SET_NAMES_MAX: usize = 5_000;
/// The names that one run of a rule compares, over all its findings.
const COMPARISONS_MAX: u32 = 500_000;

/// The names that are clearly meant by a misspelled one.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Near {
    None,
    One(Box<str>),
    Two(Box<str>, Box<str>),
}

/// A candidate that is near the written name.
struct Match {
    name: Box<str>,
    folded: Box<str>,
    /// The offset from which the name is visible.
    from: u32,
    distance: u8,
}

/// The searches of one run of a rule. `K` names a set of candidates.
pub(crate) struct Speller<K> {
    searched: FxHashMap<(K, Box<str>), Rc<[Match]>>,
    compared: u32,
}

impl<K> Default for Speller<K> {
    fn default() -> Self {
        Speller {
            searched: FxHashMap::default(),
            compared: 0,
        }
    }
}

impl<K: Eq + Hash> Speller<K> {
    /// The near names of `written` at offset `at` among the candidates of `set`,
    /// each with the offset from which it is visible. `candidates` is read once
    /// for each set and spelling.
    pub(crate) fn near<'a, I>(
        &mut self,
        set: K,
        written: &str,
        at: u32,
        candidates: impl FnOnce() -> I,
    ) -> Near
    where
        I: Iterator<Item = (&'a str, u32)>,
    {
        let folded = written.to_ascii_lowercase();
        if folded.len() > NAME_CHARS_MAX * 4 || limit(folded.chars().count()) == 0 {
            return Near::None;
        }
        let key = (set, folded.into_boxed_str());
        if let Some(found) = self.searched.get(&key) {
            return nearest(found, at);
        }
        if self.compared == COMPARISONS_MAX {
            return Near::None;
        }
        let found: Rc<[Match]> = self.search(&key.1, candidates()).into();
        let near = nearest(&found, at);
        self.searched.insert(key, found);
        near
    }

    /// Every near candidate. Empty when the set is too large to read whole, when
    /// the run has no comparisons left, and when `written` starts two or more
    /// candidates: then it is an ambiguous abbreviation and no typing error.
    fn search<'a>(
        &mut self,
        written: &str,
        candidates: impl Iterator<Item = (&'a str, u32)>,
    ) -> Vec<Match> {
        let mut found: Vec<Match> = Vec::new();
        let mut abbreviated: Option<String> = None;
        for (index, (name, from)) in candidates.enumerate() {
            if index == SET_NAMES_MAX || self.compared == COMPARISONS_MAX {
                return Vec::new();
            }
            self.compared += 1;
            let folded = name.to_ascii_lowercase();
            if folded.len() > written.len() && folded.starts_with(written) {
                match &abbreviated {
                    Some(first) if *first != folded => return Vec::new(),
                    _ => abbreviated = Some(folded.clone()),
                }
            }
            if let Some(distance) = distance(written, &folded) {
                found.push(Match {
                    name: name.into(),
                    folded: folded.into_boxed_str(),
                    from,
                    distance,
                });
            }
        }
        found.sort_by(|a, b| (a.distance, &a.folded, a.from).cmp(&(b.distance, &b.folded, b.from)));
        found
    }
}

/// The visible matches at the smallest distance: one or two names, else none.
fn nearest(found: &[Match], at: u32) -> Near {
    let mut visible = found.iter().filter(|m| m.from <= at);
    let Some(first) = visible.next() else {
        return Near::None;
    };
    let mut second: Option<&Match> = None;
    for other in visible.take_while(|m| m.distance == first.distance) {
        if other.folded == first.folded || second.is_some_and(|s| s.folded == other.folded) {
            continue;
        }
        if second.is_some() {
            return Near::None;
        }
        second = Some(other);
    }
    match second {
        Some(second) => Near::Two(first.name.clone(), second.name.clone()),
        None => Near::One(first.name.clone()),
    }
}

/// The largest distance that is still near, for the shorter of two lengths.
fn limit(chars: usize) -> u8 {
    match chars {
        0..=3 => 0,
        4..=7 => 1,
        _ => 2,
    }
}

/// The distance of two folded names when `candidate` is clearly near `written`:
/// insertions, deletions, replacements and swaps of two neighbours.
fn distance(written: &str, candidate: &str) -> Option<u8> {
    let mut a = ['\0'; NAME_CHARS_MAX];
    let mut b = ['\0'; NAME_CHARS_MAX];
    let a = chars_of(written, &mut a)?;
    let b = chars_of(candidate, &mut b)?;
    let limit = limit(a.len().min(b.len()));
    if limit == 0 || a.len().abs_diff(b.len()) > usize::from(limit) {
        return None;
    }
    let first_swapped = a.len() == b.len() && a[0] == b[1] && a[1] == b[0];
    if a[0] != b[0] && !first_swapped {
        return None;
    }
    if !digits(a).eq(digits(b)) {
        return None;
    }

    // Three rows of the table: two back, one back and this one.
    let mut before = [0u8; NAME_CHARS_MAX + 1];
    let mut previous = [0u8; NAME_CHARS_MAX + 1];
    let mut row = [0u8; NAME_CHARS_MAX + 1];
    for (cell, distance) in previous.iter_mut().zip(0u8..) {
        *cell = distance;
    }
    for (i, distance) in (1..=a.len()).zip(1u8..) {
        row[0] = distance;
        for j in 1..=b.len() {
            let replaced = previous[j - 1] + u8::from(a[i - 1] != b[j - 1]);
            let mut best = replaced.min(previous[j] + 1).min(row[j - 1] + 1);
            if i > 1 && j > 1 && a[i - 1] == b[j - 2] && a[i - 2] == b[j - 1] {
                best = best.min(before[j - 2] + 1);
            }
            row[j] = best;
        }
        before = previous;
        previous = row;
    }
    let distance = previous[b.len()];
    (1..=limit).contains(&distance).then_some(distance)
}

fn digits(name: &[char]) -> impl Iterator<Item = char> + '_ {
    name.iter().copied().filter(char::is_ascii_digit)
}

/// The characters of `name` in `buffer`; `None` when it has more than fit.
fn chars_of<'b>(name: &str, buffer: &'b mut [char; NAME_CHARS_MAX]) -> Option<&'b [char]> {
    let mut length = 0;
    for c in name.chars() {
        *buffer.get_mut(length)? = c;
        length += 1;
    }
    Some(&buffer[..length])
}

/// `diagnostic` with "did you mean" for `near`. One name also gets the fix that
/// writes it over `name`; it is not preferred, because it is a guess.
pub(crate) fn suggest(
    diagnostic: Diagnostic,
    near: Near,
    name: FileSpan,
    phrase: FileSpan,
) -> Diagnostic {
    match near {
        Near::None => diagnostic,
        Near::One(one) => diagnostic
            .with_hint(format!("did you mean `{one}`?"))
            .with_fix(Fix::new(
                format!("Change to `{one}`"),
                Edit {
                    span: name,
                    new_text: one.into(),
                    statement: phrase,
                },
                false,
            )),
        Near::Two(one, two) => diagnostic.with_hint(format!("did you mean `{one}` or `{two}`?")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn near(written: &str, names: &[&str]) -> Near {
        Speller::default().near((), written, 0, || names.iter().map(|&n| (n, 0)))
    }

    fn one(name: &str) -> Near {
        Near::One(name.into())
    }

    #[test]
    fn the_distance_grows_with_the_length() {
        assert_eq!(near("tota", &["total"]), one("total"));
        assert_eq!(near("totl", &["totals"]), Near::None, "two edits of four");
        assert_eq!(near("ordrTotl", &["orderTotal"]), one("orderTotal"));
        assert_eq!(near("ordTotl", &["orderTotal"]), Near::None, "three edits");
        assert_eq!(near("zap", &["zip"]), Near::None, "three characters");
    }

    #[test]
    fn case_is_folded_and_a_hyphen_is_a_character() {
        assert_eq!(near("CUSTNUM", &["Cust-Num"]), one("Cust-Num"));
        assert_eq!(near("cust_num", &["Cust-Num"]), one("Cust-Num"));
        assert_eq!(near("CUSTNAME", &["custname"]), Near::None, "the same name");
    }

    #[test]
    fn a_swap_is_one_edit() {
        assert_eq!(near("toatl", &["total"]), one("total"));
        assert_eq!(near("otTal", &["total"]), one("total"), "the first two");
        assert_eq!(near("otTel", &["total"]), Near::None, "two edits");
        assert_eq!(
            near("otal", &["total"]),
            Near::None,
            "another first character"
        );
        assert_eq!(near("ototal", &["total"]), Near::None);
        assert_eq!(near("tootal", &["total"]), one("total"));
    }

    #[test]
    fn another_prefix_or_digit_is_another_name() {
        assert_eq!(near("cCount", &["iCount"]), Near::None);
        assert_eq!(near("address1", &["address2"]), Near::None);
        assert_eq!(near("address", &["address1"]), Near::None);
    }

    #[test]
    fn an_ambiguous_abbreviation_is_no_typing_error() {
        assert_eq!(near("totals", &["totalsA", "totalsB", "total"]), Near::None);
        assert_eq!(near("totals", &["totalsAbc", "total"]), one("total"));
    }

    #[test]
    fn two_names_at_one_distance_are_both_named_and_three_are_not() {
        assert_eq!(
            near("price-c", &["price-b", "price-a"]),
            Near::Two("price-a".into(), "price-b".into())
        );
        assert_eq!(
            near("price-d", &["price-a", "price-b", "price-c"]),
            Near::None
        );
    }

    #[test]
    fn a_name_is_visible_from_its_offset() {
        let mut speller = Speller::default();
        let names = || [("total", 10), ("tosal", 0)].into_iter();
        assert_eq!(speller.near((), "toval", 5, names), one("tosal"));
        assert_eq!(
            speller.near((), "toval", 20, names),
            Near::Two("tosal".into(), "total".into())
        );
    }

    #[test]
    fn a_name_that_many_findings_misspell_is_searched_once() {
        let names: Vec<String> = (0..100).map(|i| format!("field{i:03}")).collect();
        let mut speller = Speller::default();
        for _ in 0..10_000 {
            speller.near((), "feild007", 0, || names.iter().map(|n| (n.as_str(), 0)));
        }
        assert_eq!(speller.compared, 100);
    }

    #[test]
    fn a_run_stops_at_its_comparisons() {
        let names: Vec<String> = (0..1_000).map(|i| format!("field{i:04}")).collect();
        let mut speller = Speller::default();
        let mut answers = 0;
        for i in 0..2_000 {
            let written = format!("feild{i:04}");
            let candidates = || names.iter().map(|n| (n.as_str(), 0));
            answers += usize::from(speller.near((), &written, 0, candidates) != Near::None);
        }
        assert_eq!(speller.compared, COMPARISONS_MAX);
        assert_eq!(answers, 500, "the searches that had comparisons left");
    }

    #[test]
    fn a_set_that_is_too_large_gives_no_hint() {
        let names: Vec<String> = (0..=SET_NAMES_MAX).map(|i| format!("f{i:05}x")).collect();
        let candidates = || names.iter().map(|n| (n.as_str(), 0));
        let near = Speller::default().near((), "f00007y", 0, candidates);
        assert_eq!(near, Near::None);
    }
}
