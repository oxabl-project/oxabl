//! The `oxabl check --fix` engine: the preferred fixes of one file, applied
//! together or not at all (`docs/design/quick-fixes.md`, "Several fixes in one
//! file"). It reads and writes no file.

use super::guard::{TextEdit, apply_edits, text_keeps_tokens};

/// One replaced range of the text: the bytes `start..end` become `new_text`.
/// An empty range is an insertion.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Replacement {
    pub start: usize,
    pub end: usize,
    pub new_text: String,
}

/// The preferred fix of one finding.
#[derive(Debug, Clone)]
pub struct FixRequest {
    /// The code of the finding, for example `TX006`.
    pub rule: String,
    /// Where the finding starts, in bytes of the text.
    pub finding_start: usize,
    pub title: String,
    /// The edits of the fix, in bytes of the text.
    pub edits: Vec<Replacement>,
}

/// Why a file is not fixed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Refusal {
    /// Two edits change the same bytes.
    Conflict,
    /// The fixed text differs from the text in more than the edits.
    Guard,
    /// An edit lies outside the text or inside a character.
    OutOfRange,
}

impl Refusal {
    /// The text of the `not fixed` line.
    pub fn reason(self) -> &'static str {
        match self {
            Refusal::Conflict => "two fixes change the same text",
            Refusal::Guard => "the fixed text changes more than the fixes",
            Refusal::OutOfRange => "a fix lies outside the text",
        }
    }
}

/// The fixed text of one file.
#[derive(Debug)]
pub struct Applied {
    pub text: String,
    /// The fixes that were applied, after duplicates and fixes inside a
    /// deleted range are left out.
    pub fixes: usize,
    /// For each applied fix whose finding was not deleted, its rule and the
    /// start of its finding in the fixed text. The finding is gone there when
    /// the fix did its work.
    pub resolved: Vec<(String, usize)>,
}

/// Apply `requests` to `text`: drop a repeated fix and a fix that lies in a
/// range another fix deletes, refuse overlapping edits, apply the rest from
/// the end, and check the token guard on the whole file.
///
/// `source` is the text of the file as the fault markers of the test builds
/// read it.
pub fn apply_fixes(
    text: &str,
    source_markers: &str,
    requests: Vec<FixRequest>,
) -> Result<Applied, Refusal> {
    oxabl_common::panic_if_injected(oxabl_common::panic_sites::FIX_APPLY, source_markers);
    let mut fixes = distinct(requests);
    drop_deleted(&mut fixes);
    fixes.sort_by(|a, b| {
        (a.finding_start, &a.title, &a.rule).cmp(&(b.finding_start, &b.title, &b.rule))
    });
    if oxabl_common::fault_injected(oxabl_common::panic_sites::FIX_CONFLICT, source_markers)
        && let [first, second, ..] = fixes.as_mut_slice()
        && let Some(edit) = second.edits.first()
    {
        first.edits.push(Replacement {
            start: edit.start.saturating_sub(1),
            end: (edit.end + 1).min(text.len()),
            new_text: String::new(),
        });
    }
    let mut edits: Vec<(usize, &Replacement)> = fixes
        .iter()
        .enumerate()
        .flat_map(|(at, fix)| fix.edits.iter().map(move |edit| (at, edit)))
        .collect();
    // Insertions at one offset keep the order of their findings.
    edits.sort_by_key(|(at, edit)| (edit.start, edit.end, *at));
    if edits.iter().any(|(_, edit)| {
        edit.start > edit.end
            || edit.end > text.len()
            || !text.is_char_boundary(edit.start)
            || !text.is_char_boundary(edit.end)
    }) {
        return Err(Refusal::OutOfRange);
    }
    if overlap(&edits) {
        return Err(Refusal::Conflict);
    }
    let text_edits: Vec<TextEdit> = edits
        .iter()
        .map(|(_, edit)| TextEdit {
            start: edit.start,
            end: edit.end,
            new_text: &edit.new_text,
        })
        .collect();
    let mut fixed = apply_edits(text, &text_edits).ok_or(Refusal::OutOfRange)?;
    if oxabl_common::fault_injected(oxabl_common::panic_sites::FIX_GUARD, source_markers) {
        fixed.push_str("\n+");
    }
    if !text_keeps_tokens(text, &text_edits, &fixed) {
        return Err(Refusal::Guard);
    }
    let removed = |at: usize| {
        edits
            .iter()
            .any(|(_, edit)| edit.new_text.is_empty() && edit.start <= at && at < edit.end)
    };
    let resolved = fixes
        .iter()
        .filter(|fix| !removed(fix.finding_start))
        .map(|fix| (fix.rule.clone(), shifted(&edits, fix.finding_start)))
        .collect();
    Ok(Applied {
        text: fixed,
        fixes: fixes.len(),
        resolved,
    })
}

/// `requests` with each repeated fix (same edits) once.
fn distinct(requests: Vec<FixRequest>) -> Vec<FixRequest> {
    let mut kept: Vec<FixRequest> = Vec::with_capacity(requests.len());
    for request in requests {
        if !kept.iter().any(|other| other.edits == request.edits) {
            kept.push(request);
        }
    }
    kept
}

/// Remove each fix whose every edit lies in a range that another fix deletes.
fn drop_deleted(fixes: &mut Vec<FixRequest>) {
    let deletions: Vec<(usize, usize, usize)> = fixes
        .iter()
        .enumerate()
        .flat_map(|(at, fix)| {
            fix.edits
                .iter()
                .filter(|edit| edit.start < edit.end && edit.new_text.is_empty())
                .map(move |edit| (at, edit.start, edit.end))
        })
        .collect();
    let inside = |at: usize, fix: &FixRequest| {
        !fix.edits.is_empty()
            && fix.edits.iter().all(|edit| {
                deletions.iter().any(|&(by, start, end)| {
                    by != at
                        && start <= edit.start
                        && edit.end <= end
                        && (start, end) != (edit.start, edit.end)
                })
            })
    };
    let dropped: Vec<bool> = fixes
        .iter()
        .enumerate()
        .map(|(at, fix)| inside(at, fix))
        .collect();
    let mut at = 0;
    fixes.retain(|_| {
        let keep = !dropped[at];
        at += 1;
        keep
    });
}

/// Whether two edits change the same bytes, or an insertion lies strictly
/// inside a replaced range. `edits` are sorted by start.
fn overlap(edits: &[(usize, &Replacement)]) -> bool {
    edits.windows(2).any(|pair| {
        let (_, first) = pair[0];
        let (_, second) = pair[1];
        second.start < first.end
    })
}

/// The position of `at` in the fixed text: each edit that ends at or before
/// it moves it by the length that edit adds or removes.
fn shifted(edits: &[(usize, &Replacement)], at: usize) -> usize {
    let (mut added, mut removed) = (0usize, 0usize);
    for (_, edit) in edits.iter().filter(|(_, edit)| edit.end <= at) {
        added += edit.new_text.len();
        removed += edit.end - edit.start;
    }
    // Every counted edit lies before `at`, so `removed` is at most `at`.
    (at + added).saturating_sub(removed)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn insert(at: usize, text: &str) -> Replacement {
        Replacement {
            start: at,
            end: at,
            new_text: text.to_string(),
        }
    }

    fn fix(rule: &str, finding: usize, edits: Vec<Replacement>) -> FixRequest {
        FixRequest {
            rule: rule.to_string(),
            finding_start: finding,
            title: rule.to_string(),
            edits,
        }
    }

    const TEXT: &str = "DEFINE VARIABLE a AS INTEGER.\nDEFINE VARIABLE b AS INTEGER.\n";

    #[test]
    fn two_insertions_are_applied_from_one_pass() {
        let applied = apply_fixes(
            TEXT,
            TEXT,
            vec![
                fix("TX006", 16, vec![insert(28, " NO-UNDO")]),
                fix("TX006", 46, vec![insert(58, " NO-UNDO")]),
            ],
        )
        .unwrap();
        assert_eq!(applied.fixes, 2);
        assert_eq!(
            applied.text,
            "DEFINE VARIABLE a AS INTEGER NO-UNDO.\nDEFINE VARIABLE b AS INTEGER NO-UNDO.\n"
        );
    }

    #[test]
    fn a_repeated_fix_counts_once() {
        let edits = vec![insert(28, " NO-UNDO")];
        let applied = apply_fixes(
            TEXT,
            TEXT,
            vec![fix("TX006", 16, edits.clone()), fix("TX006", 16, edits)],
        )
        .unwrap();
        assert_eq!(applied.fixes, 1);
    }

    #[test]
    fn a_fix_inside_a_deleted_range_is_dropped() {
        let applied = apply_fixes(
            TEXT,
            TEXT,
            vec![
                fix("TX006", 16, vec![insert(28, " NO-UNDO")]),
                fix(
                    "LINT0002",
                    16,
                    vec![Replacement {
                        start: 0,
                        end: 30,
                        new_text: String::new(),
                    }],
                ),
            ],
        )
        .unwrap();
        assert_eq!(applied.fixes, 1);
        assert_eq!(applied.text, "DEFINE VARIABLE b AS INTEGER.\n");
    }

    #[test]
    fn overlapping_edits_refuse_the_file() {
        let result = apply_fixes(
            TEXT,
            TEXT,
            vec![
                fix(
                    "A",
                    0,
                    vec![Replacement {
                        start: 0,
                        end: 6,
                        new_text: "define".to_string(),
                    }],
                ),
                fix("B", 3, vec![insert(3, "x")]),
            ],
        );
        assert_eq!(result.unwrap_err(), Refusal::Conflict);
    }

    #[test]
    fn an_edit_that_joins_tokens_fails_the_guard() {
        let result = apply_fixes(TEXT, TEXT, vec![fix("TX006", 16, vec![insert(28, "X")])]);
        assert_eq!(result.unwrap_err(), Refusal::Guard);
    }

    #[test]
    fn an_edit_past_the_end_is_out_of_range() {
        let result = apply_fixes(TEXT, TEXT, vec![fix("A", 0, vec![insert(999, "x")])]);
        assert_eq!(result.unwrap_err(), Refusal::OutOfRange);
    }
}
