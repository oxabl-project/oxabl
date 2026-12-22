//! A guard for loops that must move forward in every round.

/// Checks that a loop over a text or a token list moves forward in every
/// round. Each such loop ends because it does, so a round that stands still is
/// a defect that would otherwise hang and grow its output without end.
pub(crate) struct Progress {
    last: Option<usize>,
    limit: usize,
}

impl Progress {
    pub(crate) fn new() -> Self {
        Progress {
            last: None,
            limit: usize::MAX,
        }
    }

    /// As `new`, and every position is below `limit`: a loop over `limit`
    /// items that reads one in each round.
    pub(crate) fn within(limit: usize) -> Self {
        Progress { last: None, limit }
    }

    /// Call at the start of each round, with the position of the scan.
    #[track_caller]
    pub(crate) fn at(&mut self, position: usize) {
        assert!(
            self.last.is_none_or(|last| position > last),
            "the scan made no progress at {position}"
        );
        assert!(
            position < self.limit,
            "the scan passed its end at {position} of {}",
            self.limit
        );
        self.last = Some(position);
    }
}

#[cfg(test)]
mod tests {
    use super::Progress;

    #[test]
    #[should_panic(expected = "the scan made no progress at 3")]
    fn a_round_that_stands_still_panics() {
        let mut progress = Progress::new();
        progress.at(3);
        progress.at(3);
    }

    #[test]
    #[should_panic(expected = "the scan passed its end at 2 of 2")]
    fn a_round_past_the_last_item_panics() {
        let mut progress = Progress::within(2);
        progress.at(1);
        progress.at(2);
    }
}
