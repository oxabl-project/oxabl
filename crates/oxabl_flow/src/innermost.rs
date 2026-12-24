//! Which of a set of spans is the innermost one at an offset, by binary search.

use std::collections::BinaryHeap;

use oxabl_ast::Span;

/// The answer for every offset, as one entry for each stretch of text where it
/// does not change.
#[derive(Debug, Clone)]
pub struct Innermost<T> {
    /// Where each stretch starts, ascending. Before the first, no span holds.
    starts: Vec<u32>,
    answers: Vec<Option<T>>,
}

impl<T: Copy> Innermost<T> {
    /// Of the spans that hold an offset, [`at`](Self::at) answers the one that
    /// starts last, and of those the one given last. The spans need not nest.
    pub fn new(spans: impl IntoIterator<Item = (Span, T)>) -> Self {
        let spans: Vec<(Span, T)> = spans.into_iter().collect();
        let mut by_start: Vec<usize> = (0..spans.len()).collect();
        by_start.sort_by_key(|&i| spans[i].0.start);
        let mut starts: Vec<u32> = spans.iter().flat_map(|(s, _)| [s.start, s.end]).collect();
        starts.sort_unstable();
        starts.dedup();
        // The spans that have started. One that has ended leaves when it
        // comes to the top.
        let mut open: BinaryHeap<(u32, usize)> = BinaryHeap::new();
        let mut next = by_start.iter().copied().peekable();
        let answers = starts
            .iter()
            .map(|&at| {
                while let Some(i) = next.next_if(|&i| spans[i].0.start <= at) {
                    open.push((spans[i].0.start, i));
                }
                while open.peek().is_some_and(|&(_, i)| spans[i].0.end <= at) {
                    open.pop();
                }
                open.peek().map(|&(_, i)| spans[i].1)
            })
            .collect();
        Self { starts, answers }
    }

    /// The value of the innermost span that holds `offset`.
    pub fn at(&self, offset: u32) -> Option<T> {
        let after = self.starts.partition_point(|&start| start <= offset);
        self.answers[..after].last().copied().flatten()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn span(start: u32, end: u32) -> Span {
        Span { start, end }
    }

    #[test]
    fn answers_as_a_search_of_every_span_does() {
        // Nested, adjacent, crossing, equal and empty spans.
        let spans = [
            span(2, 20),
            span(4, 8),
            span(8, 12),
            span(10, 16),
            span(4, 8),
            span(4, 6),
            span(14, 14),
            span(24, 26),
        ];
        let index = Innermost::new(spans.iter().copied().zip(0_usize..));
        for at in 0..30 {
            let searched = spans
                .iter()
                .enumerate()
                .filter(|(_, s)| s.start <= at && at < s.end)
                .max_by_key(|(_, s)| s.start)
                .map(|(i, _)| i);
            assert_eq!(index.at(at), searched, "offset {at}");
        }
    }

    #[test]
    fn no_span_holds_no_offset() {
        assert_eq!(Innermost::<u8>::new([]).at(0), None);
    }
}
