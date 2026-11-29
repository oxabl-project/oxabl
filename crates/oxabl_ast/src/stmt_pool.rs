//! Flat statement arena (`StmtId`, `StmtList`, `StmtPool`).
//!
//! All [`Statement`] nodes of a parsed file live contiguously in one `Vec`,
//! referenced by 4-byte [`StmtId`] handles. Block bodies and parameter lists
//! live in a companion `Vec<StmtId>`, referenced by 8-byte [`StmtList`]
//! ranges. A parent never owns its children: it holds their handles, so a
//! statement is built once and never moved through the frames of the parser.
//! The pool is part of [`AstPools`](crate::AstPools) and carries no lifetime.
//!
//! `==` and `Clone` on a [`Statement`] are shallow for its children: they
//! compare and copy handles, which mean something only in their own pool.
//! Compare subtrees through the pool.

use std::fmt;
use std::num::NonZeroU32;
use std::ops::{Index, IndexMut};

use crate::Statement;

/// Compact 4-byte handle into a [`StmtPool`].
///
/// Backed by [`NonZeroU32`] so `Option<StmtId>` is also 4 bytes.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct StmtId(NonZeroU32);

impl StmtId {
    /// Reserved sentinel for hand-constructed placeholder nodes.
    pub const DUMMY: StmtId = StmtId(NonZeroU32::MAX);

    #[inline]
    pub(crate) fn from_index(index: usize) -> Self {
        let raw = u32::try_from(index)
            .ok()
            .and_then(|n| n.checked_add(1))
            .and_then(NonZeroU32::new);
        match raw {
            Some(nz) if nz != NonZeroU32::MAX => StmtId(nz),
            _ => panic!("StmtPool capacity exceeded (index {index})"),
        }
    }

    /// Zero-based index inside the owning [`StmtPool`].
    #[inline]
    pub const fn index(self) -> usize {
        (self.0.get() - 1) as usize
    }

    /// Raw non-zero representation for diagnostics and debugging.
    #[inline]
    pub const fn as_u32(self) -> u32 {
        self.0.get()
    }
}

impl fmt::Debug for StmtId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if *self == Self::DUMMY {
            f.write_str("StmtId(DUMMY)")
        } else {
            write!(f, "StmtId({})", self.index())
        }
    }
}

/// Contiguous slice of [`StmtId`]s stored inside a [`StmtPool`].
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub struct StmtList {
    start: u32,
    len: u32,
}

impl StmtList {
    /// An empty statement list (occupies zero slots in the pool).
    pub const EMPTY: StmtList = StmtList { start: 0, len: 0 };

    /// Number of statements in this list.
    #[inline]
    pub const fn len(self) -> usize {
        self.len as usize
    }

    /// Whether this list contains zero statements.
    #[inline]
    pub const fn is_empty(self) -> bool {
        self.len == 0
    }
}

#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<StmtId>() == 4);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Option<StmtId>>() == 4);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<StmtList>() == 8);

/// Flat, contiguous storage for every [`Statement`] and statement list in one
/// parsed file.
///
/// Nodes are stored in the order they are pushed, which is the order the
/// parser finishes them: a child comes before its parent. Do not read the
/// order of the nodes as source order; follow the lists.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct StmtPool {
    nodes: Vec<Statement>,
    lists: Vec<StmtId>,
}

impl StmtPool {
    /// Construct an empty pool with zero allocations.
    pub const fn new() -> Self {
        Self {
            nodes: Vec::new(),
            lists: Vec::new(),
        }
    }

    /// Pre-allocate backing buffers for roughly `node_cap` statements and
    /// `list_cap` list entries.
    pub fn with_capacity(node_cap: usize, list_cap: usize) -> Self {
        Self {
            nodes: Vec::with_capacity(node_cap),
            lists: Vec::with_capacity(list_cap),
        }
    }

    /// Store `stmt` in the pool and return its [`StmtId`].
    #[inline]
    pub fn push(&mut self, stmt: Statement) -> StmtId {
        let id = StmtId::from_index(self.nodes.len());
        self.nodes.push(stmt);
        id
    }

    /// Store a slice of [`StmtId`]s contiguously and return its [`StmtList`].
    #[inline]
    pub fn push_list(&mut self, items: &[StmtId]) -> StmtList {
        if items.is_empty() {
            return StmtList::EMPTY;
        }
        let start = u32::try_from(self.lists.len())
            .unwrap_or_else(|_| panic!("StmtPool list buffer exceeds u32::MAX"));
        let len = u32::try_from(items.len())
            .unwrap_or_else(|_| panic!("StmtList length exceeds u32::MAX"));
        self.lists.extend_from_slice(items);
        StmtList { start, len }
    }

    /// Look up `id`, returning `None` if out of bounds or [`StmtId::DUMMY`].
    #[inline]
    pub fn try_get(&self, id: StmtId) -> Option<&Statement> {
        self.nodes.get(id.index())
    }

    /// Look up `id`. Panics if `id` does not belong to this pool.
    #[inline]
    pub fn get(&self, id: StmtId) -> &Statement {
        match self.try_get(id) {
            Some(stmt) => stmt,
            None => panic!(
                "invalid {id:?} for StmtPool of length {} \
                 (did you pass the owning Program's AstPools?)",
                self.nodes.len()
            ),
        }
    }

    /// Mutably look up `id` (used by the parser to stamp spans).
    #[inline]
    pub fn get_mut(&mut self, id: StmtId) -> &mut Statement {
        let len = self.nodes.len();
        match self.nodes.get_mut(id.index()) {
            Some(stmt) => stmt,
            None => panic!("invalid {id:?} for StmtPool of length {len}"),
        }
    }

    /// Borrow the slice of [`StmtId`]s represented by `list`.
    #[inline]
    pub fn list(&self, list: StmtList) -> &[StmtId] {
        if list.len == 0 {
            return &[];
        }
        let start = list.start as usize;
        let end = start + list.len as usize;
        &self.lists[start..end]
    }

    /// The statements of `list`, in order.
    #[inline]
    pub fn iter(&self, list: StmtList) -> impl ExactSizeIterator<Item = &Statement> + '_ {
        self.list(list).iter().map(|&id| self.get(id))
    }

    /// Number of stored statements.
    #[inline]
    pub fn len(&self) -> usize {
        self.nodes.len()
    }

    /// Whether the pool contains no statements.
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.nodes.is_empty()
    }
}

impl Index<StmtId> for StmtPool {
    type Output = Statement;

    #[inline]
    fn index(&self, id: StmtId) -> &Self::Output {
        self.get(id)
    }
}

impl IndexMut<StmtId> for StmtPool {
    #[inline]
    fn index_mut(&mut self, id: StmtId) -> &mut Self::Output {
        self.get_mut(id)
    }
}

impl Index<StmtList> for StmtPool {
    type Output = [StmtId];

    #[inline]
    fn index(&self, list: StmtList) -> &Self::Output {
        self.list(list)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::StatementKind;

    fn stmt() -> Statement {
        Statement::new(StatementKind::Empty)
    }

    fn pool_of(count: usize) -> (StmtPool, Vec<StmtId>) {
        let mut pool = StmtPool::new();
        let ids = (0..count).map(|_| pool.push(stmt())).collect();
        (pool, ids)
    }

    #[test]
    fn try_get_gives_the_node_of_a_valid_handle() {
        let (pool, ids) = pool_of(2);
        assert_eq!(pool.try_get(ids[0]), Some(&stmt()));
        assert_eq!(pool.try_get(ids[1]), Some(&stmt()));
    }

    #[test]
    fn try_get_gives_none_for_dummy() {
        let (pool, _) = pool_of(1);
        assert_eq!(pool.try_get(StmtId::DUMMY), None);
        assert_eq!(StmtPool::new().try_get(StmtId::DUMMY), None);
    }

    #[test]
    fn try_get_gives_none_for_an_out_of_range_handle() {
        let (pool, _) = pool_of(1);
        let (_, other) = pool_of(3);
        assert_eq!(pool.try_get(other[1]), None);
        assert_eq!(pool.try_get(other[2]), None);
    }

    #[test]
    #[should_panic(expected = "invalid StmtId(DUMMY) for StmtPool of length 1")]
    fn get_panics_on_dummy() {
        let (pool, _) = pool_of(1);
        let _ = pool.get(StmtId::DUMMY);
    }

    #[test]
    #[should_panic(expected = "invalid StmtId(2) for StmtPool of length 1")]
    fn get_panics_on_an_out_of_range_handle() {
        let (pool, _) = pool_of(1);
        let (_, other) = pool_of(3);
        let _ = pool.get(other[2]);
    }

    #[test]
    #[should_panic(expected = "invalid StmtId(DUMMY) for StmtPool of length 1")]
    fn get_mut_panics_on_dummy() {
        let (mut pool, _) = pool_of(1);
        let _ = pool.get_mut(StmtId::DUMMY);
    }

    #[test]
    #[should_panic(expected = "invalid StmtId(DUMMY)")]
    fn index_panics_on_dummy() {
        let (pool, _) = pool_of(1);
        let _ = &pool[StmtId::DUMMY];
    }

    #[test]
    fn get_mut_changes_the_stored_node() {
        let (mut pool, ids) = pool_of(2);
        pool.get_mut(ids[1]).span = crate::Span { start: 3, end: 9 };
        assert_eq!(pool[ids[1]].span, crate::Span { start: 3, end: 9 });
        assert_eq!(pool[ids[0]].span, crate::Span::DUMMY);
    }

    #[test]
    fn empty_list_reads_as_an_empty_slice() {
        let (pool, _) = pool_of(2);
        assert!(StmtList::EMPTY.is_empty());
        assert_eq!(StmtList::EMPTY.len(), 0);
        assert!(pool.list(StmtList::EMPTY).is_empty());
        assert!(StmtPool::new().list(StmtList::EMPTY).is_empty());
    }

    #[test]
    fn pushing_an_empty_list_gives_empty() {
        let (mut pool, ids) = pool_of(2);
        pool.push_list(&ids);
        assert_eq!(pool.push_list(&[]), StmtList::EMPTY);
    }

    #[test]
    fn a_pushed_list_reads_back_in_order() {
        let (mut pool, ids) = pool_of(3);
        let first = pool.push_list(&[ids[2], ids[0]]);
        let second = pool.push_list(&[ids[1]]);
        assert_eq!(pool.list(first), &[ids[2], ids[0]]);
        assert_eq!(pool.list(second), &[ids[1]]);
        assert_eq!(first.len(), 2);
        assert!(!first.is_empty());
        assert_eq!(pool.iter(first).count(), 2);
    }
}
