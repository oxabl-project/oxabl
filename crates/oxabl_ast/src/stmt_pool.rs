//! Flat statement arena (`StmtId`, `StmtList`, `StmtPool`).
//!
//! All [`Statement`] nodes of a parsed file live contiguously in one `Vec`,
//! referenced by 4-byte [`StmtId`] handles. Block bodies and parameter lists
//! live in a companion `Vec<StmtId>`, referenced by 8-byte [`StmtList`]
//! ranges. A parent never owns its children: it holds their handles, so a
//! statement is built once and never moved through the frames of the parser.
//! The pool also holds the `ASSIGN` pairs ([`AssignList`]) and the `RUN`
//! arguments ([`RunArgList`]) of the file, each in a flat vector of its own.
//! The pool is part of [`AstPools`](crate::AstPools) and carries no lifetime.
//!
//! `==` and `Clone` on a [`Statement`] are shallow for its children: they
//! compare and copy handles, which mean something only in their own pool.
//! Compare subtrees through the pool.

use std::fmt;
use std::num::NonZeroU32;
use std::ops::{Index, IndexMut};

use crate::{AssignPair, HeaderRecord, JoinRecord, QueryRecord, RunArgument, Statement};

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
    pub(crate) start: u32,
    pub(crate) len: u32,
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

/// Define an 8-byte range handle into one flat vector of a [`StmtPool`].
macro_rules! range_handle {
    ($(#[$doc:meta])* $name:ident, $items:literal) => {
        $(#[$doc])*
        #[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
        pub struct $name {
            pub(crate) start: u32,
            pub(crate) len: u32,
        }

        impl $name {
            #[doc = concat!("A list with no ", $items, " (it occupies no slot in the pool).")]
            pub const EMPTY: $name = $name { start: 0, len: 0 };

            #[doc = concat!("Number of ", $items, " in this list.")]
            #[inline]
            pub const fn len(self) -> usize {
                self.len as usize
            }

            #[doc = concat!("Whether this list holds no ", $items, ".")]
            #[inline]
            pub const fn is_empty(self) -> bool {
                self.len == 0
            }
        }
    };
}

range_handle!(
    /// Contiguous slice of [`AssignPair`]s stored inside a [`StmtPool`].
    AssignList,
    "assign pairs"
);
range_handle!(
    /// Contiguous slice of [`RunArgument`]s stored inside a [`StmtPool`].
    RunArgList,
    "run arguments"
);
range_handle!(
    /// Contiguous slice of [`HeaderRecord`]s stored inside a [`StmtPool`].
    HeaderRecordList,
    "header records"
);
range_handle!(
    /// Contiguous slice of [`JoinRecord`]s stored inside a [`StmtPool`].
    JoinRecordList,
    "joined records"
);
range_handle!(
    /// Contiguous slice of [`QueryRecord`]s stored inside a [`StmtPool`].
    QueryRecordList,
    "query records"
);

#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<StmtId>() == 4);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Option<StmtId>>() == 4);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<StmtList>() == 8);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<AssignList>() == 8);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<RunArgList>() == 8);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<HeaderRecordList>() == 8);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<JoinRecordList>() == 8);
const _: () = assert!(std::mem::size_of::<HeaderRecord>() <= 24);
const _: () = assert!(std::mem::size_of::<JoinRecord>() <= 20);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<QueryRecordList>() == 8);
const _: () = assert!(std::mem::size_of::<QueryRecord>() <= 40);

/// Borrow `len` items from `start` of `items`, or panic with a message that
/// names the handle and the pool it was given. A handle that is out of range
/// came from another program's pool.
#[inline]
fn range<'a, T>(items: &'a [T], start: u32, len: u32, what: &str) -> &'a [T] {
    if len == 0 {
        return &[];
    }
    let start = start as usize;
    let end = start + len as usize;
    match items.get(start..end) {
        Some(slice) => slice,
        None => panic!(
            "invalid {what} {start}..{end} for StmtPool with {} entries \
             (did you pass the owning Program's AstPools?)",
            items.len()
        ),
    }
}

/// Append `items` to `buffer` and return the `(start, len)` of the range.
#[inline]
fn append<T: Copy>(buffer: &mut Vec<T>, items: &[T], what: &str) -> (u32, u32) {
    let start = u32::try_from(buffer.len())
        .unwrap_or_else(|_| panic!("StmtPool {what} buffer exceeds u32::MAX"));
    let len = u32::try_from(items.len())
        .unwrap_or_else(|_| panic!("{what} list length exceeds u32::MAX"));
    buffer.extend_from_slice(items);
    (start, len)
}

/// Flat, contiguous storage for every [`Statement`] and statement list in one
/// parsed file.
///
/// Nodes are stored in the order they are pushed, which is the order the
/// parser finishes them: a child comes before its parent. Do not read the
/// order of the nodes as source order; follow the lists.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct StmtPool {
    pub(crate) nodes: Vec<Statement>,
    pub(crate) lists: Vec<StmtId>,
    pub(crate) assigns: Vec<AssignPair>,
    pub(crate) run_args: Vec<RunArgument>,
    pub(crate) header_records: Vec<HeaderRecord>,
    pub(crate) join_records: Vec<JoinRecord>,
    pub(crate) query_records: Vec<QueryRecord>,
}

impl StmtPool {
    /// Construct an empty pool with zero allocations.
    pub const fn new() -> Self {
        Self {
            nodes: Vec::new(),
            lists: Vec::new(),
            assigns: Vec::new(),
            run_args: Vec::new(),
            header_records: Vec::new(),
            join_records: Vec::new(),
            query_records: Vec::new(),
        }
    }

    /// Pre-allocate backing buffers for roughly `node_cap` statements and
    /// `list_cap` list entries.
    pub fn with_capacity(node_cap: usize, list_cap: usize) -> Self {
        Self {
            nodes: Vec::with_capacity(node_cap),
            lists: Vec::with_capacity(list_cap),
            assigns: Vec::new(),
            run_args: Vec::new(),
            header_records: Vec::new(),
            join_records: Vec::new(),
            query_records: Vec::new(),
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
        let (start, len) = append(&mut self.lists, items, "StmtList");
        StmtList { start, len }
    }

    /// Store a slice of [`AssignPair`]s contiguously and return its
    /// [`AssignList`].
    #[inline]
    pub fn push_assigns(&mut self, items: &[AssignPair]) -> AssignList {
        if items.is_empty() {
            return AssignList::EMPTY;
        }
        let (start, len) = append(&mut self.assigns, items, "AssignList");
        AssignList { start, len }
    }

    /// Store a slice of [`RunArgument`]s contiguously and return its
    /// [`RunArgList`].
    #[inline]
    pub fn push_run_args(&mut self, items: &[RunArgument]) -> RunArgList {
        if items.is_empty() {
            return RunArgList::EMPTY;
        }
        let (start, len) = append(&mut self.run_args, items, "RunArgList");
        RunArgList { start, len }
    }

    /// Store a slice of [`HeaderRecord`]s contiguously and return its
    /// [`HeaderRecordList`].
    #[inline]
    pub fn push_header_records(&mut self, items: &[HeaderRecord]) -> HeaderRecordList {
        if items.is_empty() {
            return HeaderRecordList::EMPTY;
        }
        let (start, len) = append(&mut self.header_records, items, "HeaderRecordList");
        HeaderRecordList { start, len }
    }

    /// Store a slice of [`JoinRecord`]s contiguously and return its
    /// [`JoinRecordList`].
    #[inline]
    pub fn push_join_records(&mut self, items: &[JoinRecord]) -> JoinRecordList {
        if items.is_empty() {
            return JoinRecordList::EMPTY;
        }
        let (start, len) = append(&mut self.join_records, items, "JoinRecordList");
        JoinRecordList { start, len }
    }

    /// Store a slice of [`QueryRecord`]s contiguously and return its
    /// [`QueryRecordList`].
    #[inline]
    pub fn push_query_records(&mut self, items: &[QueryRecord]) -> QueryRecordList {
        if items.is_empty() {
            return QueryRecordList::EMPTY;
        }
        let (start, len) = append(&mut self.query_records, items, "QueryRecordList");
        QueryRecordList { start, len }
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
    ///
    /// Panics if `list` does not belong to this pool.
    #[inline]
    pub fn list(&self, list: StmtList) -> &[StmtId] {
        range(&self.lists, list.start, list.len, "StmtList")
    }

    /// Borrow the [`AssignPair`]s represented by `list`.
    ///
    /// Panics if `list` does not belong to this pool.
    #[inline]
    pub fn assigns(&self, list: AssignList) -> &[AssignPair] {
        range(&self.assigns, list.start, list.len, "AssignList")
    }

    /// Borrow the [`RunArgument`]s represented by `list`.
    ///
    /// Panics if `list` does not belong to this pool.
    #[inline]
    pub fn run_args(&self, list: RunArgList) -> &[RunArgument] {
        range(&self.run_args, list.start, list.len, "RunArgList")
    }

    /// Borrow the [`HeaderRecord`]s represented by `list`.
    ///
    /// Panics if `list` does not belong to this pool.
    #[inline]
    pub fn header_records(&self, list: HeaderRecordList) -> &[HeaderRecord] {
        range(
            &self.header_records,
            list.start,
            list.len,
            "HeaderRecordList",
        )
    }

    /// Borrow the [`JoinRecord`]s represented by `list`.
    ///
    /// Panics if `list` does not belong to this pool.
    #[inline]
    pub fn join_records(&self, list: JoinRecordList) -> &[JoinRecord] {
        range(&self.join_records, list.start, list.len, "JoinRecordList")
    }

    /// Borrow the [`QueryRecord`]s represented by `list`.
    ///
    /// Panics if `list` does not belong to this pool.
    #[inline]
    pub fn query_records(&self, list: QueryRecordList) -> &[QueryRecord] {
        range(&self.query_records, list.start, list.len, "QueryRecordList")
    }

    /// The statements of `list`, in order.
    #[inline]
    pub fn iter(&self, list: StmtList) -> impl ExactSizeIterator<Item = &Statement> + '_ {
        self.list(list).iter().map(|&id| self.get(id))
    }

    /// Every stored statement, nested ones too, in the order they were pushed
    /// (not source order).
    #[inline]
    pub fn nodes(&self) -> &[Statement] {
        &self.nodes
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

    fn pair(n: u32) -> AssignPair {
        AssignPair {
            target: crate::ExprId::from_index(n as usize),
            value: crate::ExprId::from_index(n as usize + 1),
        }
    }

    fn arg(n: u32) -> RunArgument {
        RunArgument {
            direction: crate::ParameterDirection::Input,
            expression: crate::ExprId::from_index(n as usize),
        }
    }

    #[test]
    fn a_pushed_assign_list_reads_back_in_order() {
        let mut pool = StmtPool::new();
        let first = pool.push_assigns(&[pair(3), pair(0)]);
        let second = pool.push_assigns(&[pair(7)]);
        assert_eq!(pool.assigns(first), &[pair(3), pair(0)]);
        assert_eq!(pool.assigns(second), &[pair(7)]);
        assert_eq!(first.len(), 2);
        assert!(!first.is_empty());
    }

    #[test]
    fn a_pushed_run_arg_list_reads_back_in_order() {
        let mut pool = StmtPool::new();
        let first = pool.push_run_args(&[arg(3), arg(0)]);
        let second = pool.push_run_args(&[arg(7)]);
        assert_eq!(pool.run_args(first), &[arg(3), arg(0)]);
        assert_eq!(pool.run_args(second), &[arg(7)]);
        assert_eq!(first.len(), 2);
    }

    #[test]
    fn the_flat_lists_do_not_share_slots() {
        let (mut pool, ids) = pool_of(2);
        let stmts = pool.push_list(&ids);
        let assigns = pool.push_assigns(&[pair(0)]);
        let args = pool.push_run_args(&[arg(0), arg(1)]);
        assert_eq!(pool.list(stmts), &ids[..]);
        assert_eq!(pool.assigns(assigns), &[pair(0)]);
        assert_eq!(pool.run_args(args), &[arg(0), arg(1)]);
    }

    #[test]
    fn empty_assign_and_run_arg_lists_read_as_empty_slices() {
        let mut pool = StmtPool::new();
        assert!(AssignList::EMPTY.is_empty());
        assert!(RunArgList::EMPTY.is_empty());
        assert_eq!(pool.push_assigns(&[]), AssignList::EMPTY);
        assert_eq!(pool.push_run_args(&[]), RunArgList::EMPTY);
        assert!(pool.assigns(AssignList::EMPTY).is_empty());
        assert!(pool.run_args(RunArgList::EMPTY).is_empty());
        assert_eq!(AssignList::default(), AssignList::EMPTY);
        assert_eq!(RunArgList::default(), RunArgList::EMPTY);
    }

    #[test]
    #[should_panic(expected = "invalid StmtList 1..3 for StmtPool with 1 entries")]
    fn list_panics_on_a_list_of_another_pool() {
        let (mut pool, ids) = pool_of(1);
        pool.push_list(&ids);
        let (mut other, other_ids) = pool_of(3);
        other.push_list(&other_ids[..1]);
        let foreign = other.push_list(&other_ids[1..]);
        let _ = pool.list(foreign);
    }

    #[test]
    #[should_panic(expected = "invalid AssignList 1..3 for StmtPool with 1 entries")]
    fn assigns_panics_on_a_list_of_another_pool() {
        let mut pool = StmtPool::new();
        pool.push_assigns(&[pair(0)]);
        let mut other = StmtPool::new();
        other.push_assigns(&[pair(0)]);
        let foreign = other.push_assigns(&[pair(1), pair(2)]);
        let _ = pool.assigns(foreign);
    }

    #[test]
    #[should_panic(expected = "invalid RunArgList 0..2 for StmtPool with 0 entries")]
    fn run_args_panics_on_a_list_of_another_pool() {
        let mut other = StmtPool::new();
        let foreign = other.push_run_args(&[arg(0), arg(1)]);
        let _ = StmtPool::new().run_args(foreign);
    }
}
