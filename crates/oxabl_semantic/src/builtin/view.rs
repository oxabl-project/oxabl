//! The reader of the built-in catalog blob. A `Catalog` borrows the bytes that `decode`
//! validated and answers from the columns in place. No read allocates, and the code has no
//! `unsafe`. A read of an index that a caller made up panics: ids come from the same catalog.

use std::cmp::Ordering;
use std::ops::Range;

use oxabl_ast::AccessModifier;

use super::format::{
    COLUMN_COUNT, Column, GROUP_COUNT, Group, MAX_NAME_BYTES, MAX_TYPE_NAME_BYTES, NONE_ID,
    PRIMITIVES, RefKind, member_flags, param_mode, type_flags, unpack_ref,
};
use super::ids::{
    BuiltinGenericId, BuiltinMemberId, BuiltinNameId, BuiltinTypeId, BuiltinTypeRef, StrRef,
};
use super::kinds::{
    BlobSource, BuiltinMemberKind, BuiltinParam, BuiltinShape, BuiltinType, PageForm, ParamMode,
    Tail,
};
use super::lookup::{Lookup, Pool};
use super::names::{FOLD, name_bucket};
use crate::ClassKind;

/// A validated catalog. Make one with [`Catalog::decode`].
#[derive(Debug, Clone)]
pub struct Catalog<'a> {
    pub(super) cols: [&'a [u8]; COLUMN_COUNT],
    pub(super) counts: [u32; GROUP_COUNT],
    /// The two string pools as bytes. A string is checked as UTF-8 when it is read as text, so
    /// the load of a catalog reads no pool (`decode` checks each pool whole).
    pub(super) names: &'a [u8],
    pub(super) strs: &'a [u8],
    hot: Hot<'a>,
    /// The hash tables of the type names and the member names and the decoded type references:
    /// those of the shipped catalog, made by its first call and kept for the process. A catalog that `decode`
    /// made has none, so a lookup searches its sorted names and nothing allocates.
    lookup: Option<&'a Lookup>,
    /// The decoded type references of `lookup`, read with no test of its tables.
    refs: Option<&'a [BuiltinType]>,
    pub(super) version: (u16, u16),
    pub(super) source: BlobSource,
}

/// The columns that the reads use, typed: a read of one of them needs no division of a length,
/// no second look at the column table and no test of the layout of the column.
#[derive(Debug, Clone, Copy)]
struct Hot<'a> {
    surface_start: &'a [[u8; 4]],
    surface_member: Planes<'a>,
    member_name: &'a [[u8; 2]],
    str_start: Starts<'a>,
    mname_start: Starts<'a>,
    type_flags: &'a [[u8; 2]],
    type_parent: &'a [[u8; 2]],
    type_member_start: Planes<'a>,
    type_ctor_count: &'a [u8],
    type_ancestor_start: Planes<'a>,
    ancestor: &'a [[u8; 2]],
    member_owner: &'a [[u8; 2]],
    member_flags: &'a [[u8; 2]],
    member_type: &'a [[u8; 2]],
    member_params: &'a [[u8; 2]],
    param_list_start: Planes<'a>,
    param_name: &'a [[u8; 2]],
    param_type: &'a [[u8; 2]],
    param_mode: &'a [u8],
    type_ref: &'a [[u8; 4]],
    tails: &'a [[u8; 2]],
}

/// A planar column of `u16` entries (`format::PLANAR`): the low bytes of every entry, then the
/// high bytes.
#[derive(Debug, Clone, Copy)]
pub(super) struct Planes<'a> {
    low: &'a [u8],
    high: &'a [u8],
}

impl<'a> Planes<'a> {
    fn of(column: &'a [u8]) -> Self {
        let (low, high) = column.split_at(column.len() / 2);
        Self { low, high }
    }

    /// The entry at `index`.
    #[inline]
    fn at(self, index: u32) -> u32 {
        let at = index as usize;
        u32::from(self.low[at]) | u32::from(self.high[at]) << 8
    }

    /// The entries `index` and `index + 1`: the range of a start column.
    #[inline]
    fn range(self, index: u32) -> Range<u32> {
        self.at(index)..self.at(index + 1)
    }

    /// The same column, entries `start..end`.
    fn slice(self, start: u32, end: u32) -> Self {
        let (start, end) = (start as usize, end as usize);
        Self {
            low: &self.low[start..end],
            high: &self.high[start..end],
        }
    }
}

/// The starts of a pool of text: the planes of the blob, and the starts that the lookup of the
/// shipped catalog decoded from them once for the process as `u16` (empty for a catalog that
/// `decode` made, which allocates nothing, and for a pool over 64 KB). A read takes the two decoded
/// starts of a text with one test of the bound, and reads the planes when there are none.
#[derive(Debug, Clone, Copy)]
pub(super) struct Starts<'a> {
    planes: Planes32<'a>,
    decoded: &'a [u16],
}

impl<'a> Starts<'a> {
    pub(super) fn of(planes: Planes32<'a>) -> Self {
        Self {
            planes,
            decoded: &[],
        }
    }

    /// The start of the text `index` and its end, the start of the next one.
    #[inline(always)]
    pub(super) fn span(self, index: usize) -> (usize, usize) {
        match self.decoded.get(index..index + 2) {
            Some(&[start, end]) => (usize::from(start), usize::from(end)),
            _ => self.planes.span_cold(index),
        }
    }

    /// Every entry, in order, when each fits a `u16` (the pool holds at most 64 KB); else none.
    /// The starts rise, so the last one bounds them all: the two high planes are zero and only
    /// the two low planes are read, in one pass that the compiler vectorizes.
    pub(super) fn decode(self) -> Box<[u16]> {
        let [low, high, ..] = self.planes.planes;
        let count = self.planes.len();
        let last = count.checked_sub(1).map_or(0, |at| self.planes.at(at));
        if u16::try_from(last).is_err() {
            return Box::default();
        }
        assert_eq!(low.len(), high.len(), "the planes of one column");
        low.iter()
            .zip(high)
            .map(|(&low, &high)| u16::from_le_bytes([low, high]))
            .collect()
    }

    /// The same starts, read from `decoded`, which [`Self::decode`] made: all of them, or none.
    pub(super) fn with_decoded(self, decoded: &'a [u16]) -> Self {
        assert!(
            decoded.is_empty() || decoded.len() == self.planes.len(),
            "every start decoded, or none"
        );
        Self { decoded, ..self }
    }
}

/// A planar column of `u32` entries (`format::PLANAR`): the four planes of bytes, lowest first.
#[derive(Debug, Clone, Copy)]
pub(super) struct Planes32<'a> {
    planes: [&'a [u8]; 4],
}

impl<'a> Planes32<'a> {
    pub(super) fn of(column: &'a [u8]) -> Self {
        assert_eq!(column.len() % 4, 0, "a column of u32 entries");
        let n = column.len() / 4;
        let (p0, rest) = column.split_at(n);
        let (p1, rest) = rest.split_at(n);
        let (p2, p3) = rest.split_at(n);
        Self {
            planes: [p0, p1, p2, p3],
        }
    }

    /// The number of entries.
    pub(super) fn len(self) -> usize {
        self.planes[0].len()
    }

    /// The entries `index` and `index + 1` out of line: the read of a catalog that has no decoded
    /// starts.
    #[cold]
    #[inline(never)]
    fn span_cold(self, index: usize) -> (usize, usize) {
        (self.at(index) as usize, self.at(index + 1) as usize)
    }

    /// The entry at `index`.
    #[inline(always)]
    pub(super) fn at(self, index: usize) -> u32 {
        let [p0, p1, p2, p3] = self.planes;
        u32::from_le_bytes([p0[index], p1[index], p2[index], p3[index]])
    }
}

/// The text of a string of a pool. A string that is not UTF-8 reads as the empty text: `decode`
/// refuses such a blob, so only a caller of `decode_trusted` on bytes that no test checked can
/// meet one.
fn text(bytes: &[u8]) -> &str {
    std::str::from_utf8(bytes).unwrap_or("")
}

fn le16(record: [u8; 2]) -> u32 {
    u32::from(u16::from_le_bytes(record))
}

fn le32(record: [u8; 4]) -> u32 {
    u32::from_le_bytes(record)
}

impl<'a> Catalog<'a> {
    /// The catalog over columns whose lengths the structure checks proved.
    pub(super) fn assemble(
        cols: &[&'a [u8]; COLUMN_COUNT],
        counts: [u32; GROUP_COUNT],
        version: (u16, u16),
        source: BlobSource,
    ) -> Self {
        let chunks2 = |column: Column| cols[column.index()].as_chunks::<2>().0;
        let chunks4 = |column: Column| cols[column.index()].as_chunks::<4>().0;
        let planes = |column: Column| {
            debug_assert!(column.is_planar());
            Planes::of(cols[column.index()])
        };
        let hot = Hot {
            surface_start: chunks4(Column::TypeSurfaceStart),
            surface_member: planes(Column::SurfaceMember),
            member_name: chunks2(Column::MemberName),
            str_start: Starts::of(Planes32::of(cols[Column::StrStart.index()])),
            mname_start: Starts::of(Planes32::of(cols[Column::MnameStart.index()])),
            type_flags: chunks2(Column::TypeFlags),
            type_parent: chunks2(Column::TypeParent),
            type_member_start: planes(Column::TypeMemberStart),
            type_ctor_count: cols[Column::TypeCtorCount.index()],
            type_ancestor_start: planes(Column::TypeAncestorStart),
            ancestor: chunks2(Column::Ancestor),
            member_owner: chunks2(Column::MemberOwner),
            member_flags: chunks2(Column::MemberFlags),
            member_type: chunks2(Column::MemberType),
            member_params: chunks2(Column::MemberParams),
            param_list_start: planes(Column::ParamListStart),
            param_name: chunks2(Column::ParamName),
            param_type: chunks2(Column::ParamType),
            param_mode: cols[Column::ParamMode.index()],
            type_ref: chunks4(Column::TypeRef),
            tails: chunks2(Column::Tails),
        };
        Self {
            cols: *cols,
            counts,
            names: cols[Column::MnamePool.index()],
            strs: cols[Column::StrPool.index()],
            hot,
            lookup: None,
            refs: None,
            version,
            source,
        }
    }

    /// The same catalog, with the tables of `lookup` for its lookups and its type references,
    /// each made now if it was not, so that no read allocates after this call.
    pub(super) fn with_lookup(self, lookup: &'a Lookup) -> Self {
        let catalog = Self {
            lookup: Some(lookup),
            ..self
        };
        let decode = |id: u32| catalog.decode_ref(le32(catalog.hot.type_ref[id as usize]));
        lookup.fill(
            (catalog.type_count(), catalog.type_pool()),
            (catalog.name_count(), catalog.name_pool()),
            (catalog.count(Group::TypeRefs), &decode),
        );
        let refs = lookup.refs();
        assert!(
            refs.is_some_and(|refs| refs.len() == catalog.count(Group::TypeRefs) as usize),
            "the lookup decoded every type reference"
        );
        let (str_start, mname_start) = lookup.starts();
        let hot = Hot {
            str_start: catalog.hot.str_start.with_decoded(str_start),
            mname_start: catalog.hot.mname_start.with_decoded(mname_start),
            ..catalog.hot
        };
        Self {
            refs,
            hot,
            ..catalog
        }
    }

    /// Every check of the validation (`docs/design/builtin-data-layout.md`). `None` for a blob
    /// that fails one of them: the bytes of a cache file are untrusted.
    pub fn decode(bytes: &'a [u8]) -> Option<Catalog<'a>> {
        super::validate::decode(bytes)
    }

    /// The structure checks of [`Catalog::decode`] only (header, columns, counts, lengths), not
    /// the content passes. It does not check the UTF-8 of the string pools: a string is checked
    /// when it is read as text. Use it only for bytes that a test decoded with every check, as
    /// `shipped` does. A reader of other bytes can panic on an index, never read outside them.
    pub fn decode_trusted(bytes: &'a [u8]) -> Option<Catalog<'a>> {
        super::validate::decode_trusted(bytes)
    }

    /// The version of OpenEdge that the catalog describes: major and minor.
    pub fn version(&self) -> (u16, u16) {
        self.version
    }

    pub fn source(&self) -> BlobSource {
        self.source
    }

    pub fn type_count(&self) -> u32 {
        self.count(Group::Types)
    }

    pub fn member_count(&self) -> u32 {
        self.count(Group::Members)
    }

    pub fn name_count(&self) -> u32 {
        self.count(Group::Names)
    }

    /// Every type, in the order of the folded qualified names.
    pub fn types(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId> + use<> {
        (0..self.type_count()).map(BuiltinTypeId::from_index)
    }

    /// Every member row, in the order of the rows: the rows of the first type, then the second.
    pub fn members(&self) -> impl ExactSizeIterator<Item = BuiltinMemberId> + use<> {
        (0..self.member_count()).map(BuiltinMemberId::from_index)
    }

    /// The type that `prefix` and `name` spell together (`prefix.name`, or `name` alone when
    /// `prefix` is empty), in any case. Generic arguments after a `<` in `name` are ignored.
    ///
    /// The shipped catalog hashes the key eight bytes at a time and compares the names of its
    /// slots, about one for each lookup. Another catalog searches its sorted names and allocates nothing.
    pub fn type_named(&self, prefix: &str, name: &str) -> Option<BuiltinTypeId> {
        let Some(table) = self.lookup.and_then(Lookup::types) else {
            return self.type_named_by_search(prefix, name);
        };
        let name = name.split_once('<').map_or(name, |(head, _)| head);
        let mut joined = [0u8; MAX_TYPE_NAME_BYTES];
        let key = if prefix.is_empty() && name.len() <= MAX_TYPE_NAME_BYTES {
            name.as_bytes()
        } else {
            join_into(prefix, name, &mut joined)?
        };
        let id = table.find(key, self.type_pool())?;
        debug_assert!(id < self.type_count());
        Some(BuiltinTypeId::from_index(id))
    }

    /// [`Self::type_named`] by a binary search of the sorted names, with no table. Each
    /// comparison starts after the bytes that the two nearest names of the search already share
    /// with the key: the names share long prefixes (`OpenEdge.Core.`).
    pub(super) fn type_named_by_search(&self, prefix: &str, name: &str) -> Option<BuiltinTypeId> {
        let name = name.split_once('<').map_or(name, |(head, _)| head);
        let mut key = [0u8; MAX_TYPE_NAME_BYTES];
        let key = fold_joined(prefix, name, &mut key)?;
        let (mut lo, mut hi) = (0, self.type_count());
        let (mut shared_lo, mut shared_hi) = (0usize, 0usize);
        while lo < hi {
            let mid = lo + (hi - lo) / 2;
            let stored = self.str_bytes(mid);
            let (order, shared) = cmp_folded_from(stored, key, shared_lo.min(shared_hi));
            match order {
                Ordering::Less => {
                    lo = mid + 1;
                    shared_lo = shared;
                }
                Ordering::Greater => {
                    hi = mid;
                    shared_hi = shared;
                }
                Ordering::Equal => return Some(BuiltinTypeId::from_index(mid)),
            }
        }
        None
    }

    /// The member row at `index` in the order of the rows: the inverse of `BuiltinMemberId::index`,
    /// for a key that a client sends back. `None` past the last row. No walk.
    pub fn member_at(&self, index: u32) -> Option<BuiltinMemberId> {
        (index < self.member_count()).then(|| BuiltinMemberId::from_index(index))
    }

    pub fn ty(&self, id: BuiltinTypeId) -> TypeView<'_> {
        assert!(id.index() < self.type_count());
        TypeView {
            cat: self,
            index: id.index(),
        }
    }

    pub fn member(&self, id: BuiltinMemberId) -> MemberView<'_> {
        assert!(id.index() < self.member_count());
        MemberView {
            cat: self,
            index: id.index(),
        }
    }

    /// The name id of a member name, in any case. A text over `MAX_NAME_BYTES` names no member.
    ///
    /// The shipped catalog hashes the text eight bytes at a time and compares the names of its
    /// slots.
    /// Another catalog reads the bucket of the first two bytes of the text and searches its
    /// sorted names, and allocates nothing.
    pub fn member_name(&self, text: &str) -> Option<BuiltinNameId> {
        let Some(table) = self.lookup.and_then(Lookup::names) else {
            return self.member_name_by_search(text);
        };
        let key = text.as_bytes();
        if key.len() > MAX_NAME_BYTES {
            return None;
        }
        let id = table.find(key, self.name_pool())?;
        debug_assert!(id < self.name_count());
        Some(BuiltinNameId::from_index(id))
    }

    /// [`Self::member_name`] by the buckets and a binary search of the sorted names, with no
    /// table. Each comparison starts after the bytes that the names around it share with the
    /// key; the names of a bucket share its letters (a letter has a class of its own).
    pub(super) fn member_name_by_search(&self, text: &str) -> Option<BuiltinNameId> {
        let mut folded = [0u8; MAX_NAME_BYTES];
        let key = fold_into(text.as_bytes(), &mut folded)?;
        let bucket = name_bucket(key);
        let (mut lo, mut hi) = (
            self.at16(Column::MnameBucket, bucket),
            self.at16(Column::MnameBucket, bucket + 1),
        );
        let letters = key
            .iter()
            .take(2)
            .take_while(|b| b.is_ascii_lowercase())
            .count();
        let (mut shared_lo, mut shared_hi) = (letters, letters);
        while lo < hi {
            let mid = lo + (hi - lo) / 2;
            let id = BuiltinNameId::from_index(mid);
            let (order, shared) =
                cmp_folded_from(self.name_bytes(id), key, shared_lo.min(shared_hi));
            match order {
                Ordering::Less => {
                    lo = mid + 1;
                    shared_lo = shared;
                }
                Ordering::Greater => {
                    hi = mid;
                    shared_hi = shared;
                }
                Ordering::Equal => return Some(id),
            }
        }
        None
    }

    /// The two hash tables, made if they were not: for a test of the hash. `None` for a
    /// catalog with no tables.
    #[cfg(test)]
    pub(super) fn lookup_tables(
        &self,
    ) -> Option<(&super::lookup::HashTable, &super::lookup::HashTable)> {
        let lookup = self.lookup?;
        Some((lookup.types()?, lookup.names()?))
    }

    /// The pool of the type names: the first strings of the string pool, one for each type.
    fn type_pool(&self) -> Pool<'a> {
        Pool {
            starts: self.hot.str_start,
            bytes: self.strs,
        }
    }

    /// The pool of the member names.
    fn name_pool(&self) -> Pool<'a> {
        Pool {
            starts: self.hot.mname_start,
            bytes: self.names,
        }
    }

    /// The text of a member name, as the documentation spells it. Out of line: it has many
    /// callers, and the call costs less than the code of the read in each.
    #[inline(never)]
    pub fn name_text(&self, id: BuiltinNameId) -> &'a str {
        text(self.name_bytes(id))
    }

    pub(super) fn name_bytes(&self, id: BuiltinNameId) -> &'a [u8] {
        let (start, end) = self.hot.mname_start.span(id.index() as usize);
        &self.names[start..end]
    }

    pub fn str(&self, id: StrRef) -> &'a str {
        self.str_at(id.index())
    }

    /// The candidates of `name` on `ty`, nearest first. The tails are not in it. The surface
    /// holds member rows only: the name of an entry is the name of its row.
    pub fn members_named(&self, ty: BuiltinTypeId, name: BuiltinNameId) -> MemberRange<'_> {
        self.surface_run(ty, name).1
    }

    /// The place of the rows that a reference to the member `name` of `ty` reads, and the rows:
    /// the rows of the name in the surface of the type, else the rows of the name in the members
    /// of `Progress.Lang.Object`. The place is the first entry of the name in the surface, or the
    /// length of the surface plus the place of the first row in the tail: one number for each
    /// name that the type answers, below [`Self::member_slots`]. `None` when neither has the name.
    pub(crate) fn member_slot(
        &self,
        ty: BuiltinTypeId,
        name: BuiltinNameId,
    ) -> Option<(u32, MemberRange<'_>)> {
        let (first, own) = self.surface_run(ty, name);
        if !own.is_empty() {
            return Some((first, own));
        }
        let tail = self.tail_named(Tail::Object, name);
        if tail.is_empty() {
            return None;
        }
        let len = self.surface_len(ty);
        Some((len + tail.start - self.tail_start(Tail::Object), tail))
    }

    /// The bound of the places of [`Self::member_slot`] for `ty`.
    pub(crate) fn member_slots(&self, ty: BuiltinTypeId) -> u32 {
        self.surface_len(ty) + self.tail_end(Tail::Object) - self.tail_start(Tail::Object)
    }

    /// The name id of each place of [`Self::member_slot`] for `ty`, in the order of the places: the
    /// entries of the surface of the type, then the rows of the members of `Progress.Lang.Object`.
    /// Each part is in the order of the name ids. `push` takes each one.
    pub(crate) fn member_slot_names(&self, ty: BuiltinTypeId, push: &mut impl FnMut(u16)) {
        let names = self.hot.member_name;
        let surface = self.surface(ty);
        let tail = self.tail(Tail::Object);
        for id in surface.into_iter().chain(tail) {
            let name = u16::from_le_bytes(names[id.index() as usize]);
            push(name);
        }
    }

    /// The number of entries of the surface of `ty`.
    pub(crate) fn surface_len(&self, ty: BuiltinTypeId) -> u32 {
        let at = ty.index() as usize;
        le32(self.hot.surface_start[at + 1]) - le32(self.hot.surface_start[at])
    }

    /// [`Self::members_named`], with the place of its first entry in the surface of the type.
    fn surface_run(&self, ty: BuiltinTypeId, name: BuiltinNameId) -> (u32, MemberRange<'_>) {
        let at = ty.index() as usize;
        let start = le32(self.hot.surface_start[at]);
        let len = le32(self.hot.surface_start[at + 1]) - start;
        let key = name.index();
        let names = self.hot.member_name;
        let entries = self.hot.surface_member.slice(start, start + len);
        let name_of = |entry: u32| le16(names[entries.at(entry) as usize]);
        // The first entry with the name: a search that halves the range with a test of its middle.
        let first = lower_bound(0, len, |entry| name_of(entry) < key);
        // Most names have one or two candidates: look at the next entries before a search.
        let mut last = first;
        while last < len.min(first + GALLOP) && name_of(last) == key {
            last += 1;
        }
        if last == first + GALLOP {
            last = lower_bound(last, len, |entry| name_of(entry) <= key);
        }
        (
            first,
            MemberRange::surface(self.hot.surface_member, start + first, start + last),
        )
    }

    /// Every row of a shared tail, in the order of the name ids.
    pub fn tail(&self, tail: Tail) -> MemberRange<'_> {
        MemberRange::rows(self.tail_start(tail), self.tail_end(tail))
    }

    /// The members of a shared tail that are called `name`.
    pub fn tail_named(&self, tail: Tail, name: BuiltinNameId) -> MemberRange<'_> {
        let (start, end) = (self.tail_start(tail), self.tail_end(tail));
        let key = name.index();
        let names = self.hot.member_name;
        let lo = lower_bound(start, end, |i| le16(names[i as usize]) < key);
        let hi = lower_bound(lo, end, |i| le16(names[i as usize]) <= key);
        MemberRange::rows(lo, hi)
    }

    fn tail_start(&self, tail: Tail) -> u32 {
        le16(self.hot.tails[tail.slot() as usize])
    }

    fn tail_end(&self, tail: Tail) -> u32 {
        le16(self.hot.tails[tail.slot() as usize + 1])
    }

    /// The whole flattened surface of a type, in name order.
    pub fn surface(&self, ty: BuiltinTypeId) -> MemberRange<'_> {
        let at = ty.index() as usize;
        let start = le32(self.hot.surface_start[at]);
        let end = le32(self.hot.surface_start[at + 1]);
        MemberRange::surface(self.hot.surface_member, start, end)
    }

    /// The constructors of a type.
    pub fn constructors(&self, ty: BuiltinTypeId) -> MemberRange<'_> {
        let start = self.hot.type_member_start.at(ty.index());
        let count = u32::from(self.hot.type_ctor_count[ty.index() as usize]);
        MemberRange::rows(start, start + count)
    }

    /// The type that a type reference names.
    #[inline]
    pub fn type_ref(&self, id: BuiltinTypeRef) -> BuiltinType {
        let at = id.index() as usize;
        match self.refs {
            Some(refs) => refs[at],
            None => self.decode_ref(le32(self.hot.type_ref[at])),
        }
    }

    /// The generic type of an instance.
    pub fn generic_base(&self, id: BuiltinGenericId) -> BuiltinTypeId {
        BuiltinTypeId::from_index(self.at16(Column::GenericBase, id.index()))
    }

    /// The arguments of a generic instance.
    pub fn generic_args(&self, id: BuiltinGenericId) -> impl ExactSizeIterator<Item = BuiltinType> {
        let span = self.range16(Column::GenericStart, id.index());
        span.map(|i| self.type_ref(BuiltinTypeRef::from_index(self.at16(Column::GenericArg, i))))
    }

    pub(super) fn count(&self, group: Group) -> u32 {
        self.counts[group.index()]
    }

    pub(super) fn col(&self, column: Column) -> &'a [u8] {
        self.cols[column.index()]
    }

    pub(super) fn u8s(&self, column: Column) -> &'a [u8] {
        self.col(column)
    }

    pub(super) fn u16s(&self, column: Column) -> &'a [[u8; 2]] {
        debug_assert!(!column.is_planar(), "{column:?} is read with at16");
        self.col(column).as_chunks::<2>().0
    }

    pub(super) fn u32s(&self, column: Column) -> &'a [[u8; 4]] {
        self.col(column).as_chunks::<4>().0
    }

    pub(super) fn at16(&self, column: Column, index: u32) -> u32 {
        if column.is_planar() {
            let col = self.col(column);
            let (low, high) = col.split_at(col.len() / 2);
            return u32::from(low[index as usize]) | u32::from(high[index as usize]) << 8;
        }
        u32::from(u16::from_le_bytes(self.u16s(column)[index as usize]))
    }

    pub(super) fn at32(&self, column: Column, index: u32) -> u32 {
        if column.is_planar() {
            return Planes32::of(self.col(column)).at(index as usize);
        }
        u32::from_le_bytes(self.u32s(column)[index as usize])
    }

    pub(super) fn at8(&self, column: Column, index: u32) -> u32 {
        u32::from(self.u8s(column)[index as usize])
    }

    pub(super) fn at_i64(&self, column: Column, index: u32) -> i64 {
        let chunks = self.col(column).as_chunks::<8>().0;
        i64::from_le_bytes(chunks[index as usize])
    }

    /// The rows `start[index]..start[index + 1]` of a `u16` start column.
    pub(super) fn range16(&self, column: Column, index: u32) -> Range<u32> {
        self.at16(column, index)..self.at16(column, index + 1)
    }

    pub(super) fn range32(&self, column: Column, index: u32) -> Range<u32> {
        self.at32(column, index)..self.at32(column, index + 1)
    }

    /// The text of the string `index`. Out of line, as [`Self::name_text`].
    #[inline(never)]
    pub(super) fn str_at(&self, index: u32) -> &'a str {
        text(self.str_bytes(index))
    }

    pub(super) fn str_bytes(&self, index: u32) -> &'a [u8] {
        let (start, end) = self.hot.str_start.span(index as usize);
        &self.strs[start..end]
    }

    fn decode_ref(&self, raw: u32) -> BuiltinType {
        let Some((kind, extent, payload)) = unpack_ref(raw) else {
            return BuiltinType::Unknown;
        };
        match kind {
            RefKind::Void => BuiltinType::Void,
            RefKind::Primitive => PRIMITIVES
                .get(payload as usize)
                .map_or(BuiltinType::Unknown, |primitive| {
                    BuiltinType::Primitive(*primitive, extent)
                }),
            RefKind::Class => BuiltinType::Class(BuiltinTypeId::from_index(payload), extent),
            RefKind::TypeParam => u8::try_from(payload).map_or(BuiltinType::Unknown, |index| {
                BuiltinType::TypeParam(index, extent)
            }),
            RefKind::GenericInstance => {
                BuiltinType::GenericInstance(BuiltinGenericId::from_index(payload), extent)
            }
            RefKind::External => BuiltinType::External(StrRef::from_index(payload), extent),
            RefKind::Shape => {
                BuiltinShape::from_bits(payload).map_or(BuiltinType::Unknown, BuiltinType::Shape)
            }
            RefKind::Any => BuiltinType::Any,
            RefKind::SelfType => BuiltinType::SelfType,
            RefKind::Unknown => BuiltinType::Unknown,
        }
    }

    /// The facts of the member row `id` that an overload set keeps, read from their columns with
    /// no view: its flags and the rows of its parameter list.
    #[inline]
    pub(crate) fn row_facts(&self, id: BuiltinMemberId) -> RowFacts {
        let at = id.index() as usize;
        let list = le16(self.hot.member_params[at]);
        RowFacts {
            flags: le16(self.hot.member_flags[at]),
            params: self.hot.param_list_start.range(list),
        }
    }

    /// The direction of the parameter at `row` of the parameter columns, with no other field
    /// decoded: the overload pick reads it for each candidate.
    #[inline]
    pub(crate) fn param_mode(&self, row: u32) -> ParamMode {
        mode_of(u32::from(self.hot.param_mode[row as usize]))
    }

    /// Whether every parameter of the rows `params` of the parameter columns reads as `INPUT`:
    /// its direction is `INPUT`, or none (a `BUFFER` parameter).
    #[inline]
    pub(crate) fn params_all_input(&self, params: Range<u32>) -> bool {
        let range = params.start as usize..params.end as usize;
        // Direction 0 (`INPUT`) and 3 (none) are the two whose successor has no bit 1.
        self.hot.param_mode.get(range).is_some_and(|modes| {
            modes
                .iter()
                .all(|&bits| (bits & 3).wrapping_add(1) & 2 == 0)
        })
    }

    /// The type reference of the member row `id`: two rows with the same one have the same type.
    #[inline]
    pub(crate) fn member_type_ref(&self, id: BuiltinMemberId) -> BuiltinTypeRef {
        BuiltinTypeRef::from_index(le16(self.hot.member_type[id.index() as usize]))
    }

    /// The mode bits of the parameter at `row` of the parameter columns (`format::param_mode`).
    #[inline]
    pub(crate) fn param_mode_bits(&self, row: u32) -> u8 {
        self.hot.param_mode[row as usize]
    }

    /// The type of the parameter at `row` of the parameter columns.
    #[inline]
    pub(crate) fn param_type(&self, row: u32) -> BuiltinType {
        self.type_ref(BuiltinTypeRef::from_index(le16(
            self.hot.param_type[row as usize],
        )))
    }

    fn param(&self, row: u32) -> BuiltinParam {
        let at = row as usize;
        let bits = u32::from(self.hot.param_mode[at]);
        let mode = mode_of(bits);
        BuiltinParam {
            mode,
            append: bits & param_mode::APPEND != 0,
            bind: bits & param_mode::BIND != 0,
            by_reference: bits & param_mode::BY_REFERENCE != 0,
            name: StrRef::from_index(le16(self.hot.param_name[at])),
            ty: self.type_ref(BuiltinTypeRef::from_index(le16(self.hot.param_type[at]))),
        }
    }
}

/// The facts of a member row ([`Catalog::row_facts`]).
#[derive(Debug, Clone)]
pub(crate) struct RowFacts {
    /// The bits of `MEMBER_FLAGS` (`format::member_flags`).
    pub(crate) flags: u32,
    /// The rows of the parameter list in the parameter columns.
    pub(crate) params: Range<u32>,
}

/// The direction of the mode bits of a parameter.
#[inline]
fn mode_of(bits: u32) -> ParamMode {
    match bits & param_mode::DIRECTION_MASK {
        1 => ParamMode::Output,
        2 => ParamMode::InputOutput,
        _ => ParamMode::Input,
    }
}

/// The candidates that `members_named` counts one by one before it searches for the end.
const GALLOP: u32 = 4;

/// The first index in `lo..hi` where `before` is false, for a `before` that is true on a prefix.
pub(super) fn lower_bound(mut lo: u32, mut hi: u32, mut before: impl FnMut(u32) -> bool) -> u32 {
    while lo < hi {
        let mid = lo + (hi - lo) / 2;
        if before(mid) {
            lo = mid + 1;
        } else {
            hi = mid;
        }
    }
    lo
}

/// `text`, folded, in `out`. `None` when `out` is shorter than the text.
fn fold_into<'o>(text: &[u8], out: &'o mut [u8]) -> Option<&'o [u8]> {
    let out = out.get_mut(..text.len())?;
    for (to, from) in out.iter_mut().zip(text) {
        *to = FOLD[usize::from(*from)];
    }
    Some(out)
}

/// `prefix`, a dot when `prefix` is not empty, and `name`, in `out`. `None` when the text is
/// longer than `out`.
fn join_into<'o>(prefix: &str, name: &str, out: &'o mut [u8]) -> Option<&'o [u8]> {
    let dot = usize::from(!prefix.is_empty());
    let out = out.get_mut(..prefix.len() + dot + name.len())?;
    let (head, tail) = out.split_at_mut(prefix.len());
    head.copy_from_slice(prefix.as_bytes());
    let (dot_byte, tail) = tail.split_at_mut(dot);
    dot_byte.fill(b'.');
    tail.copy_from_slice(name.as_bytes());
    Some(out)
}

/// `prefix`, a dot when `prefix` is not empty, and `name`, folded, in `out`. `None` when the
/// text is longer than `out`.
fn fold_joined<'o>(prefix: &str, name: &str, out: &'o mut [u8]) -> Option<&'o [u8]> {
    let dot = usize::from(!prefix.is_empty());
    let len = prefix.len() + dot + name.len();
    let out = out.get_mut(..len)?;
    let (head, tail) = out.split_at_mut(prefix.len());
    for (to, from) in head.iter_mut().zip(prefix.bytes()) {
        *to = from.to_ascii_lowercase();
    }
    let (dot_byte, tail) = tail.split_at_mut(dot);
    dot_byte.fill(b'.');
    for (to, from) in tail.iter_mut().zip(name.bytes()) {
        *to = from.to_ascii_lowercase();
    }
    Some(out)
}

/// The order of `stored`, folded, against `key`, which is folded already, when the first `from`
/// bytes of both are equal, and the count of bytes that they share.
fn cmp_folded_from(stored: &[u8], key: &[u8], from: usize) -> (Ordering, usize) {
    let mut at = from;
    while at < stored.len() && at < key.len() {
        let byte = FOLD[usize::from(stored[at])];
        if byte != key[at] {
            let order = if byte < key[at] {
                Ordering::Less
            } else {
                Ordering::Greater
            };
            return (order, at);
        }
        at += 1;
    }
    (stored.len().cmp(&key.len()), at)
}

/// A `Copy` range of surface entries or of member rows. Iterate it for the member ids.
#[derive(Debug, Clone, Copy)]
pub struct MemberRange<'c> {
    /// The member of each surface entry, or `None` when the range is of member rows.
    entries: Option<Planes<'c>>,
    start: u32,
    end: u32,
}

impl<'c> MemberRange<'c> {
    fn surface(entries: Planes<'c>, start: u32, end: u32) -> Self {
        assert!(start <= end);
        Self {
            entries: Some(entries),
            start,
            end,
        }
    }

    fn rows(start: u32, end: u32) -> Self {
        assert!(start <= end);
        Self {
            entries: None,
            start,
            end,
        }
    }

    pub fn len(&self) -> u32 {
        self.end - self.start
    }

    pub fn is_empty(&self) -> bool {
        self.start == self.end
    }

    /// The member at `position` in the range.
    pub fn get(&self, position: u32) -> Option<BuiltinMemberId> {
        if position >= self.len() {
            return None;
        }
        let at = self.start + position;
        Some(match self.entries {
            Some(entries) => BuiltinMemberId::from_index(entries.at(at)),
            None => BuiltinMemberId::from_index(at),
        })
    }
}

impl<'c> IntoIterator for MemberRange<'c> {
    type Item = BuiltinMemberId;
    type IntoIter = MemberIds<'c>;

    fn into_iter(self) -> MemberIds<'c> {
        MemberIds {
            range: self,
            next: 0,
        }
    }
}

/// The member ids of a [`MemberRange`].
#[derive(Debug, Clone)]
pub struct MemberIds<'c> {
    range: MemberRange<'c>,
    next: u32,
}

impl Iterator for MemberIds<'_> {
    type Item = BuiltinMemberId;

    fn next(&mut self) -> Option<BuiltinMemberId> {
        let id = self.range.get(self.next)?;
        self.next += 1;
        Some(id)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let left = (self.range.len() - self.next) as usize;
        (left, Some(left))
    }
}

impl ExactSizeIterator for MemberIds<'_> {}

/// One type of the catalog.
#[derive(Debug, Clone, Copy)]
pub struct TypeView<'c> {
    cat: &'c Catalog<'c>,
    index: u32,
}

impl<'c> TypeView<'c> {
    pub fn id(&self) -> BuiltinTypeId {
        BuiltinTypeId::from_index(self.index)
    }

    /// The qualified name, as documented. The string with the id of the type is its name.
    pub fn name(&self) -> &'c str {
        self.cat.str_at(self.index)
    }

    pub fn kind(&self) -> ClassKind {
        match self.flags() & type_flags::KIND_MASK {
            0 => ClassKind::Class,
            1 => ClassKind::Interface,
            _ => ClassKind::Enum,
        }
    }

    pub fn is_abstract(&self) -> bool {
        self.flag(type_flags::ABSTRACT)
    }

    pub fn is_final(&self) -> bool {
        self.flag(type_flags::FINAL)
    }

    pub fn is_flags_enum(&self) -> bool {
        self.flag(type_flags::FLAGS_ENUM)
    }

    pub fn is_generic(&self) -> bool {
        self.flag(type_flags::GENERIC)
    }

    pub fn is_documented(&self) -> bool {
        self.flag(type_flags::DOCUMENTED)
    }

    pub fn is_reflected(&self) -> bool {
        self.flag(type_flags::REFLECTED)
    }

    /// A class, not abstract, with a public constructor.
    pub fn can_new(&self) -> bool {
        self.flag(type_flags::CAN_NEW)
    }

    /// True when the catalog holds every member that the type has at run time. A type that is
    /// not complete gives no finding for a member that is missing.
    pub fn is_complete(&self) -> bool {
        self.flag(type_flags::COMPLETE)
    }

    pub fn page_form(&self) -> PageForm {
        let bits = (self.flags() >> type_flags::PAGE_SHIFT) & type_flags::PAGE_MASK;
        PageForm::from_bits(bits).unwrap_or(PageForm::Plain)
    }

    /// The page is in the ABL Reference, else in the API reference. The pages of the ABL
    /// Reference have a suffix, and the pages of the API reference have none.
    pub fn in_abl_reference(&self) -> bool {
        self.page_form() != PageForm::Plain
    }

    /// The parent class, or none for `Progress.Lang.Object` and an interface.
    pub fn parent(&self) -> Option<BuiltinTypeId> {
        let parent = le16(self.cat.hot.type_parent[self.index as usize]);
        (parent != NONE_ID).then(|| BuiltinTypeId::from_index(parent))
    }

    /// The interfaces that the type implements, or extends when it is an interface.
    pub fn interfaces(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId> + use<'c> {
        self.type_list(Column::TypeIfaceStart, Column::Iface)
    }

    /// The direct subtypes, for the type hierarchy.
    pub fn subtypes(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId> + use<'c> {
        self.type_list(Column::TypeSubtypeStart, Column::Subtype)
    }

    /// Every supertype, transitive, in the order of the ids.
    pub fn ancestors(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId> + use<'c> {
        self.type_list(Column::TypeAncestorStart, Column::Ancestor)
    }

    /// True for the type itself and for every supertype of it: a binary search of the list.
    pub fn is_subtype_of(&self, other: BuiltinTypeId) -> bool {
        if other == self.id() {
            return true;
        }
        let span = self.cat.hot.type_ancestor_start.range(self.index);
        let key = other.index();
        let ancestors = self.cat.hot.ancestor;
        let at = lower_bound(span.start, span.end, |i| le16(ancestors[i as usize]) < key);
        at < span.end && le16(ancestors[at as usize]) == key
    }

    /// The names of the type parameters of a generic type (`K`, `V`).
    pub fn type_params(&self) -> impl ExactSizeIterator<Item = &'c str> + use<'c> {
        let cat = self.cat;
        cat.range16(Column::TypeTparamStart, self.index)
            .map(move |i| cat.str_at(cat.at16(Column::Tparam, i)))
    }

    /// Every row that the type declares: its constructors, its enum values, its other members
    /// and its implicit members, in this order. Each part is in the order of the name ids.
    pub fn own_members(&self) -> MemberRange<'c> {
        let span = self.cat.hot.type_member_start.range(self.index);
        MemberRange::rows(span.start, span.end)
    }

    /// The enum values of an enum with their numbers, in the order of the rows.
    pub fn enum_values(&self) -> impl ExactSizeIterator<Item = (BuiltinMemberId, i64)> + use<'c> {
        let cat = self.cat;
        let first = cat.hot.type_member_start.at(self.index)
            + u32::from(cat.hot.type_ctor_count[self.index as usize]);
        let values = cat.range16(Column::TypeEnumStart, self.index);
        values.clone().map(move |i| {
            (
                BuiltinMemberId::from_index(first + (i - values.start)),
                cat.at_i64(Column::EnumValue, i),
            )
        })
    }

    /// The name of the page of the type in the documentation, written into `out`.
    pub fn write_page(&self, out: &mut String) {
        out.push_str(self.name());
        if self.is_generic() {
            out.push_str("lt");
            for param in self.type_params() {
                out.push_str(param);
            }
            out.push_str("gt");
        }
        out.push_str(self.page_form().suffix());
        out.push_str(".html");
    }

    fn flags(&self) -> u32 {
        le16(self.cat.hot.type_flags[self.index as usize])
    }

    fn flag(&self, bit: u32) -> bool {
        self.flags() & bit != 0
    }

    fn type_list(
        &self,
        starts: Column,
        entries: Column,
    ) -> impl ExactSizeIterator<Item = BuiltinTypeId> + use<'c> {
        let cat = self.cat;
        cat.range16(starts, self.index)
            .map(move |i| BuiltinTypeId::from_index(cat.at16(entries, i)))
    }
}

/// One member row.
#[derive(Debug, Clone, Copy)]
pub struct MemberView<'c> {
    pub(super) cat: &'c Catalog<'c>,
    pub(super) index: u32,
}

impl<'c> MemberView<'c> {
    pub fn id(&self) -> BuiltinMemberId {
        BuiltinMemberId::from_index(self.index)
    }

    pub fn name(&self) -> &'c str {
        self.cat.name_text(self.name_id())
    }

    pub fn name_id(&self) -> BuiltinNameId {
        BuiltinNameId::from_index(le16(self.cat.hot.member_name[self.index as usize]))
    }

    /// The type that declares the member.
    pub fn owner(&self) -> BuiltinTypeId {
        BuiltinTypeId::from_index(le16(self.cat.hot.member_owner[self.index as usize]))
    }

    pub fn kind(&self) -> BuiltinMemberKind {
        BuiltinMemberKind::from_bits(self.flags() & member_flags::KIND_MASK)
            .unwrap_or(BuiltinMemberKind::Method)
    }

    /// `Public` or `Protected`: the catalog holds no other member.
    pub fn access(&self) -> AccessModifier {
        if self.flag(member_flags::PROTECTED) {
            AccessModifier::Protected
        } else {
            AccessModifier::Public
        }
    }

    pub fn is_static(&self) -> bool {
        self.flag(member_flags::STATIC)
    }

    pub fn is_abstract(&self) -> bool {
        self.flag(member_flags::ABSTRACT)
    }

    pub fn is_final(&self) -> bool {
        self.flag(member_flags::FINAL)
    }

    pub fn is_override(&self) -> bool {
        self.flag(member_flags::OVERRIDE)
    }

    /// The documentation lists the member and the runtime does not have it, or the type did not
    /// load: no check reads the row.
    pub fn is_docs_only(&self) -> bool {
        self.flag(member_flags::DOCS_ONLY)
    }

    /// One of the implicit methods of an enum or a flags enum: a row of a shared tail.
    pub fn is_implicit(&self) -> bool {
        self.flag(member_flags::IMPLICIT)
    }

    /// The type of a method, property or variable. `Void` for a constructor and an event.
    pub fn ty(&self) -> BuiltinType {
        let id = BuiltinTypeRef::from_index(le16(self.cat.hot.member_type[self.index as usize]));
        self.cat.type_ref(id)
    }

    /// The rows of the parameter list in the parameter columns, read with
    /// [`Catalog::param_mode`] and [`Catalog::param_type`]: no parameter is decoded.
    #[inline]
    pub(crate) fn param_rows(&self) -> Range<u32> {
        let list = le16(self.cat.hot.member_params[self.index as usize]);
        self.cat.hot.param_list_start.range(list)
    }

    /// The id of the type reference of the member: two rows with the same id have the same type.
    #[inline]
    pub(crate) fn type_ref_id(&self) -> BuiltinTypeRef {
        BuiltinTypeRef::from_index(le16(self.cat.hot.member_type[self.index as usize]))
    }

    pub fn params(&self) -> impl ExactSizeIterator<Item = BuiltinParam> + use<'c> {
        let cat = self.cat;
        let list = le16(cat.hot.member_params[self.index as usize]);
        cat.hot
            .param_list_start
            .range(list)
            .map(move |row| cat.param(row))
    }

    /// The access of the getter of a property, or none.
    pub fn getter(&self) -> Option<AccessModifier> {
        self.accessor(member_flags::GETTER_SHIFT)
    }

    /// The access of the setter of a property, or none.
    pub fn setter(&self) -> Option<AccessModifier> {
        self.accessor(member_flags::SETTER_SHIFT)
    }

    pub(super) fn flags(&self) -> u32 {
        le16(self.cat.hot.member_flags[self.index as usize])
    }

    fn flag(&self, bit: u32) -> bool {
        self.flags() & bit != 0
    }

    fn accessor(&self, shift: u32) -> Option<AccessModifier> {
        match (self.flags() >> shift) & member_flags::ACCESS_MASK {
            1 => Some(AccessModifier::Public),
            2 => Some(AccessModifier::Protected),
            _ => None,
        }
    }
}
