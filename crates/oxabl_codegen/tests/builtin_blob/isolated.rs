//! Cases that damage a blob in exactly one way. A check of `decode` that another check also
//! catches has no test of its own in `decode.rs`: here the damage keeps every other check true,
//! so only the check under test refuses the blob. Each case has a control that decodes.

use oxabl_codegen::builtin_blob::{
    CatalogModel, ExtentModel, Limits, ParamModel, TypeModel, TypeRefModel, WriteError, write,
    write_unchecked, write_with,
};
use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::format::{
    Column, ENTRY_BYTES, HEADER_BYTES, MAX_BLOB_BYTES, MAX_NAME_BYTES, MAX_TYPE_NAME_BYTES,
    member_flags, type_flags,
};
use oxabl_semantic::builtin::{BlobSource, BuiltinMemberKind, Catalog, ParamMode, PrimitiveTy};

use super::blob::{Blob, Field};
use super::fixture::{self, class_type, method, prim};

fn empty_blob() -> Blob {
    Blob(write(&CatalogModel::new((12, 8), BlobSource::Shipped)).expect("an empty model"))
}

fn synthetic_blob() -> Blob {
    Blob(write(&fixture::synthetic()).expect("valid"))
}

fn decodes(blob: &Blob) -> bool {
    Catalog::decode(&blob.0).is_some()
}

/// A control that decodes, then the damage, which must not.
fn only_refused(mut blob: Blob, damage: impl FnOnce(&mut Blob)) {
    assert!(decodes(&blob), "the control decodes");
    damage(&mut blob);
    assert!(!decodes(&blob), "the damaged blob is refused");
}

fn type_index(blob: &Blob, name: &str) -> usize {
    let catalog = Catalog::decode(&blob.0).expect("a blob that decodes");
    let (prefix, simple) = name.rsplit_once('.').unwrap_or(("", name));
    catalog
        .type_named(prefix, simple)
        .expect("the type")
        .index() as usize
}

fn list_of(blob: &Blob, starts: Column, ty: usize) -> std::ops::Range<usize> {
    blob.idx(starts, ty)..blob.idx(starts, ty + 1)
}

fn two_names_blob() -> Blob {
    let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
    let mut ty = class_type("T", None);
    ty.members = vec![
        method("a", prim(PrimitiveTy::Integer), vec![]),
        method("b", prim(PrimitiveTy::Integer), vec![]),
    ];
    model.types = vec![ty];
    Blob(write(&model).expect("valid"))
}

#[test]
fn a_blob_over_the_size_bound_is_refused() {
    let control = synthetic_blob();
    let mut padded = control.clone();
    padded.0.resize(padded.0.len() + 4, 0);
    assert!(decodes(&padded), "a few bytes after the last column");
    padded.0.resize(MAX_BLOB_BYTES + 1, 0);
    assert!(!decodes(&padded), "one byte over the bound");
    padded.0.truncate(MAX_BLOB_BYTES);
    assert!(decodes(&padded), "the bound itself");
}

#[test]
fn a_column_table_that_is_wrong_in_one_way_is_refused() {
    let id_at = |column: Column| HEADER_BYTES + column.index() * ENTRY_BYTES;
    only_refused(empty_blob(), |b| {
        // `MnamePool` has no entry, so the id twice leaves no other check to see it.
        let id = b.word(id_at(Column::StrPool));
        b.set_word(id_at(Column::MnamePool), id);
    });
    only_refused(empty_blob(), |b| {
        let at = b.field(Column::MnamePool, Field::Offset);
        b.set_field(Column::MnamePool, Field::Offset, at + 2);
    });
    only_refused(empty_blob(), |b| {
        b.set_field(Column::MnamePool, Field::Offset, 0)
    });
    only_refused(empty_blob(), |b| {
        // Two columns of two zero bytes each share them: their data are the same and fine.
        let at = b.field(Column::TypeIfaceStart, Field::Offset);
        b.set_field(Column::TypeMemberStart, Field::Offset, at);
    });
    only_refused(synthetic_blob(), |b| {
        // `Tails` is the last column. A length of 13 bytes holds 6 entries, and the bytes are
        // in the blob, so only the rule of the width sees it.
        b.0.resize(b.0.len() + 4, 0);
        b.set_field(Column::Tails, Field::Len, 13);
    });
}

#[test]
fn a_name_bucket_that_is_wrong_in_one_way_is_refused() {
    only_refused(empty_blob(), |b| {
        b.set_field(Column::MnameBucket, Field::Len, 12)
    });
    // Two names, `a` and `b`: `a` is in the bucket 58 and `b` in the bucket 87. Both in the
    // first bucket keeps the starts in order and at the count, and puts `b` in the wrong bucket.
    let mut control = two_names_blob();
    control.rebuild_buckets();
    assert!(decodes(&control), "the buckets that the writer makes");
    let mut wrong = two_names_blob();
    for bucket in 59..88 {
        wrong.set(Column::MnameBucket, bucket, 2);
    }
    assert!(!decodes(&wrong), "a name in the first bucket");
}

#[test]
fn member_names_out_of_order_or_equal_are_refused() {
    let write_names = |b: &mut Blob, first: u8, second: u8| {
        let (pool, _) = b.span(Column::MnamePool);
        b.0[pool] = first;
        b.0[pool + 1] = second;
        b.rebuild_buckets();
    };
    assert_eq!(two_names_blob().member_names(), ["a", "b"]);
    only_refused(two_names_blob(), |b| write_names(b, b'b', b'a'));
    only_refused(two_names_blob(), |b| write_names(b, b'a', b'a'));
    only_refused(two_names_blob(), |b| write_names(b, b'a', b'A'));
}

#[test]
fn ancestor_lists_that_are_wrong_in_one_way_are_refused() {
    let control = synthetic_blob();
    let last = control.entries(Column::TypeFlags) - 1;
    assert_eq!(
        type_index(&control, "Progress.Lang.Object"),
        last,
        "the last type"
    );
    only_refused(synthetic_blob(), |b| {
        b.push_to_last_list(Column::TypeAncestorStart, Column::Ancestor, last as u64);
    });
    only_refused(synthetic_blob(), |b| {
        // The type that has `Object` as an ancestor must then have `IShape` too: not closed.
        let shape = type_index(b, "Demo.IShape");
        b.push_to_last_list(Column::TypeAncestorStart, Column::Ancestor, shape as u64);
    });
    only_refused(synthetic_blob(), |b| {
        let sub = type_index(b, "Demo.Sub");
        let list = list_of(b, Column::TypeAncestorStart, sub);
        let (x, y) = (
            b.get(Column::Ancestor, list.start),
            b.get(Column::Ancestor, list.start + 1),
        );
        b.set(Column::Ancestor, list.start, y);
        b.set(Column::Ancestor, list.start + 1, x);
    });
}

/// An id that can replace `old` in the ancestors of `ty`: it keeps the list sorted, is not in
/// it, is not the type, and its own ancestors are in the list.
fn replacement(b: &Blob, ty: usize, old: usize) -> u64 {
    let list = list_of(b, Column::TypeAncestorStart, ty);
    let entries: Vec<usize> = list.clone().map(|i| b.idx(Column::Ancestor, i)).collect();
    let at = entries.iter().position(|&e| e == old).expect("the entry");
    let low = if at == 0 { 0 } else { entries[at - 1] + 1 };
    let high = entries
        .get(at + 1)
        .copied()
        .unwrap_or(b.entries(Column::TypeFlags));
    (low..high)
        .find(|&candidate| {
            let theirs = list_of(b, Column::TypeAncestorStart, candidate);
            let closed = theirs
                .map(|i| b.idx(Column::Ancestor, i))
                .all(|a| entries.contains(&a) && a != old);
            candidate != old && candidate != ty && !entries.contains(&candidate) && closed
        })
        .expect("a replacement") as u64
}

#[test]
fn an_ancestor_list_without_the_parent_or_an_interface_is_refused() {
    only_refused(synthetic_blob(), |b| {
        let (child, base) = (type_index(b, "Demo.Child"), type_index(b, "Demo.Base"));
        let list = list_of(b, Column::TypeAncestorStart, child);
        let at = list
            .clone()
            .find(|&i| b.idx(Column::Ancestor, i) == base)
            .expect("the parent");
        let other = replacement(b, child, base);
        b.set(Column::Ancestor, at, other);
    });
    only_refused(synthetic_blob(), |b| {
        let (imp, shape) = (type_index(b, "Demo.Impl"), type_index(b, "Demo.IShape"));
        let list = list_of(b, Column::TypeAncestorStart, imp);
        let at = list
            .clone()
            .find(|&i| b.idx(Column::Ancestor, i) == shape)
            .expect("the interface");
        let other = replacement(b, imp, shape);
        b.set(Column::Ancestor, at, other);
    });
}

#[test]
fn a_subtype_list_that_lacks_a_direct_subtype_is_refused() {
    only_refused(synthetic_blob(), |b| {
        let shape = type_index(b, "Demo.IShape");
        let (base, ghost) = (type_index(b, "Demo.Base"), type_index(b, "Demo.Ghost"));
        let list = list_of(b, Column::TypeSubtypeStart, shape);
        let at = list
            .clone()
            .find(|&i| b.idx(Column::Subtype, i) == base)
            .expect("a subtype");
        b.set(Column::Subtype, at, ghost as u64);
    });
}

#[test]
fn a_constructor_count_past_the_rows_is_refused() {
    only_refused(synthetic_blob(), |b| {
        let last = b.entries(Column::TypeFlags) - 1;
        b.set(Column::TypeCtorCount, last, 255);
    });
}

#[test]
fn type_flags_that_are_wrong_in_one_way_are_refused() {
    let change = |name: &'static str, edit: fn(u64) -> u64| {
        only_refused(synthetic_blob(), |b| {
            let at = type_index(b, name);
            let flags = b.get(Column::TypeFlags, at);
            b.set(Column::TypeFlags, at, edit(flags));
        });
    };
    change("Demo.Color", |f| f | 0b11);
    change("Demo.Ghost", |f| f | u64::from(type_flags::GENERIC));
    change("Demo.Pair", |f| f & !u64::from(type_flags::GENERIC));
}

#[test]
fn an_interface_with_a_parent_is_refused() {
    let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
    let mut interface = TypeModel::new("I", ClassKind::Interface);
    interface.parent = Some("C".to_string());
    model.types = vec![class_type("C", None), interface];
    let bytes = write_unchecked(&model, Limits::default()).expect("the writer takes it");
    assert!(Catalog::decode(&bytes).is_none());
    assert_eq!(write(&model), Err(WriteError::SelfCheck));
}

fn many_supertypes(count: usize) -> CatalogModel {
    let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
    let names: Vec<String> = (0..count).map(|i| format!("i{i:03}")).collect();
    model.types = names
        .iter()
        .map(|name| TypeModel::new(name, ClassKind::Interface))
        .collect();
    let mut ty = class_type("c", None);
    ty.interfaces = names;
    model.types.push(ty);
    model
}

#[test]
fn a_type_over_a_per_type_bound_of_the_reader_is_refused() {
    let wide = Limits {
        ancestors: 100,
        ..Limits::default()
    };
    let control = write_unchecked(&many_supertypes(64), wide).expect("64 interfaces");
    assert!(Catalog::decode(&control).is_some(), "64 is the most");
    let over = write_unchecked(&many_supertypes(65), wide).expect("the writer takes 65");
    assert!(Catalog::decode(&over).is_none(), "65 interfaces");
    // The writer decodes its own bytes: with a bound of its own over the reader's, it fails there.
    assert_eq!(
        write_with(&many_supertypes(65), wide),
        Err(WriteError::SelfCheck)
    );
    assert!(matches!(
        write(&many_supertypes(65)),
        Err(WriteError::TooMany { .. })
    ));

    let params = |count: usize| {
        let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
        let mut ty = class_type("g", None);
        ty.type_params = (0..count).map(|i| format!("P{i}")).collect();
        model.types = vec![ty];
        model
    };
    let wide = Limits {
        type_params: 300,
        ..Limits::default()
    };
    let control = write_unchecked(&params(255), wide).expect("255 parameters");
    assert!(Catalog::decode(&control).is_some(), "the most is accepted");
    let over = write_unchecked(&params(256), wide).expect("the writer takes 256");
    assert!(Catalog::decode(&over).is_none(), "256 parameters");

    // `type_named` folds its key into a buffer of `MAX_TYPE_NAME_BYTES`: a longer name names no
    // type.
    let named = |len: usize| {
        let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
        model.types = vec![class_type(&"n".repeat(len), None)];
        model
    };
    let wide = Limits {
        type_name_bytes: 300,
        ..Limits::default()
    };
    let control = write_unchecked(&named(MAX_TYPE_NAME_BYTES), wide).expect("the most bytes");
    let catalog = Catalog::decode(&control).expect("the most is accepted");
    assert!(
        catalog
            .type_named("", &"n".repeat(MAX_TYPE_NAME_BYTES))
            .is_some()
    );
    let over =
        write_unchecked(&named(MAX_TYPE_NAME_BYTES + 1), wide).expect("the writer takes one more");
    assert!(
        Catalog::decode(&over).is_none(),
        "a type name of one byte more"
    );
    assert_eq!(
        write_with(&named(MAX_TYPE_NAME_BYTES + 1), wide),
        Err(WriteError::SelfCheck),
        "the writer decodes its own bytes"
    );
    assert!(matches!(
        write(&named(MAX_TYPE_NAME_BYTES + 1)),
        Err(WriteError::Invalid(_))
    ));
    assert!(
        catalog
            .type_named("", &"n".repeat(MAX_TYPE_NAME_BYTES + 1))
            .is_none()
    );

    // `member_name` folds its key into a buffer of `MAX_NAME_BYTES`, like `type_named`.
    let member = |len: usize| {
        let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
        let mut ty = class_type("c", None);
        ty.members = vec![method(&"m".repeat(len), prim(PrimitiveTy::Integer), vec![])];
        model.types = vec![ty];
        model
    };
    let wide = Limits {
        name_bytes: 300,
        ..Limits::default()
    };
    let control = write_unchecked(&member(MAX_NAME_BYTES), wide).expect("the most bytes");
    let catalog = Catalog::decode(&control).expect("the most is accepted");
    assert!(catalog.member_name(&"m".repeat(MAX_NAME_BYTES)).is_some());
    assert!(
        catalog
            .member_name(&"m".repeat(MAX_NAME_BYTES + 1))
            .is_none()
    );
    let over = write_unchecked(&member(MAX_NAME_BYTES + 1), wide).expect("one more");
    assert!(
        Catalog::decode(&over).is_none(),
        "a member name of one byte more"
    );
    assert!(matches!(
        write(&member(MAX_NAME_BYTES + 1)),
        Err(WriteError::Invalid(_))
    ));
}

#[test]
fn rows_that_are_wrong_in_one_way_are_refused() {
    // A method row that reads as an enum value, among the other members.
    only_refused(synthetic_blob(), |b| {
        let base = type_index(b, "Demo.Base");
        let rows = list_of(b, Column::TypeMemberStart, base);
        let ctors = b.idx(Column::TypeCtorCount, base);
        let row = rows.start + ctors;
        let flags = b.get(Column::MemberFlags, row);
        assert_eq!(
            flags & u64::from(member_flags::KIND_MASK),
            u64::from(BuiltinMemberKind::Method.bits())
        );
        b.set(
            Column::MemberFlags,
            row,
            flags & !0b111 | u64::from(BuiltinMemberKind::EnumValue.bits()),
        );
    });
    // An implicit row, and then a row that is not: the enum tail is one row shorter, so the tail
    // sees nothing wrong.
    only_refused(synthetic_blob(), |b| {
        let root = type_index(b, "Progress.Lang.Enum");
        let rows = list_of(b, Column::TypeMemberStart, root);
        let last = rows.end - 1;
        let flags = b.get(Column::MemberFlags, last);
        b.set(
            Column::MemberFlags,
            last,
            flags & !u64::from(member_flags::IMPLICIT),
        );
        let end = b.get(Column::Tails, 3);
        b.set(Column::Tails, 3, end - 1);
    });
}

#[test]
fn the_rows_of_each_part_out_of_order_are_refused() {
    let adjacent = |b: &Blob, rows: std::ops::Range<usize>| {
        rows.clone()
            .zip(rows.skip(1))
            .find(|&(x, y)| b.get(Column::MemberName, x) != b.get(Column::MemberName, y))
            .expect("two rows with two names")
    };
    let parts = |b: &Blob, name: &str| {
        let ty = type_index(b, name);
        let rows = list_of(b, Column::TypeMemberStart, ty);
        let ctors = rows.start + b.idx(Column::TypeCtorCount, ty);
        let values = b.idx(Column::TypeEnumStart, ty + 1) - b.idx(Column::TypeEnumStart, ty);
        (
            rows.start..ctors,
            ctors..ctors + values,
            ctors + values..rows.end,
        )
    };
    only_refused(synthetic_blob(), |b| {
        let (x, y) = adjacent(b, parts(b, "Demo.Base").0);
        b.swap_rows(x, y);
    });
    only_refused(synthetic_blob(), |b| {
        let (x, y) = adjacent(b, parts(b, "Demo.Color").1);
        b.swap_rows(x, y);
    });
    only_refused(synthetic_blob(), |b| {
        let (x, y) = adjacent(b, parts(b, "Demo.Base").2);
        b.swap_rows(x, y);
    });
}

#[test]
fn an_enum_count_past_the_rows_of_its_type_is_refused() {
    // `Demo.Color` gives its three values to `Demo.NotLoaded`, a type with no row, and its rows
    // read as methods. The value count of the table is the same, and no row is an enum value
    // out of place: only the count of `Demo.NotLoaded` is wrong.
    only_refused(synthetic_blob(), |b| {
        let (color, empty) = (type_index(b, "Demo.Color"), type_index(b, "Demo.NotLoaded"));
        assert!(color < empty);
        let first = b.get(Column::TypeEnumStart, color);
        for at in color + 1..=empty {
            b.set(Column::TypeEnumStart, at, first);
        }
        for row in list_of(b, Column::TypeMemberStart, color) {
            let flags = b.get(Column::MemberFlags, row);
            b.set(
                Column::MemberFlags,
                row,
                flags & !0b111 | u64::from(BuiltinMemberKind::Method.bits()),
            );
        }
    });
}

#[test]
fn an_implicit_row_that_is_not_a_method_is_refused() {
    only_refused(synthetic_blob(), |b| {
        let root = type_index(b, "Progress.Lang.Enum");
        let row = b.idx(Column::TypeMemberStart, root);
        let flags = b.get(Column::MemberFlags, row);
        b.set(
            Column::MemberFlags,
            row,
            flags & !0b111 | u64::from(BuiltinMemberKind::Property.bits()),
        );
    });
}

#[test]
fn the_writer_stores_each_list_and_instance_once() {
    let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
    let mut generic = class_type("g", None);
    generic.type_params = vec!["T".to_string()];
    let instance = || TypeRefModel::GenericInstance {
        base: "g".to_string(),
        args: vec![prim(PrimitiveTy::Integer)],
        extent: ExtentModel::Scalar,
    };
    let param = || ParamModel::new("x", ParamMode::Input, prim(PrimitiveTy::Integer));
    generic.members = vec![
        method("a", instance(), vec![param()]),
        method("b", instance(), vec![param()]),
        method("c", TypeRefModel::Void, vec![]),
    ];
    model.types = vec![generic];
    let blob = Blob(write(&model).expect("valid"));
    assert_eq!(
        blob.entries(Column::ParamListStart) - 1,
        2,
        "the lists (x) and ()"
    );
    assert_eq!(blob.entries(Column::GenericStart) - 1, 1, "one instance");
    assert_eq!(
        blob.entries(Column::TypeRef),
        3,
        "the instance, INTEGER and VOID"
    );
    assert_eq!(
        blob.entries(Column::ParamName),
        1,
        "the rows of the list (x) once"
    );
}
