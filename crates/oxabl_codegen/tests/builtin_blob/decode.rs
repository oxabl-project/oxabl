//! One case for each check of `Catalog::decode`: a written blob is damaged in one place and
//! the reader must refuse it. A control with no damage must decode, so that a refusal is the
//! effect of the damage.

use oxabl_codegen::builtin_blob::write;
use oxabl_semantic::builtin::format::{
    Column, ENTRY_BYTES, HEADER_BYTES, MAX_BLOB_BYTES, RefKind, member_flags, pack_ref, param_mode,
    type_flags,
};
use oxabl_semantic::builtin::{Catalog, Extent};

use super::blob::{Blob, Field};
use super::fixture;

type Damage = Box<dyn Fn(&mut Blob, &Ids)>;

/// Where things are in the synthetic blob.
pub struct Ids {
    types: std::collections::HashMap<String, usize>,
}

impl Ids {
    fn of(blob: &Blob) -> Ids {
        let catalog = Catalog::decode(&blob.0).expect("the control decodes");
        let types = catalog
            .types()
            .map(|id| (catalog.ty(id).name().to_string(), id.index() as usize))
            .collect();
        Ids { types }
    }

    fn ty(&self, name: &str) -> usize {
        self.types[name]
    }
}

fn synthetic_blob() -> Blob {
    Blob(write(&fixture::synthetic()).expect("the synthetic model is valid"))
}

/// The rows of a type: the first row and the end.
fn rows_of(blob: &Blob, ids: &Ids, name: &str) -> (usize, usize) {
    let ty = ids.ty(name);
    (
        blob.idx(Column::TypeMemberStart, ty),
        blob.idx(Column::TypeMemberStart, ty + 1),
    )
}

fn row_named(blob: &Blob, ids: &Ids, owner: &str, name: &str) -> usize {
    let catalog = Catalog::decode(&blob.0).expect("a blob that decodes");
    let (start, end) = rows_of(blob, ids, owner);
    (start..end)
        .find(|&row| {
            let id = catalog.members().nth(row).expect("a row");
            catalog.member(id).name().eq_ignore_ascii_case(name)
        })
        .unwrap_or_else(|| panic!("{owner} has a row {name}"))
}

fn raw_ref(kind: RefKind, extent: Extent, payload: u32) -> u64 {
    u64::from(pack_ref(kind, extent, payload).expect("a reference that packs"))
}

fn refuses(case: &str, damage: &dyn Fn(&mut Blob, &Ids)) {
    let control = synthetic_blob();
    let ids = Ids::of(&control);
    let mut blob = control.clone();
    damage(&mut blob, &ids);
    assert_ne!(blob.0, control.0, "{case}: the damage changes the blob");
    assert!(
        Catalog::decode(&blob.0).is_none(),
        "{case}: the damaged blob is refused"
    );
}

#[test]
fn the_control_blob_decodes() {
    let blob = synthetic_blob();
    assert!(Catalog::decode(&blob.0).is_some());
}

#[test]
fn a_blob_with_a_damaged_header_or_column_table_is_refused() {
    let first = Column::TypeName;
    let cases: Vec<(&str, Damage)> = vec![
        ("magic", Box::new(|b, _| b.0[0] ^= 1)),
        ("format version", Box::new(|b, _| b.set_word(8, 2))),
        ("source", Box::new(|b, _| b.set_word(16, 9))),
        ("name hash id", Box::new(|b, _| b.set_word(20, 2))),
        ("one column fewer", Box::new(|b, _| b.set_word(24, 36))),
        ("one column more", Box::new(|b, _| b.set_word(24, 38))),
        (
            "unknown column id",
            Box::new(|b, _| b.set_word(HEADER_BYTES + 5 * ENTRY_BYTES, 99)),
        ),
        (
            "column id twice",
            Box::new(|b, _| {
                let id = b.word(HEADER_BYTES + 2 * ENTRY_BYTES);
                b.set_word(HEADER_BYTES + 3 * ENTRY_BYTES, id);
            }),
        ),
        (
            "offset not a multiple of 4",
            Box::new(move |b, _| {
                let at = b.field(first, Field::Offset);
                b.set_field(first, Field::Offset, at + 2);
            }),
        ),
        (
            "offset in the header",
            Box::new(move |b, _| b.set_field(first, Field::Offset, 0)),
        ),
        (
            "column leaves the blob",
            Box::new(move |b, _| {
                let len = u32::try_from(b.0.len()).expect("a length");
                b.set_field(first, Field::Len, len);
            }),
        ),
        (
            "offset that wraps",
            Box::new(move |b, _| b.set_field(first, Field::Offset, 0xFFFF_FFFC)),
        ),
        (
            "two columns overlap",
            Box::new(|b, _| {
                let at = b.field(Column::TypeName, Field::Offset);
                b.set_field(Column::TypeFlags, Field::Offset, at);
            }),
        ),
        (
            "length not a multiple of the width",
            Box::new(|b, _| {
                let len = b.field(Column::TypeFlags, Field::Len);
                b.set_field(Column::TypeFlags, Field::Len, len - 1);
            }),
        ),
        (
            "length not the count of its kind",
            Box::new(|b, _| {
                let len = b.field(Column::MemberFlags, Field::Len);
                b.set_field(Column::MemberFlags, Field::Len, len - 2);
            }),
        ),
        (
            "length of the tails",
            Box::new(|b, _| {
                let len = b.field(Column::Tails, Field::Len);
                b.set_field(Column::Tails, Field::Len, len - 2);
            }),
        ),
        (
            "slots not a power of two",
            Box::new(|b, _| {
                let len = b.field(Column::MnameHash, Field::Len);
                b.set_field(Column::MnameHash, Field::Len, len - 6);
            }),
        ),
        (
            "no free slot",
            Box::new(|b, _| {
                let names = b.entries(Column::MnameStart) - 1;
                let slots = b.entries(Column::MnameHash);
                assert!(
                    slots / 2 <= names * 2,
                    "the fixture table has about twice the names"
                );
                let mut small = 1;
                while small * 2 <= names {
                    small *= 2;
                }
                b.set_field(
                    Column::MnameHash,
                    Field::Len,
                    u32::try_from(small * 2).expect("a length"),
                );
            }),
        ),
    ];
    for (case, damage) in cases {
        refuses(case, &*damage);
    }
    assert!(Catalog::decode(&[]).is_none(), "no bytes");
    let blob = synthetic_blob();
    assert!(
        Catalog::decode(&blob.0[..HEADER_BYTES + 10]).is_none(),
        "a cut header"
    );
    assert!(
        Catalog::decode(&blob.0[..blob.0.len() - 4]).is_none(),
        "a cut blob"
    );
    assert!(
        Catalog::decode(&vec![0; MAX_BLOB_BYTES + 1]).is_none(),
        "a blob over the bound"
    );
}

#[test]
fn a_start_column_that_is_wrong_is_refused() {
    let starts = [
        Column::TypeIfaceStart,
        Column::TypeMemberStart,
        Column::TypeEnumStart,
        Column::TypeSurfaceStart,
        Column::TypeTparamStart,
        Column::TypeAncestorStart,
        Column::TypeSubtypeStart,
        Column::ParamListStart,
        Column::GenericStart,
        Column::MnameStart,
        Column::StrStart,
    ];
    for column in starts {
        refuses(&format!("{column:?} does not start at 0"), &|b, _| {
            let first = b.get(column, 1);
            b.set(column, 0, first.max(1));
        });
        refuses(
            &format!("{column:?} does not end at its target"),
            &|b, _| {
                let last = b.entries(column) - 1;
                let end = b.get(column, last);
                b.set(column, last, end + 1);
            },
        );
        refuses(&format!("{column:?} falls"), &|b, _| {
            let after = b.get(column, 2);
            b.set(column, 1, after + 1);
        });
    }
}

#[test]
fn an_id_out_of_range_is_refused() {
    let id_columns = [
        Column::TypeName,
        Column::TypeParent,
        Column::Iface,
        Column::Tparam,
        Column::Ancestor,
        Column::Subtype,
        Column::MemberName,
        Column::MemberOwner,
        Column::MemberType,
        Column::MemberParams,
        Column::ParamName,
        Column::ParamType,
        Column::GenericBase,
        Column::GenericArg,
        Column::SurfaceName,
        Column::SurfaceMember,
    ];
    for column in id_columns {
        refuses(&format!("{column:?} past its count"), &|b, _| {
            b.set(column, 0, 0xFFFE)
        });
    }
    refuses("none where no column allows it", &|b, _| {
        b.set(Column::MemberOwner, 0, 0xFFFF)
    });
}

#[test]
fn a_string_pool_that_is_not_text_is_refused() {
    refuses("a byte that is not UTF-8 in the strings", &|b, _| {
        let (offset, _) = b.span(Column::StrPool);
        b.0[offset] = 0xFF;
    });
    refuses("a byte that is not UTF-8 in the names", &|b, _| {
        let (offset, _) = b.span(Column::MnamePool);
        b.0[offset] = 0xFF;
    });
    refuses("a string that starts inside a character", &|b, _| {
        // `System.Über` has a two byte character after seven bytes.
        let (offset, len) = b.span(Column::StrPool);
        let pool = &b.0[offset..offset + len];
        let at = pool
            .windows(4)
            .position(|w| w == "Über".as_bytes()[..4].to_vec())
            .expect("the string");
        let first = (0..b.entries(Column::StrStart))
            .find(|&i| b.idx(Column::StrStart, i) == at - 7)
            .expect("a string that starts there");
        b.set(Column::StrStart, first + 1, (at + 1) as u64);
    });
}

#[test]
fn member_names_and_the_hash_table_that_are_wrong_are_refused() {
    refuses("member names out of order", &|b, _| {
        let (offset, _) = b.span(Column::MnamePool);
        let second = b.idx(Column::MnameStart, 1);
        b.0[offset + second] = b' ';
    });
    refuses("two equal member names", &|b, _| {
        // Make the second name start like the first and be as long: copy the bytes.
        let (offset, _) = b.span(Column::MnamePool);
        let (a0, a1) = (b.idx(Column::MnameStart, 0), b.idx(Column::MnameStart, 1));
        let a2 = b.idx(Column::MnameStart, 2);
        assert_eq!(a1 - a0, a2 - a1, "the first two names have one length");
        let first: Vec<u8> = b.0[offset + a0..offset + a1].to_vec();
        b.0[offset + a1..offset + a2].copy_from_slice(&first);
    });
    refuses("a used slot made free", &|b, _| {
        let used = (0..b.entries(Column::MnameHash))
            .find(|&i| b.get(Column::MnameHash, i) != 0)
            .expect("a slot");
        b.set(Column::MnameHash, used, 0);
    });
    refuses("a name twice in the table", &|b, _| {
        let used = (0..b.entries(Column::MnameHash))
            .find(|&i| b.get(Column::MnameHash, i) != 0)
            .expect("a slot");
        let free = (0..b.entries(Column::MnameHash))
            .rev()
            .find(|&i| b.get(Column::MnameHash, i) == 0)
            .expect("a free slot");
        let value = b.get(Column::MnameHash, used);
        b.set(Column::MnameHash, free, value);
    });
    refuses("a slot past the names", &|b, _| {
        let free = (0..b.entries(Column::MnameHash))
            .find(|&i| b.get(Column::MnameHash, i) == 0)
            .expect("a free slot");
        b.set(Column::MnameHash, free, 0xFFFE);
    });
    refuses("a name that its probe does not find", &|b, _| {
        let used: Vec<usize> = (0..b.entries(Column::MnameHash))
            .filter(|&i| b.get(Column::MnameHash, i) != 0)
            .collect();
        let (first, last) = (used[0], used[used.len() - 1]);
        let (x, y) = (
            b.get(Column::MnameHash, first),
            b.get(Column::MnameHash, last),
        );
        b.set(Column::MnameHash, first, y);
        b.set(Column::MnameHash, last, x);
    });
    refuses("types out of order", &|b, _| {
        let (x, y) = (b.get(Column::TypeName, 0), b.get(Column::TypeName, 1));
        b.set(Column::TypeName, 0, y);
        b.set(Column::TypeName, 1, x);
    });
}

fn first_ref_of(b: &Blob, kind: RefKind) -> usize {
    (0..b.entries(Column::TypeRef))
        .find(|&i| (b.get(Column::TypeRef, i) & 0xF) == u64::from(kind.bits()))
        .unwrap_or_else(|| panic!("a reference of the kind {kind:?}"))
}

#[test]
fn a_type_reference_that_is_wrong_is_refused() {
    let count = |b: &Blob, column: Column| b.entries(column) as u32;
    let cases: Vec<(&str, Damage)> = vec![
        (
            "an unknown kind",
            Box::new(|b, _| b.set(Column::TypeRef, 0, 0xF)),
        ),
        (
            "bit 31",
            Box::new(|b, _| {
                let v = b.get(Column::TypeRef, 0);
                b.set(Column::TypeRef, 0, v | 1 << 31);
            }),
        ),
        (
            "bit 30",
            Box::new(|b, _| {
                let v = b.get(Column::TypeRef, 0);
                b.set(Column::TypeRef, 0, v | 1 << 30);
            }),
        ),
        (
            "extent bits 3",
            Box::new(|b, _| b.set(Column::TypeRef, 0, 0b11 << 4 | 3)),
        ),
        (
            "a fixed extent with a scalar",
            Box::new(|b, _| {
                let at = first_ref_of(b, RefKind::Primitive);
                let v = b.get(Column::TypeRef, at);
                b.set(Column::TypeRef, at, v | 5 << 6);
            }),
        ),
        (
            "the fixed extent 0",
            Box::new(|b, _| b.set(Column::TypeRef, 0, 0b10 << 4 | 1)),
        ),
        (
            "an extent on void",
            Box::new(|b, _| b.set(Column::TypeRef, 0, 0b01 << 4)),
        ),
        (
            "void with a payload",
            Box::new(|b, _| b.set(Column::TypeRef, 0, 1 << 14)),
        ),
        (
            "a primitive past the list",
            Box::new(|b, _| {
                b.set(
                    Column::TypeRef,
                    0,
                    raw_ref(RefKind::Primitive, Extent::Scalar, 17),
                )
            }),
        ),
        (
            "a class past the types",
            Box::new(move |b, _| {
                let n = count(b, Column::TypeName);
                b.set(
                    Column::TypeRef,
                    0,
                    raw_ref(RefKind::Class, Extent::Scalar, n),
                );
            }),
        ),
        (
            "a type parameter at 255",
            Box::new(|b, _| {
                b.set(
                    Column::TypeRef,
                    0,
                    raw_ref(RefKind::TypeParam, Extent::Scalar, 255),
                )
            }),
        ),
        (
            "an instance past the instances",
            Box::new(move |b, _| {
                let n = (b.entries(Column::GenericStart) - 1) as u32;
                b.set(
                    Column::TypeRef,
                    0,
                    raw_ref(RefKind::GenericInstance, Extent::Scalar, n),
                );
            }),
        ),
        (
            "an external type past the strings",
            Box::new(move |b, _| {
                let n = (b.entries(Column::StrStart) - 1) as u32;
                b.set(
                    Column::TypeRef,
                    0,
                    raw_ref(RefKind::External, Extent::Scalar, n),
                );
            }),
        ),
        (
            "a shape past the five",
            Box::new(|b, _| {
                b.set(
                    Column::TypeRef,
                    0,
                    raw_ref(RefKind::Shape, Extent::Scalar, 5),
                )
            }),
        ),
        (
            "any with a payload",
            Box::new(|b, _| b.set(Column::TypeRef, 0, raw_ref(RefKind::Any, Extent::Scalar, 1))),
        ),
        (
            "an unknown type with a payload",
            Box::new(|b, _| {
                b.set(
                    Column::TypeRef,
                    0,
                    raw_ref(RefKind::Unknown, Extent::Scalar, 1),
                )
            }),
        ),
        (
            "an argument that is an instance",
            Box::new(|b, _| {
                let at = first_ref_of(b, RefKind::GenericInstance);
                b.set(Column::GenericArg, 0, at as u64);
            }),
        ),
    ];
    for (case, damage) in cases {
        refuses(case, &*damage);
    }
}

#[test]
fn a_parameter_or_instance_that_is_wrong_is_refused() {
    refuses("a mode with an unused bit", &|b, _| {
        let v = b.get(Column::ParamMode, 0);
        b.set(
            Column::ParamMode,
            0,
            v | u64::from(param_mode::UNUSED & 0xFF),
        );
    });
    refuses("no direction on a value", &|b, _| {
        let row = (0..b.entries(Column::ParamMode))
            .find(|&i| {
                let ty = b.idx(Column::ParamType, i);
                (b.get(Column::TypeRef, ty) & 0xF) == u64::from(RefKind::Primitive.bits())
            })
            .expect("a value parameter");
        b.set(Column::ParamMode, row, 3);
    });
    refuses("a direction on a buffer", &|b, _| {
        let row = (0..b.entries(Column::ParamMode))
            .find(|&i| b.get(Column::ParamMode, i) & 3 == 3)
            .expect("a buffer");
        b.set(Column::ParamMode, row, 0);
    });
    refuses("an instance of a type that is not generic", &|b, ids| {
        b.set(Column::GenericBase, 0, ids.ty("Demo.Child") as u64);
    });
    refuses("an instance with no argument", &|b, _| {
        b.set(Column::GenericStart, 1, 0)
    });
}

#[test]
fn a_type_with_wrong_flags_is_refused() {
    let flag_cases: [(&str, &str, u32, bool); 10] = [
        ("an unused bit", "Demo.Base", 1 << 14, true),
        ("kind 3", "Demo.Base", 3, true),
        (
            "a page form that no form has",
            "Demo.Base",
            6 << type_flags::PAGE_SHIFT,
            true,
        ),
        (
            "a flags enum that is not an enum",
            "Demo.Base",
            type_flags::FLAGS_ENUM,
            true,
        ),
        (
            "generic with no parameter",
            "Demo.Base",
            type_flags::GENERIC,
            true,
        ),
        (
            "a parameter and not generic",
            "Demo.Box",
            type_flags::GENERIC,
            false,
        ),
        (
            "complete and not reflected",
            "Demo.Ghost",
            type_flags::COMPLETE,
            true,
        ),
        (
            "complete with a generic supertype",
            "Demo.GenSub",
            type_flags::COMPLETE,
            true,
        ),
        (
            "can_new on an interface",
            "Demo.IShape",
            type_flags::CAN_NEW,
            true,
        ),
        (
            "can_new missing on a class with a public constructor",
            "Demo.Base",
            type_flags::CAN_NEW,
            false,
        ),
    ];
    for (case, ty, bits, set) in flag_cases {
        refuses(case, &|b, ids| {
            let at = ids.ty(ty);
            let flags = b.get(Column::TypeFlags, at);
            let flags = if set {
                flags | u64::from(bits)
            } else {
                flags & !u64::from(bits)
            };
            b.set(Column::TypeFlags, at, flags);
        });
    }
}

#[test]
fn supertypes_that_are_wrong_are_refused() {
    refuses("a parent that is the type", &|b, ids| {
        let at = ids.ty("Demo.Base");
        b.set(Column::TypeParent, at, at as u64);
    });
    refuses("a cycle of parents", &|b, ids| {
        b.set(
            Column::TypeParent,
            ids.ty("Demo.Base"),
            ids.ty("Demo.Child") as u64,
        );
    });
    refuses("an interface with a parent", &|b, ids| {
        b.set(
            Column::TypeParent,
            ids.ty("Demo.IShape"),
            ids.ty("Progress.Lang.Object") as u64,
        );
    });
    let impl_iface =
        |b: &Blob, ids: &Ids, nth: usize| b.idx(Column::TypeIfaceStart, ids.ty("Demo.Impl")) + nth;
    refuses("an interface that is the type", &|b, ids| {
        let at = impl_iface(b, ids, 0);
        b.set(Column::Iface, at, ids.ty("Demo.Impl") as u64);
    });
    refuses("an interface that is the parent", &|b, ids| {
        let at = impl_iface(b, ids, 0);
        b.set(Column::Iface, at, ids.ty("Progress.Lang.Object") as u64);
    });
    refuses("an interface twice", &|b, ids| {
        let (first, second) = (impl_iface(b, ids, 0), impl_iface(b, ids, 1));
        let value = b.get(Column::Iface, first);
        b.set(Column::Iface, second, value);
    });
}

#[test]
fn ancestors_and_subtypes_that_are_wrong_are_refused() {
    let list = |b: &Blob, ids: &Ids, name: &str, starts: Column| {
        let ty = ids.ty(name);
        b.idx(starts, ty)..b.idx(starts, ty + 1)
    };
    refuses("ancestors out of order", &|b, ids| {
        let r = list(b, ids, "Demo.Sub", Column::TypeAncestorStart);
        let (x, y) = (
            b.get(Column::Ancestor, r.start),
            b.get(Column::Ancestor, r.start + 1),
        );
        b.set(Column::Ancestor, r.start, y);
        b.set(Column::Ancestor, r.start + 1, x);
    });
    refuses("an ancestor that is the type", &|b, ids| {
        let r = list(b, ids, "Demo.Child", Column::TypeAncestorStart);
        b.set(Column::Ancestor, r.start, ids.ty("Demo.Child") as u64);
    });
    refuses("an ancestor list without the parent", &|b, ids| {
        b.set(
            Column::TypeParent,
            ids.ty("Demo.Child"),
            ids.ty("Demo.Open") as u64,
        );
    });
    refuses("an ancestor list without an interface", &|b, ids| {
        let at = b.idx(Column::TypeIfaceStart, ids.ty("Demo.Impl")) + 1;
        b.set(Column::Iface, at, ids.ty("Demo.IExtra") as u64);
    });
    refuses("an ancestor list that is not closed", &|b, ids| {
        let next = ids.ty("Demo.Child") + 1;
        let end = b.get(Column::TypeAncestorStart, next);
        b.set(Column::TypeAncestorStart, next, end - 1);
    });
    refuses("subtypes out of order", &|b, ids| {
        let r = list(b, ids, "Progress.Lang.Object", Column::TypeSubtypeStart);
        let (x, y) = (
            b.get(Column::Subtype, r.start),
            b.get(Column::Subtype, r.start + 1),
        );
        b.set(Column::Subtype, r.start, y);
        b.set(Column::Subtype, r.start + 1, x);
    });
    refuses("a subtype that is not one", &|b, ids| {
        let r = list(b, ids, "Demo.IShape", Column::TypeSubtypeStart);
        b.set(Column::Subtype, r.start, ids.ty("Demo.Box") as u64);
    });
    refuses("a missing pair", &|b, ids| {
        b.set(Column::TypeParent, ids.ty("Demo.Child"), 0xFFFF);
    });
}

#[test]
fn rows_that_are_wrong_are_refused() {
    refuses("a row of another owner", &|b, _| {
        b.set(Column::MemberOwner, 0, 1)
    });
    refuses("a constructor row that is a method", &|b, ids| {
        let (start, _) = rows_of(b, ids, "Demo.Base");
        let flags = b.get(Column::MemberFlags, start);
        b.set(Column::MemberFlags, start, flags & !0b111 | 1);
    });
    refuses("an enum row that is a method", &|b, ids| {
        let (start, _) = rows_of(b, ids, "Demo.Color");
        let flags = b.get(Column::MemberFlags, start);
        b.set(Column::MemberFlags, start, flags & !0b111 | 1);
    });
    refuses("a method row among the constructors", &|b, ids| {
        let at = ids.ty("Demo.Base");
        b.set(Column::TypeCtorCount, at, 3);
    });
    refuses("a constructor row after the constructors", &|b, ids| {
        let at = ids.ty("Demo.Base");
        b.set(Column::TypeCtorCount, at, 1);
    });
    refuses("an enum count past the rows", &|b, ids| {
        let next = ids.ty("Demo.Color") + 1;
        let end = b.get(Column::TypeEnumStart, next);
        b.set(Column::TypeEnumStart, next, end + 1);
    });
    refuses("rows out of order of a name", &|b, ids| {
        let (start, _) = rows_of(b, ids, "Demo.Base");
        let at = start + 3;
        let (x, y) = (
            b.get(Column::MemberName, at),
            b.get(Column::MemberName, at + 1),
        );
        assert_ne!(x, y);
        b.set(Column::MemberName, at, y);
        b.set(Column::MemberName, at + 1, x);
    });
    refuses("an implicit row in the middle", &|b, ids| {
        let row = row_named(b, ids, "Demo.Base", "Secret");
        let flags = b.get(Column::MemberFlags, row);
        b.set(
            Column::MemberFlags,
            row,
            flags | u64::from(member_flags::IMPLICIT),
        );
    });
    refuses("an implicit constructor", &|b, ids| {
        let (start, _) = rows_of(b, ids, "Demo.Base");
        let flags = b.get(Column::MemberFlags, start);
        b.set(
            Column::MemberFlags,
            start,
            flags | u64::from(member_flags::IMPLICIT),
        );
    });
}

#[test]
fn row_flags_that_are_wrong_are_refused() {
    refuses("an unused bit", &|b, _| {
        let flags = b.get(Column::MemberFlags, 0);
        b.set(
            Column::MemberFlags,
            0,
            flags | u64::from(member_flags::UNUSED & 0xFFFF),
        );
    });
    refuses("kind 7", &|b, _| {
        let flags = b.get(Column::MemberFlags, 0);
        b.set(Column::MemberFlags, 0, flags | 7);
    });
    refuses("a getter on a method", &|b, ids| {
        let row = row_named(b, ids, "Demo.Base", "Fixed");
        let flags = b.get(Column::MemberFlags, row);
        b.set(
            Column::MemberFlags,
            row,
            flags | 1 << member_flags::GETTER_SHIFT,
        );
    });
    refuses("a setter on a method", &|b, ids| {
        let row = row_named(b, ids, "Demo.Base", "Fixed");
        let flags = b.get(Column::MemberFlags, row);
        b.set(
            Column::MemberFlags,
            row,
            flags | 1 << member_flags::SETTER_SHIFT,
        );
    });
    refuses("an accessor of the kind 3", &|b, ids| {
        let row = row_named(b, ids, "Demo.Base", "Label");
        let flags = b.get(Column::MemberFlags, row);
        b.set(
            Column::MemberFlags,
            row,
            flags | 3 << member_flags::GETTER_SHIFT,
        );
    });
    refuses("an implicit row that is a property", &|b, ids| {
        let row = row_named(b, ids, "Progress.Lang.Object", "ToString");
        let flags = b.get(Column::MemberFlags, row);
        b.set(
            Column::MemberFlags,
            row,
            flags & !0b111 | 2 | u64::from(member_flags::IMPLICIT),
        );
    });
    refuses("a constructor with a type", &|b, ids| {
        let (start, _) = rows_of(b, ids, "Demo.Base");
        let typed = b.get(Column::MemberType, row_named(b, ids, "Demo.Base", "Fixed"));
        b.set(Column::MemberType, start, typed);
    });
    refuses("an event with a type", &|b, ids| {
        let typed = b.get(Column::MemberType, row_named(b, ids, "Demo.Base", "Fixed"));
        b.set(
            Column::MemberType,
            row_named(b, ids, "Demo.Base", "Changed"),
            typed,
        );
    });
}

#[test]
fn a_surface_or_a_tail_that_is_wrong_is_refused() {
    let surface_of = |b: &Blob, ids: &Ids, name: &str| {
        let ty = ids.ty(name);
        b.idx(Column::TypeSurfaceStart, ty)..b.idx(Column::TypeSurfaceStart, ty + 1)
    };
    refuses("an entry with the name of another member", &|b, ids| {
        let at = surface_of(b, ids, "Demo.Base").start;
        let name = b.get(Column::SurfaceName, at);
        b.set(Column::SurfaceName, at, name + 1);
    });
    refuses("a surface out of order", &|b, ids| {
        let at = surface_of(b, ids, "Demo.Base").start;
        for column in [Column::SurfaceName, Column::SurfaceMember] {
            let (x, y) = (b.get(column, at), b.get(column, at + 1));
            b.set(column, at, y);
            b.set(column, at + 1, x);
        }
    });
    refuses("a constructor in a surface", &|b, ids| {
        let ctor = rows_of(b, ids, "Demo.Base").0;
        let counter = row_named(b, ids, "Demo.Base", "Counter");
        let at = surface_of(b, ids, "Demo.Base")
            .find(|&e| b.idx(Column::SurfaceMember, e) == counter)
            .expect("an entry");
        b.set(Column::SurfaceMember, at, ctor as u64);
        let name = b.get(Column::MemberName, ctor);
        b.set(Column::SurfaceName, at, name);
    });
    refuses("an implicit row in a surface", &|b, ids| {
        let implicit = rows_of(b, ids, "Progress.Lang.Enum").0;
        let fixed = row_named(b, ids, "Demo.Base", "Fixed");
        let at = surface_of(b, ids, "Demo.Base")
            .find(|&e| b.idx(Column::SurfaceMember, e) == fixed)
            .expect("an entry");
        b.set(Column::SurfaceMember, at, implicit as u64);
        let name = b.get(Column::MemberName, implicit);
        b.set(Column::SurfaceName, at, name);
    });
    refuses("a tail that starts after it ends", &|b, _| {
        b.set(Column::Tails, 0, 5);
        b.set(Column::Tails, 1, 2);
    });
    refuses("a tail past the rows", &|b, _| {
        b.set(Column::Tails, 1, 0xFFFE)
    });
    refuses("a tail out of order", &|b, _| {
        let start = b.get(Column::Tails, 0);
        b.set(Column::Tails, 0, start - 1);
    });
    refuses("an object tail of implicit rows", &|b, _| {
        let (start, end) = (b.get(Column::Tails, 2), b.get(Column::Tails, 3));
        b.set(Column::Tails, 0, start);
        b.set(Column::Tails, 1, end);
    });
    refuses("an enum tail of rows that are not implicit", &|b, _| {
        let (start, end) = (b.get(Column::Tails, 0), b.get(Column::Tails, 1));
        b.set(Column::Tails, 2, start);
        b.set(Column::Tails, 3, end);
    });
}

#[test]
fn a_blob_with_more_than_64_ancestors_in_one_list_is_refused() {
    use oxabl_codegen::builtin_blob::TypeModel;
    use oxabl_semantic::ClassKind;
    let mut model = fixture::model(vec![]);
    let interfaces: Vec<String> = (0..64).map(|i| format!("i{i}")).collect();
    model.types = interfaces
        .iter()
        .map(|n| TypeModel::new(n, ClassKind::Interface))
        .collect();
    for name in ["c1", "c2"] {
        let mut ty = fixture::class_type(name, None);
        ty.interfaces = interfaces.clone();
        model.types.push(ty);
    }
    model.object_tail = None;
    model.enum_tail = None;
    model.flags_enum_tail = None;
    let control = Blob(write(&model).expect("64 interfaces are the most"));
    assert!(Catalog::decode(&control.0).is_some());
    let mut blob = control;
    let c2 = 64 + 1;
    let start = blob.get(Column::TypeAncestorStart, c2);
    blob.set(Column::TypeAncestorStart, c2, start + 1);
    assert!(Catalog::decode(&blob.0).is_none());
}
