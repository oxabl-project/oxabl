//! No read allocates, and a damaged blob never makes the reader panic.

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

use oxabl_codegen::builtin_blob::write;
use oxabl_semantic::builtin::{Catalog, Tail};

use super::fixture;

/// Counts the allocations of the current thread while a measure runs. Other tests run on other
/// threads, so they do not count.
struct Counting;

thread_local! {
    static COUNTING: Cell<bool> = const { Cell::new(false) };
    static ALLOCATIONS: Cell<u64> = const { Cell::new(0) };
}

fn note() {
    COUNTING.with(|on| {
        if on.get() {
            ALLOCATIONS.with(|count| count.set(count.get() + 1));
        }
    });
}

// SAFETY: every call forwards to the system allocator with the arguments it got, so the
// contract of `GlobalAlloc` holds. `note` touches only a `const` thread local `Cell`, which
// does not allocate.
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        note();
        // SAFETY: the caller of `alloc` keeps the contract of `System::alloc`.
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, pointer: *mut u8, layout: Layout) {
        // SAFETY: the pointer and the layout are the ones of the matching `alloc`.
        unsafe { System.dealloc(pointer, layout) }
    }

    unsafe fn realloc(&self, pointer: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        note();
        // SAFETY: the arguments are the ones that the caller of `realloc` gave.
        unsafe { System.realloc(pointer, layout, size) }
    }
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// The allocations that `work` makes on this thread.
fn allocations(work: impl FnOnce()) -> u64 {
    ALLOCATIONS.with(|count| count.set(0));
    COUNTING.with(|on| on.set(true));
    work();
    COUNTING.with(|on| on.set(false));
    ALLOCATIONS.with(Cell::get)
}

/// Every read of the API, on every type and every row. Returns a number so that the work stays.
fn read_everything(catalog: &Catalog<'_>) -> u64 {
    let mut sink = 0u64;
    for id in catalog.types() {
        let ty = catalog.ty(id);
        sink += ty.name().len() as u64;
        sink += u64::from(ty.can_new()) + u64::from(ty.is_complete()) + u64::from(ty.is_generic());
        sink +=
            u64::from(ty.is_abstract()) + u64::from(ty.is_final()) + u64::from(ty.is_flags_enum());
        sink += u64::from(ty.is_documented()) + u64::from(ty.is_reflected());
        sink += u64::from(ty.in_abl_reference()) + ty.page_form().suffix().len() as u64;
        sink += ty.parent().map_or(0, |p| u64::from(p.index()));
        sink += ty.interfaces().map(|i| u64::from(i.index())).sum::<u64>();
        sink += ty.subtypes().map(|i| u64::from(i.index())).sum::<u64>();
        sink += ty.ancestors().map(|i| u64::from(i.index())).sum::<u64>();
        sink += ty.type_params().map(|p| p.len() as u64).sum::<u64>();
        sink += ty.enum_values().map(|(_, v)| v.unsigned_abs()).sum::<u64>();
        sink += u64::from(ty.is_subtype_of(id));
        sink += u64::from(catalog.type_named("Progress.Lang", "Object").is_some());
        sink += u64::from(catalog.type_named("", ty.name()).is_some());
        for row in ty
            .own_members()
            .into_iter()
            .chain(catalog.surface(id))
            .chain(catalog.constructors(id))
        {
            sink += read_member(catalog, row);
        }
    }
    for name in ["Area", "tostring", "GETENUM", "nosuchname"] {
        let Some(name_id) = catalog.member_name(name) else {
            continue;
        };
        sink += u64::from(name_id.index());
        for id in catalog.types() {
            sink += u64::from(catalog.members_named(id, name_id).len());
        }
        for tail in [Tail::Object, Tail::Enum, Tail::FlagsEnum] {
            sink += u64::from(catalog.tail_named(tail, name_id).len());
        }
    }
    sink
}

fn read_member(catalog: &Catalog<'_>, row: oxabl_semantic::builtin::BuiltinMemberId) -> u64 {
    let member = catalog.member(row);
    let mut sink = member.name().len() as u64 + u64::from(member.owner().index());
    sink += u64::from(member.is_static())
        + u64::from(member.is_abstract())
        + u64::from(member.is_final());
    sink += u64::from(member.is_override())
        + u64::from(member.is_docs_only())
        + u64::from(member.is_implicit());
    sink += u64::from(member.getter().is_some()) + u64::from(member.setter().is_some());
    sink += u64::from(member.access() == oxabl_semantic::builtin::AccessModifier::Protected);
    sink += u64::from(member.ty() == oxabl_semantic::builtin::BuiltinType::Void);
    for param in member.params() {
        sink += catalog.str(param.name).len() as u64 + u64::from(param.append);
        if let oxabl_semantic::builtin::BuiltinType::GenericInstance(id, _) = param.ty {
            sink += catalog.generic_args(id).count() as u64
                + u64::from(catalog.generic_base(id).index());
        }
    }
    sink
}

#[test]
fn no_read_of_the_catalog_allocates() {
    let bytes = write(&fixture::synthetic()).expect("valid");
    let catalog = Catalog::decode(&bytes).expect("valid");
    // A control: the counter sees an allocation, so a zero below means none happened.
    assert_eq!(allocations(|| drop(std::hint::black_box(vec![1u8]))), 1);
    let mut sink = 0;
    let count = allocations(|| sink = read_everything(&catalog));
    assert!(sink > 0, "the reads did work");
    assert_eq!(count, 0, "the reads allocated");
    let decode = allocations(|| assert!(std::hint::black_box(Catalog::decode(&bytes)).is_some()));
    assert_eq!(decode, 0, "decode allocated");
}

#[test]
fn the_write_calls_allocate_nothing_in_a_buffer_with_room() {
    let bytes = write(&fixture::synthetic()).expect("valid");
    let catalog = Catalog::decode(&bytes).expect("valid");
    let mut out = String::with_capacity(4096);
    let count = allocations(|| {
        for id in catalog.types() {
            catalog.ty(id).write_page(&mut out);
            out.clear();
            for row in catalog.ty(id).own_members() {
                catalog.member(row).write_signature(&mut out);
                out.clear();
            }
        }
    });
    assert_eq!(
        count, 0,
        "the writes of text into a buffer with room allocated"
    );
}

#[test]
fn a_blob_with_one_byte_changed_never_panics_the_reader() {
    let bytes = write(&fixture::synthetic()).expect("valid");
    let mut decoded = 0;
    for at in 0..bytes.len() {
        for change in [0xFF, 0x00, 0x01, 0x80] {
            let mut damaged = bytes.clone();
            if damaged[at] == change {
                continue;
            }
            damaged[at] ^= change.max(1);
            if let Some(catalog) = Catalog::decode(&damaged) {
                decoded += 1;
                read_everything(&catalog);
            }
        }
    }
    // A flip in a padding byte, in a name, in a number or in a version still gives a blob.
    assert!(decoded > 0, "some damage is harmless");
}

#[test]
fn a_cut_blob_never_panics_the_reader() {
    let bytes = write(&fixture::synthetic()).expect("valid");
    for len in 0..bytes.len() {
        assert!(
            Catalog::decode(&bytes[..len]).is_none(),
            "a blob cut to {len} bytes"
        );
    }
}
