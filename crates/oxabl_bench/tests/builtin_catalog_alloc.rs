//! The reads of the shipped built-in catalog allocate nothing
//! (`docs/design/builtin-data-layout.md`, "Targets" and "Cost"). The blob is static data that the
//! reader reads in place: a lookup, a walk of a surface or of the supertypes, and the decode with
//! every check make no allocation. Only `write_signature` and `write_page` write text, into a
//! buffer of the caller, and make none when the buffer is large enough.
//!
//! The counters are global, so the measurements run in one test, one after the other.

use oxabl_bench::alloc::{Counting, measure};
use oxabl_semantic::builtin::{BuiltinType, Catalog, Tail, shipped_bytes};

#[global_allocator]
static ALLOCATOR: Counting = Counting;

#[test]
fn reads_of_the_shipped_catalog_allocate_nothing() {
    // The first call decodes the blob and keeps the view: it is not a read.
    let catalog = Catalog::shipped();
    let list = catalog
        .type_named("OpenEdge.Core.Collections", "IList")
        .expect("a built-in type");
    let name = catalog.member_name("Add").expect("a member name");
    let mut text = String::with_capacity(4096);

    let (reads, usage) = measure(|| {
        let mut reads = 0u64;
        reads += lookups(catalog);
        reads += walks(catalog);
        reads += rows(catalog, list, &mut text);
        reads += u64::from(catalog.members_named(list, name).len());
        reads += u64::from(catalog.tail_named(Tail::Object, name).len());
        reads
    });
    assert!(reads > 10_000, "the reads did their work: {reads}");
    assert_eq!(usage.allocations, 0, "a read of the catalog allocated");
    assert_eq!(usage.bytes, 0);

    let (valid, usage) = measure(|| Catalog::decode(shipped_bytes()).is_some());
    assert!(valid);
    assert_eq!(usage.allocations, 0, "the decode allocated");

    // A read that makes an owned string is a read that allocates: the measure can fail.
    let (_, control) = measure(|| catalog.ty(list).name().to_string());
    assert!(control.allocations > 0, "the guard counts allocations");
}

/// A lookup by name of a type, of a member name and of the candidates of a name.
fn lookups(catalog: &Catalog<'_>) -> u64 {
    let mut reads = 0u64;
    for ty in catalog.types() {
        let name = catalog.ty(ty).name();
        let (prefix, simple) = name.rsplit_once('.').unwrap_or(("", name));
        reads += u64::from(catalog.type_named(prefix, simple) == Some(ty));
        for member in catalog.surface(ty) {
            let member_name = catalog.member(member).name_id();
            reads += u64::from(catalog.members_named(ty, member_name).len());
            reads += u64::from(
                catalog
                    .member_name(catalog.name_text(member_name))
                    .is_some(),
            );
        }
    }
    reads
}

/// The walks of the type graph: parents, interfaces, ancestors, subtypes and the subtype test.
fn walks(catalog: &Catalog<'_>) -> u64 {
    let object = catalog
        .type_named("Progress.Lang", "Object")
        .expect("the root");
    let mut reads = 0u64;
    for ty in catalog.types() {
        let view = catalog.ty(ty);
        reads += u64::from(view.parent().is_some());
        reads += view.interfaces().len() as u64;
        reads += view.ancestors().len() as u64;
        reads += view.subtypes().len() as u64;
        reads += view.type_params().len() as u64;
        reads += u64::from(view.is_subtype_of(object));
        reads += u64::from(view.can_new()) + u64::from(view.is_complete());
        reads += view.enum_values().len() as u64;
        reads += u64::from(catalog.constructors(ty).len());
    }
    reads
}

/// The rows of one type, their types and parameters, and the text of a signature and a page.
fn rows(
    catalog: &Catalog<'_>,
    ty: oxabl_semantic::builtin::BuiltinTypeId,
    text: &mut String,
) -> u64 {
    let mut reads = 0u64;
    for member in catalog.ty(ty).own_members() {
        let row = catalog.member(member);
        reads += u64::from(row.is_static()) + u64::from(row.is_docs_only());
        reads += u64::from(!matches!(row.ty(), BuiltinType::Void));
        for param in row.params() {
            reads += catalog.str(param.name).len() as u64;
            reads += u64::from(!matches!(param.ty, BuiltinType::Void));
        }
        text.clear();
        row.write_signature(text);
        reads += text.len() as u64;
    }
    text.clear();
    catalog.ty(ty).write_page(text);
    reads + text.len() as u64
}
