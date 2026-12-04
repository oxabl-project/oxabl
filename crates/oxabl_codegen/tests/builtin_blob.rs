//! Black-box tests of the catalog blob: the writer of `oxabl_codegen` and the reader and
//! validation of `oxabl_semantic::builtin`. Every blob that a test writes is read back through
//! `Catalog::decode`.

#[path = "builtin_blob/blob.rs"]
mod blob;
#[path = "builtin_blob/decode.rs"]
mod decode;
#[path = "builtin_blob/fixture.rs"]
mod fixture;
#[path = "builtin_blob/isolated.rs"]
mod isolated;
#[path = "builtin_blob/readback.rs"]
mod readback;
#[path = "builtin_blob/reads.rs"]
mod reads;
#[path = "builtin_blob/refusals.rs"]
mod refusals;
#[path = "builtin_blob/scan.rs"]
mod scan;

use oxabl_codegen::builtin_blob::write;
use oxabl_semantic::builtin::Catalog;

fn synthetic_bytes() -> Vec<u8> {
    write(&fixture::synthetic()).expect("the synthetic model is valid")
}

#[test]
fn the_synthetic_catalog_reads_back_equal() {
    let model = fixture::synthetic();
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("the writer makes a valid blob");
    readback::assert_same(&model, &catalog);
}

#[test]
fn members_named_equals_a_scan_of_the_synthetic_model() {
    let model = fixture::synthetic();
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let (several, hidden) = scan::assert_members_named_match(&model, &catalog);
    assert!(several >= 3, "the model has overloads");
    assert!(hidden >= 3, "the model has hidden members");
}

#[test]
fn members_named_equals_a_scan_of_a_seeded_model_of_1000_types() {
    let model = scan::random_model(1000, 0x5EED_1234_ABCD);
    let bytes = write(&model).expect("the seeded model is valid");
    let catalog = Catalog::decode(&bytes).expect("valid");
    assert_eq!(catalog.type_count(), 1000);
    let (several, hidden) = scan::assert_members_named_match(&model, &catalog);
    assert!(several >= 1000, "the model has overloads: {several}");
    assert!(hidden >= 200, "the model has hidden members: {hidden}");
}

fn find<'a>(catalog: &'a Catalog<'a>, qualified: &str) -> oxabl_semantic::builtin::BuiltinTypeId {
    let (prefix, name) = qualified.rsplit_once('.').unwrap_or(("", qualified));
    catalog
        .type_named(prefix, name)
        .unwrap_or_else(|| panic!("{qualified} is in the catalog"))
}

fn names_of<'a>(
    catalog: &'a Catalog<'a>,
    ids: impl Iterator<Item = oxabl_semantic::builtin::BuiltinTypeId>,
) -> Vec<String> {
    let mut names: Vec<String> = ids.map(|id| catalog.ty(id).name().to_string()).collect();
    names.sort();
    names
}

#[test]
fn the_types_know_their_supertypes_and_subtypes() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let sub = catalog.ty(find(&catalog, "Demo.Sub"));
    assert_eq!(
        names_of(&catalog, sub.ancestors()),
        [
            "Demo.Base",
            "Demo.IShape",
            "Demo.Open",
            "Progress.Lang.Object"
        ]
    );
    assert_eq!(
        sub.parent().map(|p| catalog.ty(p).name()),
        Some("Demo.Open")
    );
    let shape = find(&catalog, "Demo.IShape");
    assert!(sub.is_subtype_of(shape));
    assert!(sub.is_subtype_of(sub.id()), "a type is a subtype of itself");
    assert!(!catalog.ty(shape).is_subtype_of(sub.id()));
    assert_eq!(
        catalog.ty(shape).parent(),
        None,
        "an interface has no parent"
    );
    assert_eq!(
        names_of(&catalog, catalog.ty(shape).subtypes()),
        ["Demo.Base", "Demo.Impl"]
    );
    assert_eq!(
        names_of(
            &catalog,
            catalog.ty(find(&catalog, "Demo.Impl")).interfaces()
        ),
        ["Demo.IName", "Demo.IShape"]
    );
    let base = catalog.ty(find(&catalog, "Demo.Base"));
    assert_eq!(
        names_of(&catalog, base.subtypes()),
        ["Demo.Child", "Demo.Open"]
    );
    assert_eq!(names_of(&catalog, base.interfaces()), ["Demo.IShape"]);
    let object = catalog.ty(find(&catalog, "Progress.Lang.Object"));
    assert_eq!(object.parent(), None);
    assert_eq!(object.ancestors().len(), 0);
}

#[test]
fn can_new_and_complete_follow_their_rules() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let flags = |name: &str| {
        let ty = catalog.ty(find(&catalog, name));
        (ty.can_new(), ty.is_complete())
    };
    assert_eq!(flags("Demo.Base"), (true, true), "a public constructor");
    assert_eq!(flags("Demo.Child"), (false, true), "no constructor");
    assert_eq!(flags("Demo.Box"), (true, true));
    assert_eq!(flags("Demo.GenSub"), (false, false), "a generic supertype");
    assert_eq!(flags("Demo.IShape"), (false, true), "an interface");
    assert_eq!(flags("Demo.Color"), (false, true), "an enum");
    assert_eq!(flags("Progress.Lang.Enum"), (false, true), "abstract");
    assert_eq!(
        flags("Demo.Ghost"),
        (false, false),
        "not reflected, a row of the documentation"
    );
    assert_eq!(
        flags("Demo.Abstract"),
        (false, true),
        "abstract, with a public constructor"
    );
    assert_eq!(
        flags("Demo.Weird"),
        (false, true),
        "an enum with a public constructor"
    );
    assert_eq!(
        flags("Demo.NotLoaded"),
        (false, false),
        "not reflected, no row"
    );
    assert_eq!(
        flags("Demo.Annotated"),
        (false, false),
        "reflected, a row of the documentation"
    );
    assert_eq!(
        flags("Demo.Pair"),
        (false, true),
        "a generic type with a plain parent, no constructor"
    );
    assert_eq!(flags("Demo.Open"), (false, false), "lost a member");
    assert_eq!(
        flags("Demo.Sub"),
        (false, false),
        "a supertype lost a member"
    );
    assert!(catalog.ty(find(&catalog, "Progress.Lang.Object")).can_new());
}

#[test]
fn a_type_keeps_its_flags_page_and_parameters() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let page = |name: &str| {
        let mut out = String::new();
        catalog.ty(find(&catalog, name)).write_page(&mut out);
        out
    };
    assert_eq!(page("Demo.Box"), "Demo.BoxltTgt-class.html");
    assert_eq!(page("Demo.IShape"), "Demo.IShape-interface.html");
    assert_eq!(page("Demo.Color"), "Demo.Color-enumeration.html");
    assert_eq!(
        page("Demo.Permission"),
        "Demo.Permission-enumeration-class.html"
    );
    assert_eq!(
        page("Demo.Ghost"),
        "Demo.Ghost.html",
        "a plain page of the API reference"
    );
    let boxed = catalog.ty(find(&catalog, "Demo.Box"));
    assert!(boxed.is_generic());
    assert_eq!(boxed.type_params().collect::<Vec<_>>(), ["T"]);
    let color = catalog.ty(find(&catalog, "Demo.Color"));
    assert!(color.is_final() && color.in_abl_reference());
    assert!(
        catalog
            .ty(find(&catalog, "Demo.Permission"))
            .is_flags_enum()
    );
    assert!(!color.is_flags_enum());
    assert!(
        catalog
            .ty(find(&catalog, "Progress.Lang.Enum"))
            .is_abstract()
    );
    assert!(!catalog.ty(find(&catalog, "Demo.Ghost")).is_reflected());
}

#[test]
fn enum_values_keep_their_numbers_in_row_order() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let color = catalog.ty(find(&catalog, "Demo.Color"));
    let values: Vec<(String, i64)> = color
        .enum_values()
        .map(|(id, value)| (catalog.member(id).name().to_string(), value))
        .collect();
    // The rows are in the order of the folded names.
    assert_eq!(
        values,
        [
            ("Blue".to_string(), -3),
            ("Green".to_string(), 2),
            ("Red".to_string(), 1)
        ]
    );
    let permission = catalog.ty(find(&catalog, "Demo.Permission"));
    assert_eq!(
        permission.enum_values().map(|(_, v)| v).collect::<Vec<_>>(),
        [4, 1, 2]
    );
}

#[test]
fn signatures_are_written_as_abl() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let base = find(&catalog, "Demo.Base");
    let signature = |name: &str, nth: usize| {
        let id = catalog.member_name(name).expect("a name");
        let member = catalog
            .members_named(base, id)
            .into_iter()
            .nth(nth)
            .expect("a row");
        let mut out = String::new();
        catalog.member(member).write_signature(&mut out);
        out
    };
    assert_eq!(signature("fill", 0), "METHOD Fill(BUFFER b) AS VOID");
    assert_eq!(
        signature("fill", 1),
        "METHOD Fill(INPUT x AS INTEGER) AS VOID"
    );
    assert_eq!(
        signature("Load", 0),
        "METHOD Load(INPUT TABLE t BIND) AS VOID"
    );
    assert_eq!(signature("Fixed", 0), "METHOD Fixed() AS INTEGER EXTENT 3");
    assert_eq!(
        signature("Dynamic", 0),
        "METHOD Dynamic() AS CHARACTER EXTENT"
    );
    assert_eq!(signature("Sys", 0), "METHOD Sys() AS System.Über");
    assert_eq!(signature("Secret", 0), "METHOD PROTECTED Secret() AS VOID");
    assert_eq!(signature("Label", 0), "PROPERTY Label AS CHARACTER");
    assert_eq!(
        signature("Counter", 0),
        "VARIABLE STATIC Counter AS INTEGER"
    );
    assert_eq!(
        signature("Changed", 0),
        "EVENT Changed(INPUT sender AS Progress.Lang.Object)"
    );
    let boxed = find(&catalog, "Demo.Box");
    let texts = catalog.member_name("Texts").expect("a name");
    let row = catalog
        .members_named(boxed, texts)
        .into_iter()
        .next()
        .expect("a row");
    let mut out = String::new();
    catalog.member(row).write_signature(&mut out);
    assert_eq!(out, "METHOD Texts() AS Demo.Box<CHARACTER> EXTENT 2");
    let put = catalog.member_name("Put").expect("a name");
    let row = catalog
        .members_named(boxed, put)
        .into_iter()
        .next()
        .expect("a row");
    out.clear();
    catalog.member(row).write_signature(&mut out);
    assert_eq!(out, "METHOD Put(INPUT v AS T) AS VOID");
}

#[test]
fn members_keep_their_access_and_accessors() {
    use oxabl_semantic::builtin::{
        AccessModifier, BuiltinMemberKind, BuiltinParam, BuiltinShape, BuiltinType,
    };
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let base = find(&catalog, "Demo.Base");
    let one = |name: &str| {
        let id = catalog.member_name(name).expect("a name");
        catalog.member(
            catalog
                .members_named(base, id)
                .into_iter()
                .next()
                .expect("a row"),
        )
    };
    assert_eq!(one("Secret").access(), AccessModifier::Protected);
    assert_eq!(one("Area").access(), AccessModifier::Public);
    assert!(one("Area").is_override());
    let label = one("Label");
    assert_eq!(label.kind(), BuiltinMemberKind::Property);
    assert_eq!(label.getter(), Some(AccessModifier::Public));
    assert_eq!(label.setter(), Some(AccessModifier::Protected));
    assert_eq!(one("Secret").getter(), None);
    assert!(one("Counter").is_static());
    let buffer: BuiltinParam = one("Fill").params().next().expect("a parameter");
    assert_eq!(buffer.ty, BuiltinType::Shape(BuiltinShape::Buffer));
    assert_eq!(
        buffer.mode,
        oxabl_semantic::builtin::ParamMode::Input,
        "a BUFFER reads as Input"
    );
    let table: BuiltinParam = one("Load").params().next().expect("a parameter");
    assert!(table.bind && !table.append && !table.by_reference);
    assert_eq!(table.mode, oxabl_semantic::builtin::ParamMode::Input);
    let ctors = catalog.constructors(base);
    assert_eq!(ctors.len(), 2);
    let access: Vec<_> = ctors
        .into_iter()
        .map(|id| catalog.member(id).access())
        .collect();
    assert!(
        access.contains(&AccessModifier::Protected) && access.contains(&AccessModifier::Public)
    );
}

/// The rows of a name that a surface holds, with the parameter count of each and the owner.
fn shapes_of(catalog: &Catalog<'_>, ty: &str, name: &str) -> Vec<(String, usize, bool)> {
    let id = catalog.member_name(name).expect("a name");
    catalog
        .members_named(find(catalog, ty), id)
        .into_iter()
        .map(|row| {
            let view = catalog.member(row);
            (
                catalog.ty(view.owner()).name().to_string(),
                view.params().len(),
                view.is_static(),
            )
        })
        .collect()
}

#[test]
fn a_type_with_a_member_of_an_object_name_keeps_the_object_rows_that_it_does_not_override() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let object = || "Progress.Lang.Object".to_string();
    // A static `Equals(a, b)` is an overload of the instance `Equals(Object)`.
    assert_eq!(
        shapes_of(&catalog, "Demo.Namesake", "Equals"),
        [("Demo.Namesake".to_string(), 2, true), (object(), 1, false)]
    );
    assert_eq!(
        shapes_of(&catalog, "Demo.Namesake", "ToString"),
        [
            ("Demo.Namesake".to_string(), 1, false),
            (object(), 0, false)
        ]
    );
    // A name that the type does not give stays in the shared tail.
    assert!(shapes_of(&catalog, "Demo.Namesake", "Clone").is_empty());
    // A type that overrides the rows of the object has the override alone, and its parent's
    // overload is still there.
    assert_eq!(
        shapes_of(&catalog, "Demo.Override", "ToString"),
        [
            ("Demo.Override".to_string(), 0, false),
            ("Demo.Namesake".to_string(), 1, false)
        ]
    );
    assert_eq!(
        shapes_of(&catalog, "Demo.Override", "Equals"),
        [
            ("Demo.Override".to_string(), 1, false),
            ("Demo.Namesake".to_string(), 2, true)
        ]
    );
}

#[test]
fn a_surface_holds_the_nearest_member_and_the_shared_tails_stay_out() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let owners = |ty: &str, name: &str| {
        let id = catalog.member_name(name).expect("a name");
        let rows = catalog.members_named(find(&catalog, ty), id);
        rows.into_iter()
            .map(|row| catalog.ty(catalog.member(row).owner()).name().to_string())
            .collect::<Vec<_>>()
    };
    assert_eq!(
        owners("Demo.Child", "Area"),
        ["Demo.Child"],
        "an override hides the farther rows"
    );
    assert_eq!(
        owners("Demo.Base", "Area"),
        ["Demo.Base"],
        "the class hides its interface"
    );
    assert_eq!(
        owners("Demo.Impl", "Area"),
        ["Demo.IShape"],
        "an interface adds what the class lacks"
    );
    assert_eq!(
        owners("Demo.Child", "Fill"),
        ["Demo.Base", "Demo.Base"],
        "both overloads"
    );
    assert!(
        owners("Demo.Child", "ToString").is_empty(),
        "the object tail is not in a surface of a type with no member of the name"
    );
    for ty in catalog.types() {
        for row in catalog.surface(ty) {
            let view = catalog.member(row);
            assert!(!view.is_implicit());
        }
    }
    assert_eq!(
        catalog
            .surface(find(&catalog, "Progress.Lang.Object"))
            .len(),
        0
    );
}

#[test]
fn the_tails_hold_the_shared_rows() {
    use oxabl_semantic::builtin::Tail;
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let count = |tail, name: &str| {
        catalog
            .member_name(name)
            .map_or(0, |id| catalog.tail_named(tail, id).len())
    };
    assert_eq!(count(Tail::Object, "tostring"), 1);
    assert_eq!(count(Tail::Object, "Equals"), 1);
    assert_eq!(count(Tail::Object, "GetEnum"), 0);
    assert_eq!(count(Tail::Enum, "GetEnum"), 2);
    assert_eq!(count(Tail::Enum, "SetFlag"), 0);
    assert_eq!(count(Tail::FlagsEnum, "SetFlag"), 1);
    assert_eq!(count(Tail::FlagsEnum, "ToggleFlag"), 1);
    let all = |tail| catalog.tail(tail).into_iter().count();
    assert_eq!(
        (all(Tail::Object), all(Tail::Enum), all(Tail::FlagsEnum)),
        (3, 2, 3)
    );
    let id = catalog.member_name("GetEnum").expect("a name");
    let row = catalog
        .tail_named(Tail::Enum, id)
        .into_iter()
        .next()
        .expect("a row");
    let view = catalog.member(row);
    assert!(view.is_implicit() && view.is_static());
    assert_eq!(view.ty(), oxabl_semantic::builtin::BuiltinType::SelfType);
}

#[test]
fn a_member_row_is_found_by_its_index() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let count = catalog.member_count();
    for id in catalog.members() {
        assert_eq!(catalog.member_at(id.index()), Some(id));
    }
    assert_eq!(catalog.member_at(count - 1), catalog.members().last());
    assert_eq!(catalog.member_at(count), None, "past the last row");
    assert_eq!(catalog.member_at(u32::MAX), None);
}

#[test]
fn names_and_types_are_found_in_any_case() {
    let bytes = synthetic_bytes();
    let catalog = Catalog::decode(&bytes).expect("valid");
    let upper = catalog.member_name("GETCLASS");
    assert_eq!(upper, None, "a name that no row has");
    assert_eq!(
        catalog.member_name("TOSTRING"),
        catalog.member_name("toString")
    );
    assert!(catalog.member_name("tostring").is_some());
    let id = catalog.member_name("fIXED").expect("a name");
    assert_eq!(
        catalog.name_text(id),
        "Fixed",
        "the spelling of the documentation"
    );
    assert_eq!(
        catalog.type_named("progress.LANG", "OBJECT"),
        catalog.type_named("Progress.Lang", "Object")
    );
    assert!(catalog.type_named("Progress.Lang", "Object").is_some());
    assert_eq!(
        catalog.type_named("", "Progress.Lang.Object"),
        catalog.type_named("Progress.Lang", "Object")
    );
    let boxed = catalog.type_named("Demo", "Box");
    assert!(boxed.is_some());
    assert_eq!(
        catalog.type_named("Demo", "Box<INTEGER>"),
        boxed,
        "generic arguments are ignored"
    );
    assert_eq!(catalog.type_named("Demo", "Boxx"), None);
    assert_eq!(catalog.type_named("Demo", "Bo"), None);
    assert_eq!(catalog.type_named("Dem", "Box"), None);
    assert_eq!(catalog.type_named("", ""), None);
}

#[test]
fn the_bytes_do_not_depend_on_the_order_of_the_types() {
    let model = fixture::synthetic();
    let mut reversed = model.clone();
    reversed.types.reverse();
    assert_eq!(write(&model), write(&reversed));
}

#[test]
fn an_empty_catalog_is_valid() {
    let model = oxabl_codegen::builtin_blob::CatalogModel::new(
        (12, 8),
        oxabl_semantic::builtin::BlobSource::Shipped,
    );
    let bytes = write(&model).expect("an empty model");
    let catalog = Catalog::decode(&bytes).expect("valid");
    assert_eq!(catalog.type_count(), 0);
    assert_eq!(catalog.member_name("x"), None);
    assert_eq!(catalog.type_named("", "x"), None);
}
