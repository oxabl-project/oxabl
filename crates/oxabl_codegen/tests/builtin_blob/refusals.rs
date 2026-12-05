//! The writer refuses a model that the format cannot hold.

use oxabl_codegen::builtin_blob::{
    CatalogModel, ExtentModel, MemberModel, ParamModel, TypeModel, TypeRefModel, WriteError, write,
};
use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::{BlobSource, BuiltinMemberKind, Catalog, ParamMode, PrimitiveTy};

use super::fixture::{class_type, method, prim};

fn empty() -> CatalogModel {
    CatalogModel::new((12, 8), BlobSource::Shipped)
}

fn too_many(model: &CatalogModel) -> (&'static str, usize) {
    match write(model) {
        Err(WriteError::TooMany { what, count, .. }) => (what, count),
        other => panic!("expected TooMany, got {:?}", other.map(|bytes| bytes.len())),
    }
}

fn typed(name: &str) -> TypeModel {
    TypeModel::new(name, ClassKind::Class)
}

fn one_member(name: &str, ty: TypeRefModel) -> MemberModel {
    MemberModel::new(name, BuiltinMemberKind::Method, ty)
}

#[test]
fn more_than_65534_types_are_refused_and_65534_are_written() {
    let mut model = empty();
    model.types = (0..65_534).map(|i| typed(&format!("t{i}"))).collect();
    let bytes = write(&model).expect("the most that the format holds");
    assert_eq!(Catalog::decode(&bytes).expect("valid").type_count(), 65_534);
    model.types.push(typed("one-more"));
    assert_eq!(too_many(&model), ("types", 65_535));
}

#[test]
fn more_than_65534_member_rows_are_refused_and_65534_are_written() {
    let mut model = empty();
    let mut ty = typed("t");
    ty.members = (0..65_534)
        .map(|i| one_member(&format!("m{i}"), TypeRefModel::Void))
        .collect();
    model.types = vec![ty];
    let bytes = write(&model).expect("the most that the format holds");
    assert_eq!(
        Catalog::decode(&bytes).expect("valid").member_count(),
        65_534
    );
    model.types[0]
        .members
        .push(one_member("one-more", TypeRefModel::Void));
    assert_eq!(too_many(&model), ("member rows", 65_535));
}

#[test]
fn more_than_65534_strings_are_refused() {
    // 30,000 type names and 30,000 type parameter names, then 10,000 parameter names.
    let mut model = empty();
    model.types = (0..30_000)
        .map(|i| {
            let mut ty = typed(&format!("t{i}"));
            ty.type_params = vec![format!("P{i}")];
            ty
        })
        .collect();
    let mut holder = typed("holder");
    holder.members = (0..10_000)
        .map(|i| {
            let mut member = one_member("m", TypeRefModel::Void);
            member.params = vec![ParamModel::new(
                &format!("p{i}"),
                ParamMode::Input,
                prim(PrimitiveTy::Integer),
            )];
            member
        })
        .collect();
    model.types.push(holder);
    assert_eq!(too_many(&model).0, "strings");
}

#[test]
fn more_than_65534_type_references_are_refused() {
    // One class reference for each of three extents of 21,840 types, then every primitive with
    // every fixed extent in a parameter list.
    let mut model = empty();
    let extents = [
        ExtentModel::Scalar,
        ExtentModel::Indeterminate,
        ExtentModel::Fixed(2),
    ];
    model.types = (0..21_840)
        .map(|i| {
            let mut ty = typed(&format!("t{i}"));
            ty.members = extents
                .iter()
                .map(|&e| one_member("m", TypeRefModel::Class(format!("t{i}"), e)))
                .collect();
            ty
        })
        .collect();
    let mut holder = typed("holder");
    let mut sink = one_member("sink", TypeRefModel::Void);
    for primitive in [
        PrimitiveTy::Integer,
        PrimitiveTy::Character,
        PrimitiveTy::Logical,
    ] {
        for fixed in 1..=255 {
            let ty = TypeRefModel::Primitive(primitive, ExtentModel::Fixed(fixed));
            sink.params
                .push(ParamModel::new(&format!("p{fixed}"), ParamMode::Input, ty));
        }
    }
    holder.members = vec![sink];
    model.types.push(holder);
    assert_eq!(too_many(&model).0, "type references");
}

#[test]
fn more_than_65534_type_parameter_entries_are_refused() {
    let mut model = empty();
    model.types = (0..258)
        .map(|i| {
            let mut ty = typed(&format!("t{i}"));
            ty.type_params = (0..255).map(|n| format!("P{n}")).collect();
            ty
        })
        .collect();
    assert_eq!(too_many(&model), ("type parameter entries", 258 * 255));
}

#[test]
fn more_than_65534_interface_entries_are_refused() {
    let mut model = empty();
    let interfaces: Vec<String> = (0..40).map(|i| format!("i{i}")).collect();
    model.types = interfaces
        .iter()
        .map(|name| TypeModel::new(name, ClassKind::Interface))
        .collect();
    model.types.extend((0..2_000).map(|i| {
        let mut ty = typed(&format!("c{i}"));
        ty.interfaces = interfaces.clone();
        ty
    }));
    assert_eq!(too_many(&model), ("interface entries", 2_000 * 40));
}

#[test]
fn more_than_65534_ancestor_entries_are_refused() {
    // A chain of 31 parents, and 2,200 classes that each have the last one as parent: each has
    // 32 supertypes.
    let mut model = empty();
    model.types.push(typed("chain0"));
    for i in 1..32 {
        model.types.push(class_type(
            &format!("chain{i}"),
            Some(&format!("chain{}", i - 1)),
        ));
    }
    for i in 0..2_200 {
        model
            .types
            .push(class_type(&format!("leaf{i}"), Some("chain31")));
    }
    let (what, count) = too_many(&model);
    assert_eq!(what, "ancestor entries");
    assert!(count > 65_534);
}

#[test]
fn a_fixed_extent_over_255_is_refused_and_255_is_written() {
    for (extent, ok) in [(255, true), (256, false), (0, false)] {
        let mut model = empty();
        let mut ty = typed("t");
        let ty_ref = TypeRefModel::Primitive(PrimitiveTy::Integer, ExtentModel::Fixed(extent));
        ty.members = vec![one_member("m", ty_ref)];
        model.types = vec![ty];
        match write(&model) {
            Ok(bytes) => {
                assert!(ok, "the extent {extent} is refused");
                Catalog::decode(&bytes).expect("valid");
            }
            Err(WriteError::ExtentOutOfRange { extent: seen, .. }) => {
                assert!(!ok, "the extent {extent} is written");
                assert_eq!(seen, extent);
            }
            Err(other) => panic!("another error: {other}"),
        }
    }
}

#[test]
fn a_parameter_with_a_fixed_extent_over_255_is_refused() {
    let mut model = empty();
    let mut ty = typed("t");
    let mut member = one_member("m", TypeRefModel::Void);
    let wide = TypeRefModel::Primitive(PrimitiveTy::Integer, ExtentModel::Fixed(1000));
    member.params = vec![ParamModel::new("p", ParamMode::Input, wide)];
    ty.members = vec![member];
    model.types = vec![ty];
    assert!(matches!(
        write(&model),
        Err(WriteError::ExtentOutOfRange { extent: 1000, .. })
    ));
}

#[test]
fn a_type_over_a_per_type_bound_is_refused() {
    let mut model = empty();
    let mut ty = typed("many-constructors");
    ty.members = (0..256)
        .map(|_| MemberModel::new("c", BuiltinMemberKind::Constructor, TypeRefModel::Void))
        .collect();
    model.types = vec![ty];
    assert_eq!(too_many(&model).0, "constructors of one type");
    model.types[0].members.truncate(255);
    write(&model).expect("255 constructors");

    let mut model = empty();
    let mut ty = typed("many-parameters");
    ty.type_params = (0..256).map(|i| format!("P{i}")).collect();
    model.types = vec![ty];
    assert_eq!(too_many(&model).0, "type parameters of one type");

    let mut model = empty();
    model.types = (0..65)
        .map(|i| TypeModel::new(&format!("i{i}"), ClassKind::Interface))
        .collect();
    let mut ty = typed("many-supertypes");
    ty.interfaces = (0..65).map(|i| format!("i{i}")).collect();
    model.types.push(ty);
    assert_eq!(too_many(&model).0, "supertypes of one type");
    model.types[65].interfaces.truncate(64);
    write(&model).expect("64 supertypes");
}

#[test]
fn a_model_that_names_no_type_or_a_type_twice_or_a_cycle_is_refused() {
    let mut model = empty();
    let mut ty = typed("a");
    ty.parent = Some("missing".to_string());
    model.types = vec![ty];
    assert!(matches!(write(&model), Err(WriteError::UnknownType { .. })));

    let mut model = empty();
    let mut ty = typed("a");
    ty.members = vec![one_member(
        "m",
        TypeRefModel::Class("missing".to_string(), ExtentModel::Scalar),
    )];
    model.types = vec![ty];
    assert!(matches!(write(&model), Err(WriteError::UnknownType { .. })));

    let mut model = empty();
    model.types = vec![typed("a"), typed("A")];
    assert!(
        matches!(write(&model), Err(WriteError::DuplicateType(_))),
        "a name in any case"
    );

    let mut model = empty();
    model.types = vec![class_type("a", Some("b")), class_type("b", Some("a"))];
    assert!(matches!(write(&model), Err(WriteError::Invalid(_))));

    let mut model = empty();
    model.types = (0..34)
        .map(|i| {
            class_type(
                &format!("c{i}"),
                (i > 0).then(|| format!("c{}", i - 1)).as_deref(),
            )
        })
        .collect();
    assert!(
        matches!(write(&model), Err(WriteError::Invalid(_))),
        "a chain of 33 parents"
    );
    model.types.truncate(33);
    write(&model).expect("a chain of 32 parents");
}

#[test]
fn a_row_that_breaks_a_rule_of_the_format_is_refused() {
    let write_one = |member: MemberModel| {
        let mut model = empty();
        let mut ty = typed("t");
        ty.members = vec![member];
        model.types = vec![ty];
        write(&model)
    };
    let value = MemberModel::new("v", BuiltinMemberKind::EnumValue, TypeRefModel::Void);
    assert!(
        matches!(write_one(value), Err(WriteError::Invalid(_))),
        "an enum value with no number"
    );
    let mut number = method("m", TypeRefModel::Void, vec![]);
    number.enum_value = Some(1);
    assert!(
        matches!(write_one(number), Err(WriteError::Invalid(_))),
        "a number on a method"
    );
    let constructor = MemberModel::new(
        "c",
        BuiltinMemberKind::Constructor,
        prim(PrimitiveTy::Integer),
    );
    assert!(
        matches!(write_one(constructor), Err(WriteError::Invalid(_))),
        "a constructor with a type"
    );
    let mut private = method("m", TypeRefModel::Void, vec![]);
    private.access = oxabl_semantic::builtin::AccessModifier::Private;
    assert!(
        matches!(write_one(private), Err(WriteError::Invalid(_))),
        "a private member"
    );
    let mut accessor = method("m", TypeRefModel::Void, vec![]);
    accessor.getter = Some(oxabl_semantic::builtin::AccessModifier::Public);
    assert!(
        matches!(write_one(accessor), Err(WriteError::Invalid(_))),
        "a getter on a method"
    );
    let mut implicit = MemberModel::new("i", BuiltinMemberKind::Property, TypeRefModel::Void);
    implicit.is_implicit = true;
    assert!(
        matches!(write_one(implicit), Err(WriteError::Invalid(_))),
        "an implicit property"
    );
}

#[test]
fn a_generic_instance_in_an_argument_is_refused() {
    let mut model = empty();
    let mut ty = typed("g");
    ty.type_params = vec!["T".to_string()];
    let inner = TypeRefModel::GenericInstance {
        base: "g".to_string(),
        args: vec![prim(PrimitiveTy::Integer)],
        extent: ExtentModel::Scalar,
    };
    let outer = TypeRefModel::GenericInstance {
        base: "g".to_string(),
        args: vec![inner],
        extent: ExtentModel::Scalar,
    };
    ty.members = vec![one_member("m", outer)];
    model.types = vec![ty];
    assert!(matches!(write(&model), Err(WriteError::Invalid(_))));
}

#[test]
fn a_supertype_named_twice_and_a_cycle_of_interfaces_are_refused_with_their_reason() {
    let reason = |model: &CatalogModel| match write(model) {
        Err(WriteError::Invalid(why)) => why,
        other => panic!("expected Invalid, got {:?}", other.map(|bytes| bytes.len())),
    };
    let interface = |name: &str, supers: &[&str]| {
        let mut ty = TypeModel::new(name, ClassKind::Interface);
        ty.interfaces = supers.iter().map(|s| s.to_string()).collect();
        ty
    };
    let mut model = empty();
    model.types = vec![interface("i", &[]), interface("j", &["i", "i"])];
    assert!(reason(&model).contains("named twice"));

    let mut model = empty();
    let mut class = class_type("c", Some("p"));
    class.interfaces = vec!["p".to_string()];
    model.types = vec![class_type("p", None), class];
    assert!(
        reason(&model).contains("named twice"),
        "the parent as an interface too"
    );

    let mut model = empty();
    model.types = vec![interface("i", &["j"]), interface("j", &["i"])];
    assert!(reason(&model).contains("cycle"));
}
