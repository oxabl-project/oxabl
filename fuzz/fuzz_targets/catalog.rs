#![no_main]

use std::sync::OnceLock;

use libfuzzer_sys::fuzz_target;
use oxabl_codegen::builtin_blob::{
    CatalogModel, ExtentModel, MemberModel, ParamModel, TypeModel, TypeRefModel, write,
};
use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::{
    BlobSource, BuiltinMemberKind, BuiltinShape, Catalog, ParamMode, PrimitiveTy, Tail,
};

fn class(name: &str, parent: Option<&str>) -> TypeModel {
    let mut ty = TypeModel::new(name, ClassKind::Class);
    ty.parent = parent.map(str::to_string);
    ty
}

fn method(name: &str, ty: TypeRefModel, params: Vec<ParamModel>) -> MemberModel {
    let mut member = MemberModel::new(name, BuiltinMemberKind::Method, ty);
    member.params = params;
    member
}

// A small catalog with every kind of row: it gives the target a blob that decodes, so a change of
// one byte reaches the checks behind the header.
fn model() -> CatalogModel {
    let int = TypeRefModel::Primitive(PrimitiveTy::Integer, ExtentModel::Scalar);
    let object = {
        let mut ty = class("Progress.Lang.Object", None);
        ty.members = vec![
            MemberModel::new("Object", BuiltinMemberKind::Constructor, TypeRefModel::Void),
            method(
                "ToString",
                TypeRefModel::Primitive(PrimitiveTy::Character, ExtentModel::Scalar),
                vec![],
            ),
        ];
        ty
    };
    let enum_root = {
        let mut ty = class("Progress.Lang.Enum", Some("Progress.Lang.Object"));
        ty.is_abstract = true;
        let mut get = method("GetEnum", TypeRefModel::SelfType, vec![]);
        get.is_implicit = true;
        ty.members = vec![get];
        ty
    };
    let shape = {
        let mut ty = TypeModel::new("Demo.IShape", ClassKind::Interface);
        ty.members = vec![method("Area", int.clone(), vec![])];
        ty
    };
    let base = {
        let mut ty = class("Demo.Base", Some("Progress.Lang.Object"));
        ty.interfaces = vec!["Demo.IShape".to_string()];
        let mut buffer = ParamModel::new(
            "b",
            ParamMode::Input,
            TypeRefModel::Shape(BuiltinShape::Buffer),
        );
        buffer.mode = None;
        let mut table = ParamModel::new(
            "t",
            ParamMode::Output,
            TypeRefModel::Shape(BuiltinShape::Table),
        );
        table.bind = true;
        let fixed = TypeRefModel::Primitive(PrimitiveTy::Integer, ExtentModel::Fixed(3));
        let mut label = MemberModel::new("Label", BuiltinMemberKind::Property, int.clone());
        label.getter = Some(oxabl_semantic::builtin::AccessModifier::Public);
        ty.members = vec![
            MemberModel::new("Base", BuiltinMemberKind::Constructor, TypeRefModel::Void),
            method("Area", int.clone(), vec![]),
            method("Fill", TypeRefModel::Void, vec![buffer, table]),
            method("Fixed", fixed, vec![]),
            label,
        ];
        ty
    };
    let generic = {
        let mut ty = class("Demo.Box", Some("Progress.Lang.Object"));
        ty.type_params = vec!["T".to_string()];
        let instance = TypeRefModel::GenericInstance {
            base: "Demo.Box".to_string(),
            args: vec![int],
            extent: ExtentModel::Indeterminate,
        };
        ty.members = vec![
            method(
                "Get",
                TypeRefModel::TypeParam(0, ExtentModel::Scalar),
                vec![],
            ),
            method("Items", instance, vec![]),
        ];
        ty
    };
    let color = {
        let mut ty = TypeModel::new("Demo.Color", ClassKind::Enum);
        ty.parent = Some("Progress.Lang.Enum".to_string());
        let mut value = MemberModel::new(
            "Red",
            BuiltinMemberKind::EnumValue,
            TypeRefModel::Class("Demo.Color".to_string(), ExtentModel::Scalar),
        );
        value.enum_value = Some(-1);
        ty.members = vec![value];
        ty
    };
    let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
    model.types = vec![object, enum_root, shape, base, generic, color];
    model.object_tail = Some("Progress.Lang.Object".to_string());
    model.enum_tail = Some("Progress.Lang.Enum".to_string());
    model
}

fn valid_blob() -> &'static [u8] {
    static BLOB: OnceLock<Vec<u8>> = OnceLock::new();
    BLOB.get_or_init(|| write(&model()).expect("the model of the target is valid"))
}

// Reads that a blob that decodes must answer without a panic, and the facts that the validation
// promises: the surface is in the order of the name ids and each entry has the name of its row,
// a name is found in any case, and each type is found by its name.
fn read_everything(catalog: &Catalog<'_>) {
    assert_eq!(catalog.types().count(), catalog.type_count() as usize);
    let mut text = String::new();
    for id in catalog.types() {
        let ty = catalog.ty(id);
        if !ty.name().contains('<') {
            assert_eq!(
                catalog.type_named("", ty.name()),
                Some(id),
                "a type is found by its name"
            );
        }
        assert!(ty.is_subtype_of(id));
        for ancestor in ty.ancestors() {
            assert!(ty.is_subtype_of(ancestor));
        }
        for parent in ty.parent().into_iter().chain(ty.interfaces()) {
            assert!(ty.is_subtype_of(parent));
            assert!(
                catalog.ty(parent).subtypes().any(|sub| sub == id),
                "the subtype is listed"
            );
        }
        text.clear();
        ty.write_page(&mut text);
        let _ = (
            ty.can_new(),
            ty.is_complete(),
            ty.kind(),
            ty.page_form(),
            ty.type_params().count(),
        );
        assert!(ty.enum_values().count() <= ty.own_members().len() as usize);
        assert!(catalog.constructors(id).len() <= ty.own_members().len());
        let mut last_name = 0;
        for row in catalog.surface(id) {
            let member = catalog.member(row);
            assert!(
                member.name_id().index() >= last_name,
                "the surface is in name order"
            );
            last_name = member.name_id().index();
            let run = catalog.members_named(id, member.name_id());
            assert!(
                run.into_iter().any(|found| found == row),
                "the row is among its name"
            );
        }
        for row in ty.own_members() {
            let member = catalog.member(row);
            text.clear();
            member.write_signature(&mut text);
            let _ = (
                member.params().count(),
                member.ty(),
                member.getter(),
                member.setter(),
            );
            assert_eq!(catalog.member_name(member.name()), Some(member.name_id()));
            let upper = member.name().to_ascii_uppercase();
            assert_eq!(
                catalog.member_name(&upper),
                Some(member.name_id()),
                "any case"
            );
            for tail in [Tail::Object, Tail::Enum, Tail::FlagsEnum] {
                let _ = catalog.tail_named(tail, member.name_id()).len();
            }
        }
    }
}

// The first byte picks the input. Even: the rest is a blob, as a cache file would be. Odd: the
// rest is a list of changes (an offset and a mask, three bytes each) of a valid blob, which gets
// the target past the header. The reader never panics, a blob that it accepts answers every read,
// and the same bytes decode to the same catalog.
fuzz_target!(|data: &[u8]| {
    let Some((&control, rest)) = data.split_first() else {
        return;
    };
    let mut damaged;
    let bytes: &[u8] = if control & 1 == 0 {
        rest
    } else {
        damaged = valid_blob().to_vec();
        for change in rest.as_chunks::<3>().0 {
            let at = usize::from(u16::from_le_bytes([change[0], change[1]])) % damaged.len();
            damaged[at] ^= change[2];
        }
        &damaged
    };
    if let Some(catalog) = Catalog::decode(bytes) {
        read_everything(&catalog);
        assert!(Catalog::decode(bytes).is_some(), "a second decode agrees");
    }
});
