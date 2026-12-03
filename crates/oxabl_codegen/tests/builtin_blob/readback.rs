//! Read a catalog back into a model through the public reader, and normalise a model so that
//! the two compare equal when the writer and the reader keep every stored fact.

use oxabl_codegen::builtin_blob::{
    CatalogModel, ExtentModel, MemberModel, ParamModel, TypeModel, TypeRefModel,
};
use oxabl_semantic::builtin::{
    BuiltinMemberKind, BuiltinShape, BuiltinType, Catalog, Extent, MemberView,
};

fn extent(extent: Extent) -> ExtentModel {
    match extent {
        Extent::Scalar => ExtentModel::Scalar,
        Extent::Indeterminate => ExtentModel::Indeterminate,
        Extent::Fixed(count) => ExtentModel::Fixed(u32::from(count)),
    }
}

pub fn type_ref(catalog: &Catalog<'_>, ty: BuiltinType) -> TypeRefModel {
    match ty {
        BuiltinType::Void => TypeRefModel::Void,
        BuiltinType::Primitive(primitive, e) => TypeRefModel::Primitive(primitive, extent(e)),
        BuiltinType::Class(id, e) => {
            TypeRefModel::Class(catalog.ty(id).name().to_string(), extent(e))
        }
        BuiltinType::GenericInstance(id, e) => TypeRefModel::GenericInstance {
            base: catalog.ty(catalog.generic_base(id)).name().to_string(),
            args: catalog
                .generic_args(id)
                .map(|arg| type_ref(catalog, arg))
                .collect(),
            extent: extent(e),
        },
        BuiltinType::TypeParam(index, e) => TypeRefModel::TypeParam(index, extent(e)),
        BuiltinType::External(text, e) => {
            TypeRefModel::External(catalog.str(text).to_string(), extent(e))
        }
        BuiltinType::Shape(shape) => TypeRefModel::Shape(shape),
        BuiltinType::Any => TypeRefModel::Any,
        BuiltinType::SelfType => TypeRefModel::SelfType,
        BuiltinType::Unknown => TypeRefModel::Unknown,
    }
}

/// A member row as a model. An enum value gets its number from its owner.
pub fn member(catalog: &Catalog<'_>, view: MemberView<'_>) -> MemberModel {
    let mut out = MemberModel::new(view.name(), view.kind(), type_ref(catalog, view.ty()));
    out.access = view.access();
    out.is_static = view.is_static();
    out.is_abstract = view.is_abstract();
    out.is_final = view.is_final();
    out.is_override = view.is_override();
    out.is_docs_only = view.is_docs_only();
    out.is_implicit = view.is_implicit();
    out.getter = view.getter();
    out.setter = view.setter();
    out.params = view
        .params()
        .map(|param| {
            let none = param.ty == BuiltinType::Shape(BuiltinShape::Buffer);
            let mut model = ParamModel::new(
                catalog.str(param.name),
                param.mode,
                type_ref(catalog, param.ty),
            );
            model.mode = if none { None } else { Some(param.mode) };
            model.append = param.append;
            model.bind = param.bind;
            model.by_reference = param.by_reference;
            model
        })
        .collect();
    if view.kind() == BuiltinMemberKind::EnumValue {
        let owner = catalog.ty(view.owner());
        out.enum_value = owner
            .enum_values()
            .find(|(id, _)| *id == view.id())
            .map(|(_, value)| value);
    }
    out
}

/// The model that the catalog holds. The two flags that the blob does not keep are false.
pub fn read_back(catalog: &Catalog<'_>) -> CatalogModel {
    let mut model = CatalogModel::new(catalog.version(), catalog.source());
    for id in catalog.types() {
        let view = catalog.ty(id);
        let mut ty = TypeModel::new(view.name(), view.kind());
        ty.is_abstract = view.is_abstract();
        ty.is_final = view.is_final();
        ty.is_flags_enum = view.is_flags_enum();
        ty.is_documented = view.is_documented();
        ty.is_reflected = view.is_reflected();
        ty.page_form = view.page_form();
        ty.in_abl_reference = view.in_abl_reference();
        ty.parent = view
            .parent()
            .map(|parent| catalog.ty(parent).name().to_string());
        ty.interfaces = view
            .interfaces()
            .map(|i| catalog.ty(i).name().to_string())
            .collect();
        ty.type_params = view.type_params().map(str::to_string).collect();
        ty.members = view
            .own_members()
            .into_iter()
            .map(|id| member(catalog, catalog.member(id)))
            .collect();
        model.types.push(ty);
    }
    model
}

fn member_key(member: &MemberModel) -> (String, String) {
    (member.name.to_ascii_lowercase(), format!("{member:?}"))
}

/// The model in the order of the blob, with the facts that the blob does not keep cleared.
/// `source` is the model that was written: the interface order, and the tails, are its own.
pub fn normalised(model: &CatalogModel) -> CatalogModel {
    let mut out = model.clone();
    out.object_tail = None;
    out.enum_tail = None;
    out.flags_enum_tail = None;
    out.types.sort_by_key(|ty| ty.name.to_ascii_lowercase());
    for ty in &mut out.types {
        ty.unwritten_members = false;
        ty.external_supertype = false;
        ty.members.sort_by_key(member_key);
    }
    out
}

pub fn assert_same(written: &CatalogModel, catalog: &Catalog<'_>) {
    let expected = normalised(written);
    let found = normalised(&read_back(catalog));
    assert_eq!(expected.version, found.version, "the version");
    assert_eq!(expected.source, found.source, "the source");
    assert_eq!(
        expected.types.len(),
        found.types.len(),
        "the number of types"
    );
    for (want, got) in expected.types.iter().zip(&found.types) {
        assert_eq!(want, got, "the type {}", want.name);
    }
}
