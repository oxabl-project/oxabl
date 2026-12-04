//! The synthetic catalog of the tests: an interface, a generic class, an enum, a flags enum, a
//! protected member, a `BUFFER` parameter, an `Input,Bind` parameter, a fixed extent and a
//! documentation-only row. The types are synthetic: no name is a real class of a product.

use oxabl_codegen::builtin_blob::{
    CatalogModel, ExtentModel, MemberModel, ParamModel, TypeModel, TypeRefModel,
};
use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::{
    AccessModifier, BlobSource, BuiltinMemberKind, BuiltinShape, PageForm, ParamMode, PrimitiveTy,
};

pub const OBJECT: &str = "Progress.Lang.Object";
pub const ENUM: &str = "Progress.Lang.Enum";
pub const FLAGS_ENUM: &str = "Progress.Lang.FlagsEnum";

pub fn prim(primitive: PrimitiveTy) -> TypeRefModel {
    TypeRefModel::Primitive(primitive, ExtentModel::Scalar)
}

pub fn class(name: &str) -> TypeRefModel {
    TypeRefModel::Class(name.to_string(), ExtentModel::Scalar)
}

pub fn input(name: &str, ty: TypeRefModel) -> ParamModel {
    ParamModel::new(name, ParamMode::Input, ty)
}

pub fn method(name: &str, ty: TypeRefModel, params: Vec<ParamModel>) -> MemberModel {
    let mut member = MemberModel::new(name, BuiltinMemberKind::Method, ty);
    member.params = params;
    member
}

pub fn constructor(params: Vec<ParamModel>) -> MemberModel {
    let mut member = MemberModel::new("Ctor", BuiltinMemberKind::Constructor, TypeRefModel::Void);
    member.params = params;
    member
}

pub fn implicit(name: &str, params: Vec<ParamModel>) -> MemberModel {
    let mut member = method(name, TypeRefModel::SelfType, params);
    member.is_implicit = true;
    member.is_static = true;
    member
}

pub fn enum_value(name: &str, owner: &str, value: i64) -> MemberModel {
    let mut member = MemberModel::new(name, BuiltinMemberKind::EnumValue, class(owner));
    member.is_static = true;
    member.enum_value = Some(value);
    member
}

pub fn class_type(name: &str, parent: Option<&str>) -> TypeModel {
    let mut ty = TypeModel::new(name, ClassKind::Class);
    ty.parent = parent.map(str::to_string);
    ty.page_form = PageForm::Class;
    ty
}

pub fn model(types: Vec<TypeModel>) -> CatalogModel {
    let mut model = CatalogModel::new((12, 8), BlobSource::Shipped);
    model.types = types;
    model.object_tail = Some(OBJECT.to_string());
    model.enum_tail = Some(ENUM.to_string());
    model.flags_enum_tail = Some(FLAGS_ENUM.to_string());
    model
}

/// The root of the synthetic catalog and the owners of the implicit rows.
fn roots() -> Vec<TypeModel> {
    let mut object = class_type(OBJECT, None);
    object.members = vec![
        constructor(vec![]),
        method("ToString", prim(PrimitiveTy::Character), vec![]),
        method(
            "Equals",
            prim(PrimitiveTy::Logical),
            vec![input("other", class(OBJECT))],
        ),
        method("Clone", class(OBJECT), vec![]),
    ];
    let mut enum_root = class_type(ENUM, Some(OBJECT));
    enum_root.is_abstract = true;
    enum_root.members = vec![
        implicit("GetEnum", vec![input("name", prim(PrimitiveTy::Character))]),
        implicit("GetEnum", vec![input("value", prim(PrimitiveTy::Integer))]),
    ];
    let mut flags_root = class_type(FLAGS_ENUM, Some(ENUM));
    flags_root.is_abstract = true;
    flags_root.members = vec![
        implicit("SetFlag", vec![input("flag", TypeRefModel::SelfType)]),
        implicit("UnsetFlag", vec![input("flag", TypeRefModel::SelfType)]),
        implicit("ToggleFlag", vec![input("flag", TypeRefModel::SelfType)]),
    ];
    vec![object, enum_root, flags_root]
}

fn shapes() -> Vec<TypeModel> {
    let mut shape = TypeModel::new("Demo.IShape", ClassKind::Interface);
    shape.page_form = PageForm::Interface;
    let mut area = method("Area", prim(PrimitiveTy::Decimal), vec![]);
    area.is_abstract = true;
    shape.members = vec![area];

    let mut base = class_type("Demo.Base", Some(OBJECT));
    base.interfaces = vec!["Demo.IShape".to_string()];
    base.members = base_members();

    let mut child = class_type("Demo.Child", Some("Demo.Base"));
    let mut area = method("Area", prim(PrimitiveTy::Decimal), vec![]);
    area.is_override = true;
    let mut extra = method("Extra", TypeRefModel::Void, vec![]);
    extra.params = vec![
        ParamModel::new("x", ParamMode::Output, prim(PrimitiveTy::Integer)),
        ParamModel::new("y", ParamMode::InputOutput, prim(PrimitiveTy::Character)),
    ];
    child.members = vec![area, extra];

    let mut implementer = class_type("Demo.Impl", Some(OBJECT));
    implementer.interfaces = vec!["Demo.IShape".to_string(), "Demo.IName".to_string()];
    let named = TypeModel::new("Demo.IName", ClassKind::Interface);
    let extra = TypeModel::new("Demo.IExtra", ClassKind::Interface);
    vec![
        shape,
        base,
        child,
        implementer,
        named,
        extra,
        object_namesakes(),
        object_override(),
    ]
}

/// A class with members of the names of `Progress.Lang.Object` members and other parameters: its
/// surface keeps the rows of the object that these do not override.
fn object_namesakes() -> TypeModel {
    let mut ty = class_type("Demo.Namesake", Some(OBJECT));
    let mut same = method(
        "Equals",
        prim(PrimitiveTy::Logical),
        vec![input("a", class(OBJECT)), input("b", class(OBJECT))],
    );
    same.is_static = true;
    ty.members = vec![
        same,
        method(
            "ToString",
            prim(PrimitiveTy::Character),
            vec![input("mode", prim(PrimitiveTy::Integer))],
        ),
    ];
    ty
}

/// A class that overrides `ToString()` and `Equals(Object)`: no row of the object is left for
/// these two names, and `Clone` is not in the surface at all.
fn object_override() -> TypeModel {
    let mut ty = class_type("Demo.Override", Some("Demo.Namesake"));
    let mut to_string = method("ToString", prim(PrimitiveTy::Character), vec![]);
    to_string.is_override = true;
    let mut equals = method(
        "Equals",
        prim(PrimitiveTy::Logical),
        vec![input("other", class(OBJECT))],
    );
    equals.is_override = true;
    ty.members = vec![to_string, equals];
    ty
}

fn base_members() -> Vec<MemberModel> {
    let mut protected_ctor = constructor(vec![input("n", prim(PrimitiveTy::Integer))]);
    protected_ctor.name = "Ctor2".to_string();
    protected_ctor.access = AccessModifier::Protected;
    let mut area = method("Area", prim(PrimitiveTy::Decimal), vec![]);
    area.is_override = true;
    let mut secret = method("Secret", TypeRefModel::Void, vec![]);
    secret.access = AccessModifier::Protected;
    let mut label = MemberModel::new(
        "Label",
        BuiltinMemberKind::Property,
        prim(PrimitiveTy::Character),
    );
    label.getter = Some(AccessModifier::Public);
    label.setter = Some(AccessModifier::Protected);
    let mut buffer = ParamModel::new(
        "b",
        ParamMode::Input,
        TypeRefModel::Shape(BuiltinShape::Buffer),
    );
    buffer.mode = None;
    let mut table = ParamModel::new(
        "t",
        ParamMode::Input,
        TypeRefModel::Shape(BuiltinShape::Table),
    );
    table.bind = true;
    let mut counter = MemberModel::new(
        "Counter",
        BuiltinMemberKind::Variable,
        prim(PrimitiveTy::Integer),
    );
    counter.is_static = true;
    let changed = {
        let mut event = MemberModel::new("Changed", BuiltinMemberKind::Event, TypeRefModel::Void);
        event.params = vec![input("sender", class(OBJECT))];
        event
    };
    vec![
        constructor(vec![]),
        protected_ctor,
        area,
        secret,
        label,
        method("Fill", TypeRefModel::Void, vec![buffer]),
        method(
            "Fill",
            TypeRefModel::Void,
            vec![input("x", prim(PrimitiveTy::Integer))],
        ),
        method("Load", TypeRefModel::Void, vec![table]),
        method(
            "Fixed",
            TypeRefModel::Primitive(PrimitiveTy::Integer, ExtentModel::Fixed(3)),
            vec![],
        ),
        method(
            "Dynamic",
            TypeRefModel::Primitive(PrimitiveTy::Character, ExtentModel::Indeterminate),
            vec![],
        ),
        method(
            "Sys",
            TypeRefModel::External("System.Über".into(), ExtentModel::Scalar),
            vec![],
        ),
        counter,
        changed,
    ]
}

fn generics_and_enums() -> Vec<TypeModel> {
    let mut boxed = class_type("Demo.Box", Some(OBJECT));
    boxed.type_params = vec!["T".to_string()];
    let instance = |arg: PrimitiveTy, extent| TypeRefModel::GenericInstance {
        base: "Demo.Box".to_string(),
        args: vec![prim(arg)],
        extent,
    };
    boxed.members = vec![
        constructor(vec![]),
        method(
            "Get",
            TypeRefModel::TypeParam(0, ExtentModel::Scalar),
            vec![],
        ),
        method(
            "Put",
            TypeRefModel::Void,
            vec![input("v", TypeRefModel::TypeParam(0, ExtentModel::Scalar))],
        ),
        method(
            "Ints",
            instance(PrimitiveTy::Integer, ExtentModel::Scalar),
            vec![],
        ),
        method(
            "Texts",
            instance(PrimitiveTy::Character, ExtentModel::Fixed(2)),
            vec![],
        ),
    ];
    let generic_child = class_type("Demo.GenSub", Some("Demo.Box"));

    let mut color = TypeModel::new("Demo.Color", ClassKind::Enum);
    color.parent = Some(ENUM.to_string());
    color.is_final = true;
    color.page_form = PageForm::Enumeration;
    color.members = vec![
        enum_value("Red", "Demo.Color", 1),
        enum_value("Green", "Demo.Color", 2),
        enum_value("Blue", "Demo.Color", -3),
    ];
    let mut permission = TypeModel::new("Demo.Permission", ClassKind::Enum);
    permission.parent = Some(FLAGS_ENUM.to_string());
    permission.is_flags_enum = true;
    permission.page_form = PageForm::EnumerationClass;
    permission.members = vec![
        enum_value("Read", "Demo.Permission", 1),
        enum_value("Write", "Demo.Permission", 2),
        enum_value("Exec", "Demo.Permission", 4),
    ];
    vec![boxed, generic_child, color, permission]
}

fn incomplete() -> Vec<TypeModel> {
    let mut ghost = class_type("Demo.Ghost", Some(OBJECT));
    ghost.is_reflected = false;
    ghost.page_form = PageForm::Plain;
    let mut boo = method("Boo", TypeRefModel::Void, vec![]);
    boo.is_docs_only = true;
    ghost.members = vec![boo];
    let mut open = class_type("Demo.Open", Some("Demo.Base"));
    open.unwritten_members = true;
    let sub = class_type("Demo.Sub", Some("Demo.Open"));
    // A type that did not load: it has no row and is not reflected.
    let mut not_loaded = class_type("Demo.NotLoaded", Some(OBJECT));
    not_loaded.is_reflected = false;
    // A type that loaded and has a row that only the documentation lists.
    let mut annotated = class_type("Demo.Annotated", Some(OBJECT));
    let mut note = method("Note", TypeRefModel::Void, vec![]);
    note.is_docs_only = true;
    annotated.members = vec![note];
    // An abstract class with a public constructor cannot be made with `NEW`.
    let mut abstract_class = class_type("Demo.Abstract", Some(OBJECT));
    abstract_class.is_abstract = true;
    abstract_class.members = vec![constructor(vec![])];
    // A generic class that no signature uses.
    let mut pair = class_type("Demo.Pair", Some(OBJECT));
    pair.type_params = vec!["K".to_string(), "V".to_string()];
    // An enum is not made with `NEW`, whatever its constructors.
    let mut weird = TypeModel::new("Demo.Weird", ClassKind::Enum);
    weird.parent = Some(ENUM.to_string());
    weird.members = vec![constructor(vec![])];
    vec![
        ghost,
        open,
        sub,
        not_loaded,
        annotated,
        abstract_class,
        pair,
        weird,
    ]
}

/// The synthetic catalog. The types are not in the order of the names.
pub fn synthetic() -> CatalogModel {
    let mut types = incomplete();
    types.extend(generics_and_enums());
    types.extend(shapes());
    types.extend(roots());
    model(types)
}
