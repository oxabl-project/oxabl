//! The reader over assemblies the builder wrote.

use crate::assembly::read_assembly;
use crate::catalog::{DotnetMember, DotnetMemberKind, DotnetType, DotnetTypeKind, ParamMode};
use crate::synth::{AssemblySpec, FieldSpec, SigType, TypeSpec, build};

use super::{NS, sample_bytes, sample_spec};

fn type_named<'a>(types: &'a [DotnetType], name: &str) -> &'a DotnetType {
    types.iter().find(|t| t.name == name).unwrap_or_else(|| {
        panic!(
            "no type {name}; have {:?}",
            types.iter().map(|t| &t.name).collect::<Vec<_>>()
        )
    })
}

fn member<'a>(ty: &'a DotnetType, name: &str, kind: DotnetMemberKind) -> &'a DotnetMember {
    ty.members
        .iter()
        .find(|m| m.name == name && m.kind == kind)
        .unwrap_or_else(|| {
            panic!(
                "no {kind:?} {name} on {}; have {:?}",
                ty.name,
                ty.members
                    .iter()
                    .map(|m| (&m.name, m.kind))
                    .collect::<Vec<_>>()
            )
        })
}

fn has_member(ty: &DotnetType, name: &str) -> bool {
    ty.members.iter().any(|m| m.name == name)
}

#[test]
fn reads_the_assembly_name_and_only_the_public_types() {
    let assembly = read_assembly(&sample_bytes()).unwrap();
    assert_eq!(assembly.name, "Demo.Controls");
    let mut names: Vec<&str> = assembly.types.iter().map(|t| t.name.as_str()).collect();
    names.sort_unstable();
    assert_eq!(
        names,
        [
            "Demo.UI.Box",
            "Demo.UI.Derived",
            "Demo.UI.IPaintable",
            "Demo.UI.Mode",
            "Demo.UI.Point",
            "Demo.UI.Widget",
            "Demo.UI.Widget+Inner",
            "Global",
        ]
    );
    assert!(assembly.types.iter().all(|t| t.assembly == "Demo.Controls"));
}

#[test]
fn a_class_has_its_base_class_interfaces_and_flags() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let widget = type_named(&types, "Demo.UI.Widget");
    assert_eq!(widget.kind, DotnetTypeKind::Class);
    assert_eq!(
        widget.inherits.as_deref(),
        Some("System.Windows.Forms.Control")
    );
    assert_eq!(
        widget.implements,
        ["Demo.UI.IPaintable", "System.IDisposable"]
    );
    assert!(!widget.is_final);
    assert!(widget.type_params.is_empty());
    assert_eq!(widget.namespace(), "Demo.UI");
    assert_eq!(widget.simple_name(), "Widget");
}

#[test]
fn methods_have_types_parameter_names_and_modes() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let widget = type_named(&types, "Demo.UI.Widget");

    let show = member(widget, "Show", DotnetMemberKind::Method);
    assert_eq!(show.return_type.as_deref(), Some("VOID"));
    assert!(!show.is_static && show.params.is_empty());

    let movement = member(widget, "Move", DotnetMemberKind::Method);
    assert_eq!(movement.return_type.as_deref(), Some("LOGICAL"));
    let pairs: Vec<(&str, &str)> = movement
        .params
        .iter()
        .map(|p| (p.name.as_str(), p.type_name.as_str()))
        .collect();
    assert_eq!(pairs, [("x", "INTEGER"), ("y", "INT64")]);

    let create = member(widget, "Create", DotnetMemberKind::Method);
    assert!(create.is_static);
    assert_eq!(create.return_type.as_deref(), Some("Demo.UI.Widget"));

    let parse = member(widget, "TryParse", DotnetMemberKind::Method);
    assert_eq!(parse.params[0].mode, ParamMode::Input);
    assert_eq!(parse.params[1].mode, ParamMode::Output);
    assert_eq!(parse.params[1].type_name, "INTEGER");

    let swap = member(widget, "Swap", DotnetMemberKind::Method);
    assert_eq!(swap.params[0].mode, ParamMode::InputOutput);
}

#[test]
fn constructors_take_the_type_name_and_static_constructors_are_left_out() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let widget = type_named(&types, "Demo.UI.Widget");
    let constructors: Vec<&DotnetMember> = widget
        .members
        .iter()
        .filter(|m| m.kind == DotnetMemberKind::Constructor)
        .collect();
    assert_eq!(constructors.len(), 2);
    assert!(
        constructors
            .iter()
            .all(|c| c.name == "Widget" && c.return_type.is_none())
    );
    assert_eq!(constructors[1].params[0].name, "title");
    assert!(!has_member(widget, ".cctor"));
    assert!(!has_member(widget, ".ctor"));
}

#[test]
fn non_public_members_and_accessor_methods_are_left_out() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let widget = type_named(&types, "Demo.UI.Widget");
    for hidden in [
        "Hidden",
        "secret",
        "Internal",
        "get_Title",
        "set_Title",
        "add_Clicked",
        "remove_Clicked",
        "get_Count",
    ] {
        assert!(!has_member(widget, hidden), "{hidden} must be hidden");
    }
}

#[test]
fn properties_know_their_type_direction_and_index_parameters() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let widget = type_named(&types, "Demo.UI.Widget");
    let title = member(widget, "Title", DotnetMemberKind::Property);
    assert_eq!(title.return_type.as_deref(), Some("CHARACTER"));
    assert!(!title.read_only && !title.write_only && !title.is_static);
    assert!(member(widget, "Count", DotnetMemberKind::Property).read_only);
    assert!(member(widget, "Secret", DotnetMemberKind::Property).write_only);
    let item = member(widget, "Item", DotnetMemberKind::Property);
    assert_eq!(item.params.len(), 1);
    assert_eq!(item.params[0].name, "index");
    assert_eq!(item.params[0].type_name, "INTEGER");
    let default = member(widget, "Default", DotnetMemberKind::Property);
    assert!(default.is_static);
    assert_eq!(default.return_type.as_deref(), Some("Demo.UI.Widget"));
}

#[test]
fn events_and_fields() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let widget = type_named(&types, "Demo.UI.Widget");
    let clicked = member(widget, "Clicked", DotnetMemberKind::Event);
    assert_eq!(clicked.return_type.as_deref(), Some("System.EventHandler"));
    assert!(!clicked.is_static);
    let tag = member(widget, "Tag", DotnetMemberKind::Field);
    assert_eq!(tag.return_type.as_deref(), Some("System.Object"));
    assert!(!tag.is_static);
    assert!(member(widget, "Max", DotnetMemberKind::Field).is_static);
}

#[test]
fn an_enum_has_literal_values_and_no_value_field() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let mode = type_named(&types, "Demo.UI.Mode");
    assert_eq!(mode.kind, DotnetTypeKind::Enum);
    assert_eq!(mode.inherits.as_deref(), Some("System.Enum"));
    assert!(mode.is_final);
    let names: Vec<&str> = mode.members.iter().map(|m| m.name.as_str()).collect();
    assert_eq!(names, ["Off", "On", "Auto"]);
    for value in &mode.members {
        assert_eq!(value.kind, DotnetMemberKind::EnumValue);
        assert!(value.is_static);
        assert_eq!(value.return_type.as_deref(), Some("Demo.UI.Mode"));
    }
}

#[test]
fn a_struct_and_an_interface() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let point = type_named(&types, "Demo.UI.Point");
    assert_eq!(point.kind, DotnetTypeKind::Struct);
    assert_eq!(
        member(point, "Scale", DotnetMemberKind::Field)
            .return_type
            .as_deref(),
        Some("DECIMAL")
    );
    let paintable = type_named(&types, "Demo.UI.IPaintable");
    assert_eq!(paintable.kind, DotnetTypeKind::Interface);
    assert_eq!(paintable.inherits, None);
    let paint = member(paintable, "Paint", DotnetMemberKind::Method);
    assert_eq!(paint.params[0].type_name, "System.Drawing.Graphics");
}

#[test]
fn generic_types_strip_the_arity_and_name_their_parameters() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let boxed = type_named(&types, "Demo.UI.Box");
    assert_eq!(boxed.type_params, ["T"]);
    assert_eq!(
        member(boxed, "Get", DotnetMemberKind::Method)
            .return_type
            .as_deref(),
        Some("T")
    );
    assert_eq!(
        member(boxed, "Set", DotnetMemberKind::Method).params[0].type_name,
        "T"
    );
    assert_eq!(
        member(boxed, "Convert", DotnetMemberKind::Method)
            .return_type
            .as_deref(),
        Some("TOut")
    );
    assert_eq!(
        member(boxed, "Items", DotnetMemberKind::Method)
            .return_type
            .as_deref(),
        Some("T EXTENT")
    );
    let derived = type_named(&types, "Demo.UI.Derived");
    assert_eq!(derived.inherits.as_deref(), Some("Demo.UI.Box<CHARACTER>"));
}

#[test]
fn a_nested_public_type_is_named_with_a_plus() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let inner = type_named(&types, "Demo.UI.Widget+Inner");
    assert_eq!(inner.namespace(), "Demo.UI");
    assert_eq!(inner.local_name(), "Widget+Inner");
    assert_eq!(inner.simple_name(), "Inner");
    assert!(has_member(inner, "Run"));
    assert!(!types.iter().any(|t| t.name.contains("Hidden")));
}

#[test]
fn a_type_in_the_global_namespace_has_no_namespace() {
    let types = read_assembly(&sample_bytes()).unwrap().types;
    let global = type_named(&types, "Global");
    assert_eq!(global.namespace(), "");
    assert_eq!(global.local_name(), "Global");
}

#[test]
fn pe32_pe32_plus_and_wide_heaps_give_the_same_types() {
    let base = read_assembly(&build(&sample_spec()).bytes).unwrap();
    for spec in [
        sample_spec().pe32(),
        sample_spec().wide_heaps(),
        sample_spec().pe32().wide_heaps(),
    ] {
        let image = build(&spec);
        assert_eq!(
            read_assembly(&image.bytes).unwrap(),
            base,
            "{:?} wide={}",
            spec.pe,
            spec.wide_heaps
        );
    }
}

#[test]
fn coded_indexes_widen_when_a_table_passes_the_limit() {
    // A `TypeDefOrRef` has two tag bits, so it needs four bytes at 16384 rows.
    let mut types = vec![
        TypeSpec::class("Big", "First").extending(SigType::class("Big.Last")),
        TypeSpec::class("Big", "Pad"),
    ];
    for _ in 0..16_500 {
        types.push(TypeSpec::class("Big", "Pad"));
    }
    types.push(TypeSpec::class("Big", "Last").with_field(FieldSpec::new("Value", SigType::Int32)));
    let image = build(&AssemblySpec::new("Big", types));
    let assembly = read_assembly(&image.bytes).unwrap();
    let first = type_named(&assembly.types, "Big.First");
    assert_eq!(first.inherits.as_deref(), Some("Big.Last"));
    let last = type_named(&assembly.types, "Big.Last");
    assert!(has_member(last, "Value"));
}

#[test]
fn the_sample_namespace_constant_matches_the_builder() {
    assert_eq!(NS, "Demo.UI");
}
