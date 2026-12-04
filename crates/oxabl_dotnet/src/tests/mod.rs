//! The tests of the crate: the reader over built assemblies, the reader over
//! damaged ones, the catalog and the builder of catalogs.

use crate::synth::{
    AssemblySpec, EventSpec, FieldSpec, MethodSpec, ParamSpec, PropertySpec, SigType, TypeSpec,
    build,
};

mod catalog_tests;
mod generate_tests;
mod malformed;
mod read;

pub(crate) const NS: &str = "Demo.UI";

/// An assembly that has every kind of type and member the reader decodes, and
/// some that it must leave out.
fn widget() -> TypeSpec {
    TypeSpec::class(NS, "Widget")
        .extending(SigType::class("System.Windows.Forms.Control"))
        .implementing(SigType::class("Demo.UI.IPaintable"))
        .implementing(SigType::class("System.IDisposable"))
        .with_method(MethodSpec::constructor(vec![]))
        .with_method(MethodSpec::constructor(vec![ParamSpec::new(
            "title",
            SigType::Str,
        )]))
        .with_method(MethodSpec::new("Show", SigType::Void, vec![]))
        .with_method(MethodSpec::new(
            "Move",
            SigType::Bool,
            vec![
                ParamSpec::new("x", SigType::Int32),
                ParamSpec::new("y", SigType::Int64),
            ],
        ))
        .with_method(
            MethodSpec::new(
                "Create",
                SigType::class("Demo.UI.Widget"),
                vec![ParamSpec::new("name", SigType::Str)],
            )
            .static_method(),
        )
        .with_method(MethodSpec::new(
            "TryParse",
            SigType::Bool,
            vec![
                ParamSpec::new("text", SigType::Str),
                ParamSpec::new("value", SigType::Int32).out(),
            ],
        ))
        .with_method(MethodSpec::new(
            "Swap",
            SigType::Void,
            vec![ParamSpec::new("a", SigType::Int32).by_ref()],
        ))
        .with_method(MethodSpec::new("Hidden", SigType::Void, vec![]).non_public())
        .with_method(MethodSpec::new(".cctor", SigType::Void, vec![]).static_method())
        .with_property(PropertySpec::new("Title", SigType::Str, true, true))
        .with_property(PropertySpec::new("Count", SigType::Int32, true, false))
        .with_property(PropertySpec::new("Secret", SigType::Int32, false, true))
        .with_property(
            PropertySpec::new("Item", SigType::Object, true, true)
                .indexed(vec![ParamSpec::new("index", SigType::Int32)]),
        )
        .with_property(
            PropertySpec::new("Default", SigType::class("Demo.UI.Widget"), true, false)
                .static_property(),
        )
        .with_property(PropertySpec::new("Internal", SigType::Int32, true, true).non_public())
        .with_event(EventSpec::new(
            "Clicked",
            SigType::class("System.EventHandler"),
        ))
        .with_field(FieldSpec::new("Tag", SigType::Object))
        .with_field(FieldSpec::new("Max", SigType::Int32).static_field())
        .with_field(FieldSpec::new("secret", SigType::Int32).non_public())
}

pub(crate) fn sample_spec() -> AssemblySpec {
    let widget = widget();
    let paintable = TypeSpec::interface(NS, "IPaintable").with_method(MethodSpec::new(
        "Paint",
        SigType::Void,
        vec![ParamSpec::new(
            "g",
            SigType::class("System.Drawing.Graphics"),
        )],
    ));
    let mode = TypeSpec::enumeration(NS, "Mode", &["Off", "On", "Auto"]);
    let point = TypeSpec::structure(NS, "Point")
        .with_field(FieldSpec::new("X", SigType::Int32))
        .with_field(FieldSpec::new("Y", SigType::Int32))
        .with_field(FieldSpec::new(
            "Scale",
            SigType::ValueType("System.Decimal".to_string()),
        ));
    let boxed = TypeSpec::class(NS, "Box`1")
        .generic(&["T"])
        .with_method(MethodSpec::new("Get", SigType::Var(0), vec![]))
        .with_method(MethodSpec::new(
            "Set",
            SigType::Void,
            vec![ParamSpec::new("value", SigType::Var(0))],
        ))
        .with_method(MethodSpec::new("Convert", SigType::MethodVar(0), vec![]).generic(&["TOut"]))
        .with_method(MethodSpec::new(
            "Items",
            SigType::Array(Box::new(SigType::Var(0))),
            vec![],
        ));
    let inner = TypeSpec::class(NS, "Inner")
        .nested_in(0)
        .with_method(MethodSpec::new("Run", SigType::Void, vec![]));
    let secret = TypeSpec::class(NS, "Hidden").nested_in(0).non_public();
    let internal = TypeSpec::class(NS, "Internal").non_public();
    let derived = TypeSpec::class(NS, "Derived").extending(SigType::Generic(
        "Demo.UI.Box".to_string(),
        vec![SigType::Str],
    ));
    let global = TypeSpec::class("", "Global");
    AssemblySpec::new(
        "Demo.Controls",
        vec![
            widget, paintable, mode, point, boxed, inner, secret, internal, derived, global,
        ],
    )
}

pub(crate) fn sample_bytes() -> Vec<u8> {
    build(&sample_spec()).bytes
}
