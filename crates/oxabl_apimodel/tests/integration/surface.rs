use oxabl_apimodel::{
    Access, Extent, MemberKind, Mode, ParameterForm, ParseState, TypeKind, TypeRef, UnitKind,
};

use crate::{at, member, model, type_named};

const BASE: &str = "\
CLASS acme.Base ABSTRACT:
  METHOD PUBLIC ABSTRACT CHARACTER Greet(INPUT who AS CHARACTER).
END CLASS.
";

const GREETS: &str = "\
INTERFACE acme.IGreets:
  METHOD PUBLIC CHARACTER Greet(INPUT who AS CHARACTER).
  DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO GET.
END INTERFACE.
";

const GREETER: &str = r#"USING acme.* FROM PROPATH.

@Service(name = "greet", scope = session).
CLASS acme.Greeter FINAL INHERITS Base IMPLEMENTS acme.IGreets, acme.Unknown SERIALIZABLE:
  DEFINE VARIABLE mCache AS CHARACTER EXTENT 3 NO-UNDO.
  DEFINE PRIVATE STATIC VARIABLE mLast LIKE mCache NO-UNDO.
  DEFINE PROTECTED TEMP-TABLE ttName NO-UNDO FIELD n AS CHARACTER.
  DEFINE BUFFER bName FOR ttName.
  DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO
    GET.
    PRIVATE SET.
  DEFINE PUBLIC EVENT Greeted SIGNATURE VOID (INPUT who AS CHARACTER).

  CONSTRUCTOR PUBLIC Greeter(INPUT-OUTPUT TABLE ttName BY-REFERENCE):
  END CONSTRUCTOR.

  /* Ω */ @Cached.
  METHOD PUBLIC OVERRIDE CHARACTER Greet(INPUT who AS CHARACTER):
    DEFINE VARIABLE hidden AS INTEGER NO-UNDO.
    RETURN who.
  END METHOD.

  METHOD PROTECTED STATIC VOID Fill(OUTPUT TABLE ttName APPEND, OUTPUT h AS HANDLE,
      INPUT n AS INTEGER EXTENT, BUFFER b FOR ttName):
  END METHOD.
END CLASS.
"#;

const COLOR: &str = "\
@Doc(since = \"1\").
ENUM acme.Color FLAGS:
  DEFINE ENUM Red = -1
              Green
              Blue = 4
              Both = Red,Blue.
END ENUM.
";

fn files() -> [(&'static str, &'static str); 4] {
    [
        ("src/acme/Base.cls", BASE),
        ("src/acme/IGreets.cls", GREETS),
        ("src/acme/Greeter.cls", GREETER),
        ("src/acme/Color.cls", COLOR),
    ]
}

fn data_type(name: &str) -> Option<TypeRef> {
    Some(TypeRef {
        data_type: Some(name.to_string()),
        class: None,
        like: None,
    })
}

#[test]
fn each_file_is_a_unit_of_the_kind_it_declares() {
    let model = model(&files());
    let units: Vec<_> = model
        .units
        .iter()
        .map(|u| (u.path.as_str(), u.kind, u.parse))
        .collect();
    assert_eq!(
        units,
        [
            ("src/acme/Base.cls", UnitKind::Class, ParseState::Parsed),
            ("src/acme/Color.cls", UnitKind::Enum, ParseState::Parsed),
            ("src/acme/Greeter.cls", UnitKind::Class, ParseState::Parsed),
            (
                "src/acme/IGreets.cls",
                UnitKind::Interface,
                ParseState::Parsed
            ),
        ]
    );
}

#[test]
fn a_class_has_its_header_and_supertypes() {
    let model = model(&files());
    let greeter = type_named(&model, "acme.Greeter");
    assert_eq!(greeter.kind, TypeKind::Class);
    assert!(greeter.is_final && greeter.is_serializable && !greeter.is_abstract);
    assert_eq!(at(&greeter.place), ("src/acme/Greeter.cls", 4, 7));
    let supers: Vec<_> = greeter
        .inherits
        .iter()
        .chain(&greeter.implements)
        .map(|s| (s.name.as_str(), s.resolved.as_deref()))
        .collect();
    assert_eq!(
        supers,
        [
            ("Base", Some("acme.Base")),
            ("acme.IGreets", Some("acme.IGreets")),
            ("acme.Unknown", None),
        ]
    );
    let annotation = &greeter.annotations[0];
    assert_eq!(annotation.name, "Service");
    let attributes: Vec<_> = annotation
        .attributes
        .iter()
        .map(|a| (a.name.as_str(), a.value.as_str(), a.quoted))
        .collect();
    assert_eq!(
        attributes,
        [("name", "greet", true), ("scope", "session", false)]
    );
    assert!(greeter.complete, "{:?}", greeter.incomplete);
}

#[test]
fn members_are_in_declaration_order_and_bodies_add_none() {
    let model = model(&files());
    let members: Vec<_> = type_named(&model, "acme.Greeter")
        .members
        .iter()
        .map(|m| (m.kind, m.name.as_str(), m.access))
        .collect();
    assert_eq!(
        members,
        [
            (MemberKind::Variable, "mCache", Access::Private),
            (MemberKind::Variable, "mLast", Access::Private),
            (MemberKind::TempTable, "ttName", Access::Protected),
            (MemberKind::Buffer, "bName", Access::Private),
            (MemberKind::Property, "Count", Access::Public),
            (MemberKind::Event, "Greeted", Access::Public),
            (MemberKind::Constructor, "Greeter", Access::Public),
            (MemberKind::Method, "Greet", Access::Public),
            (MemberKind::Method, "Fill", Access::Protected),
        ]
    );
}

#[test]
fn a_member_has_its_type_extent_and_accessors() {
    let model = model(&files());
    let greeter = type_named(&model, "acme.Greeter");
    let cache = member(greeter, "mCache");
    assert_eq!(cache.ty, data_type("CHARACTER"));
    assert_eq!(cache.extent, Some(Extent { size: Some(3) }));
    let last = member(greeter, "mLast");
    assert!(last.is_static);
    assert_eq!(
        last.ty.as_ref().and_then(|t| t.like.as_deref()),
        Some("mCache")
    );
    assert_eq!(
        member(greeter, "bName").buffer_for.as_deref(),
        Some("ttName")
    );
    let count = member(greeter, "Count");
    assert_eq!(count.get.as_ref().map(|a| a.access), Some(Access::Public));
    assert_eq!(count.set.as_ref().map(|a| a.access), Some(Access::Private));
    let greet = member(greeter, "Greet");
    assert!(greet.is_override);
    assert_eq!(greet.annotations[0].name, "Cached");
    assert_eq!(at(&greet.place), ("src/acme/Greeter.cls", 18, 36));
}

#[test]
fn a_package_word_before_an_accessor_is_its_own_access() {
    let text = "\
CLASS acme.Held:
  DEFINE PUBLIC PROPERTY Seen AS INTEGER NO-UNDO
    PACKAGE-PRIVATE GET.
    PACKAGE-PROTECTED SET.
END CLASS.
";
    let model = model(&[("src/acme/Held.cls", text)]);
    let seen = member(type_named(&model, "acme.Held"), "Seen");
    assert_eq!(
        seen.get.as_ref().map(|a| a.access),
        Some(Access::PackagePrivate)
    );
    assert_eq!(
        seen.set.as_ref().map(|a| a.access),
        Some(Access::PackageProtected)
    );
}

#[test]
fn a_parameter_has_its_mode_form_and_passing_words() {
    let model = model(&files());
    let greeter = type_named(&model, "acme.Greeter");
    let table = &member(greeter, "Greeter").parameters[0];
    assert_eq!(table.mode, Mode::InputOutput);
    assert_eq!(table.form, ParameterForm::Table);
    assert!(table.by_reference);
    let fill = member(greeter, "Fill");
    assert!(fill.is_static);
    let forms: Vec<_> = fill
        .parameters
        .iter()
        .map(|p| (p.name.as_str(), p.mode, p.form, p.append))
        .collect();
    assert_eq!(
        forms,
        [
            ("ttName", Mode::Output, ParameterForm::Table, true),
            ("h", Mode::Output, ParameterForm::Value, false),
            ("n", Mode::Input, ParameterForm::Value, false),
            ("b", Mode::Input, ParameterForm::Buffer, false),
        ]
    );
    assert_eq!(fill.parameters[2].extent, Some(Extent { size: None }));
    assert_eq!(fill.parameters[3].buffer_for.as_deref(), Some("ttName"));
}

#[test]
fn an_enum_has_its_values_as_written() {
    let model = model(&files());
    let color = type_named(&model, "acme.Color");
    assert_eq!(color.kind, TypeKind::Enum);
    assert!(color.is_flags);
    assert_eq!(color.annotations[0].name, "Doc");
    let values: Vec<_> = color
        .values
        .iter()
        .map(|v| (v.name.as_str(), v.value.as_deref(), v.place.line))
        .collect();
    assert_eq!(
        values,
        [
            ("Red", Some("-1"), 3),
            ("Green", None, 4),
            ("Blue", Some("4"), 5),
            ("Both", Some("Red,Blue"), 6),
        ]
    );
}

#[test]
fn a_file_that_cannot_be_read_is_a_unit_with_no_items() {
    let fs = oxabl_workspace::InMemoryFileSystem::new();
    let model = crate::model_from(&fs, &[crate::root_path("src/acme/Gone.cls")], 1);
    assert_eq!(model.units[0].parse, ParseState::Unreadable);
    assert!(model.types.is_empty());
}
