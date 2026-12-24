use oxabl_apimodel::{DefineScope, UnitKind};

use crate::{at, member, model, type_named};

const MACROS: &str = "\
&GLOBAL-DEFINE ACME-LIMIT 10
&SCOPED-DEFINE local yes
/* {&commented} and {3} are not read */
DEFINE VARIABLE {1} AS CHARACTER NO-UNDO.
MESSAGE \"{&Label} {2} {&SEQUENCE} {&ACME-LIMIT} {&local} {&label}\".
";

const USES: &str = "\
CLASS acme.Uses:
  {acme/macros.i mLabel x}
  {acme/methods.i}
END CLASS.
";

const METHODS: &str = "\
METHOD PUBLIC VOID FromInclude():
END METHOD.
";

fn files() -> [(&'static str, &'static str); 3] {
    [
        ("src/acme/macros.i", MACROS),
        ("src/acme/Uses.cls", USES),
        ("src/acme/methods.i", METHODS),
    ]
}

#[test]
fn an_include_file_is_an_item_with_what_it_reads_and_defines() {
    let model = model(&files());
    let include = &model.includes[0];
    assert_eq!(include.path, "src/acme/macros.i");
    assert_eq!(include.positional_arguments, [1, 2]);
    let label = &include.named_references[0];
    assert_eq!((label.name.as_str(), label.optional), ("Label", false));
    assert_eq!(include.named_references.len(), 1);
    let defines: Vec<_> = include
        .defines
        .iter()
        .map(|d| (d.name.as_str(), d.scope, d.place.line))
        .collect();
    assert_eq!(
        defines,
        [
            ("ACME-LIMIT", DefineScope::Global, 1),
            ("local", DefineScope::Scoped, 2),
        ]
    );
    assert_eq!(include.included_by, ["src/acme/Uses.cls"]);
    assert_eq!(model.units[1].kind, UnitKind::Include);
}

#[test]
fn a_member_from_an_include_has_its_place_in_the_include() {
    let model = model(&files());
    let uses = type_named(&model, "acme.Uses");
    let from = member(uses, "FromInclude");
    assert_eq!(at(&from.place), ("src/acme/methods.i", 1, 20));
    assert!(from.complete, "{:?}", from.incomplete);
    let label = member(uses, "mLabel");
    assert_eq!(at(&label.place), ("src/acme/macros.i", 4, 1));
}

#[test]
fn a_string_reads_each_argument_of_nested_and_following_references() {
    let model = model(&[(
        "src/a.i",
        "MESSAGE \"{b.i {1} {&inner} {&two words}} {&after} ~{&text} {2} {0} {c.i {3\".\n",
    )]);
    let include = &model.includes[0];
    assert_eq!(include.positional_arguments, [1, 2]);
    let names: Vec<_> = include
        .named_references
        .iter()
        .map(|r| r.name.as_str())
        .collect();
    assert_eq!(names, ["after", "inner"]);
}

#[test]
fn an_argument_with_a_default_is_listed_as_optional() {
    let source = "\
&IF DEFINED(size) = 0 &THEN
&SCOPED-DEFINE size 8
&ENDIF
&IF NOT DEFINED(Kind) &THEN
&IF OPSYS = \"UNIX\" &THEN
&SCOPED-DEFINE kind a
&ENDIF
&ENDIF
&IF DEFINED(guard) = 0 &THEN
&GLOBAL-DEFINE guard yes
&ENDIF
&IF DEFINED(own) <> 0 &THEN
&SCOPED-DEFINE own 1
&ENDIF
&IF DEFINED(other) = 0 &THEN
&ELSE
&SCOPED-DEFINE other 1
&ENDIF
&IF DEFINED(set) = 0 &THEN
&SCOPED-DEFINE set 1
&ENDIF
&SCOPED-DEFINE set 2
&IF DEFINED(first) = 0 &THEN
&SCOPED-DEFINE second 1
&ENDIF
MESSAGE {&size} {&kind} {&own} {&other} {&set} {&second} {&passed}.
";
    let model = model(&[("src/acme/defaults.i", source)]);
    let references: Vec<_> = model.includes[0]
        .named_references
        .iter()
        .map(|r| (r.name.as_str(), r.optional))
        .collect();
    assert_eq!(
        references,
        [("kind", true), ("passed", false), ("size", true)]
    );
}

#[test]
fn the_arguments_of_an_include_are_those_that_its_references_name() {
    let source = "\
{acme/other.i {1} {2}}
{&pre{3}}
MESSAGE \"{4} ~{5}\" {0}.
  &SCOPED-DEFINE n 1
&IF LENGTH(size) = 0 &THEN
&SCOPED-DEFINE size 8
&ENDIF
MESSAGE {&size}.
";
    let model = model(&[("src/acme/args.i", source)]);
    let include = &model.includes[0];
    assert_eq!(include.positional_arguments, [1, 2, 3, 4]);
    let references: Vec<_> = include
        .named_references
        .iter()
        .map(|r| (r.name.as_str(), r.optional))
        .collect();
    // `LENGTH` is not `DEFINED`, so the definition is no default.
    assert_eq!(references, []);
    assert_eq!(at(&include.defines[0].place), ("src/acme/args.i", 4, 3));
}

#[test]
fn only_defined_tells_that_a_definition_is_a_default() {
    let source = "\
&IF LENGTH(size) = 0 &THEN
&SCOPED-DEFINE other 8
&ENDIF
MESSAGE {&other} {&size}.
";
    let model = model(&[("src/acme/length.i", source)]);
    let references: Vec<_> = model.includes[0]
        .named_references
        .iter()
        .map(|r| r.name.as_str())
        .collect();
    assert_eq!(references, ["size"]);
}
