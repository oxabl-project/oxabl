//! Which declaration a `{...}` reference counts for, and where the place of a
//! declaration that a reference built is.

use oxabl_apimodel::{ApiModel, Member, Reason};

use super::*;

/// A branch that another compile can choose otherwise, and that declares
/// nothing.
const VARYING: &str = "&IF OPSYS = \"UNIX\" &THEN\n&SCOPED-DEFINE unix yes\n&ENDIF\n";

fn class(members: &str, includes: &[(&str, &str)]) -> ApiModel {
    let text = format!("CLASS acme.A:\n{members}END CLASS.\n");
    let mut files = vec![("src/acme/A.cls", text.as_str())];
    files.extend_from_slice(includes);
    model(&files)
}

fn reasons<'a>(model: &'a ApiModel, name: &str) -> &'a [Reason] {
    &member(type_named(model, "acme.A"), name).incomplete
}

fn the_member<'a>(model: &'a ApiModel, name: &str) -> &'a Member {
    member(type_named(model, "acme.A"), name)
}

#[test]
fn a_reference_after_the_period_is_not_part_of_the_declaration() {
    let model = class("DEFINE VARIABLE x AS INTEGER.{gone.i}\n", &[]);
    assert_eq!(reasons(&model, "x"), []);
    assert_eq!(
        type_named(&model, "acme.A").incomplete,
        [Reason::IncludeNotRead]
    );
}

#[test]
fn a_missed_include_counts_for_the_declaration_that_holds_it() {
    let model = class(
        "&GLOBAL-DEFINE none\n\
         &IF OPSYS = \"UNIX\" &THEN\n&GLOBAL-DEFINE maybe\n&ENDIF\n\
         DEFINE VARIABLE v AS INTEGER {&maybe}{&none}.\n\
         DEFINE VARIABLE w AS INTEGER.\n\
         DEFINE VARIABLE x AS INTEGER {gone.i}.\n\
         DEFINE VARIABLE y AS INTEGER {gone.i}.\n\
         DEFINE VARIABLE z AS INTEGER.\n",
        &[],
    );
    for (name, expected) in [
        ("v", &[Reason::PreprocessorReference][..]),
        ("w", &[][..]),
        ("x", &[Reason::IncludeNotRead][..]),
        ("y", &[Reason::IncludeNotRead][..]),
        ("z", &[][..]),
    ] {
        assert_eq!(reasons(&model, name), expected, "{name}");
    }
}

#[test]
fn an_empty_value_counts_only_when_another_compile_can_fill_it() {
    let model = class(
        "&GLOBAL-DEFINE none\n\
         &IF OPSYS = \"UNIX\" &THEN\n&GLOBAL-DEFINE maybe\n&ENDIF\n\
         DEFINE VARIABLE x AS INTEGER {&none}.\n\
         DEFINE VARIABLE y AS INTEGER {&maybe}.\n",
        &[],
    );
    assert_eq!(reasons(&model, "x"), []);
    assert_eq!(reasons(&model, "y"), [Reason::PreprocessorReference]);
}

#[test]
fn an_undefined_name_after_a_period_can_hold_a_declaration() {
    let model = class(
        "&IF OPSYS = \"UNIX\" &THEN\n&GLOBAL-DEFINE maybe\n&ENDIF\n\
         DEFINE VARIABLE x AS INTEGER.{&{&maybe}more}\nDEFINE VARIABLE y AS INTEGER.\n",
        &[],
    );
    let item = type_named(&model, "acme.A");
    assert_eq!(item.incomplete, [Reason::UndefinedReference]);
}

#[test]
fn an_include_before_a_declaration_is_no_part_of_it() {
    let include = format!("{VARYING}DEFINE VARIABLE y AS INTEGER.\n");
    let model = class(
        "{acme/os.i}DEFINE VARIABLE x AS INTEGER.\n",
        &[("src/acme/os.i", &include)],
    );
    assert_eq!(reasons(&model, "x"), []);
    assert_eq!(reasons(&model, "y"), []);
}

#[test]
fn an_include_that_gives_only_modifiers_leaves_the_name_certain() {
    let include = format!("{VARYING}NEW SHARED VARIABLE\n");
    let model = model(&[
        ("src/a.p", "DEFINE {acme/scope.i}x AS INTEGER.\n"),
        ("src/acme/scope.i", &include),
    ]);
    let item = program(&model, "src/a.p");
    assert_eq!(item.incomplete, []);
    let names: Vec<_> = item.shared.iter().map(|s| s.name.as_str()).collect();
    assert_eq!(names, ["x"]);
}

#[test]
fn a_name_from_an_include_that_can_differ_is_reported() {
    let include = format!("{VARYING}DEFINE VARIABLE x AS");
    let model = class("{acme/head.i} INTEGER.\n", &[("src/acme/head.i", &include)]);
    assert_eq!(reasons(&model, "x"), [Reason::PreprocessorReference]);
}

#[test]
fn a_value_inside_an_include_that_can_differ_is_reported() {
    let model = class(
        "&IF OPSYS = \"UNIX\" &THEN\n&GLOBAL-DEFINE two VARIABLE x\n\
         &ELSE\n&GLOBAL-DEFINE two VARIABLE y\n&ENDIF\n{acme/two.i}\n",
        &[("src/acme/two.i", "DEFINE {&two} AS INTEGER.\n")],
    );
    let item = type_named(&model, "acme.A");
    let [only] = item.members.as_slice() else {
        panic!("{:?}", item.members);
    };
    assert_eq!(only.incomplete, [Reason::PreprocessorReference]);
}

#[test]
fn a_name_from_a_value_has_the_place_of_the_declaration() {
    let model = class(
        "  &SCOPED-DEFINE decl VARIABLE x\n  DEFINE {&decl} AS INTEGER.\n",
        &[],
    );
    assert_eq!(at(&the_member(&model, "x").place), ("src/acme/A.cls", 3, 3));
}

#[test]
fn a_declaration_that_a_value_gives_whole_has_the_place_of_the_reference() {
    let model = class(
        "  &SCOPED-DEFINE line DEFINE VARIABLE x AS INTEGER.\n  MESSAGE 1. {&line}\n",
        &[],
    );
    assert_eq!(
        at(&the_member(&model, "x").place),
        ("src/acme/A.cls", 3, 14)
    );
}

#[test]
fn a_reference_in_a_string_is_expanded() {
    let model = model(&[(
        "a.p",
        "DEFINE TEMP-TABLE ttA FIELD a AS CHARACTER INITIAL \"x{&none}y\".\n",
    )]);
    let table = program(&model, "a.p").data[0].table.as_deref();
    let initial = table.map(|t| t.fields[0].initial.clone());
    assert_eq!(initial, Some(vec!["xy".to_string()]));
}

#[test]
fn a_branch_after_a_declaration_is_not_around_it() {
    let model = class(
        "DEFINE VARIABLE x AS INTEGER.&IF OPSYS = \"UNIX\" &THEN\n\
         DEFINE VARIABLE y AS INTEGER.\n&ENDIF\n",
        &[],
    );
    assert_eq!(reasons(&model, "x"), []);
}

#[test]
fn an_include_is_included_by_the_file_that_names_it() {
    let model = class(
        "{acme/outer.i}\n",
        &[
            ("src/acme/outer.i", "{acme/inner.i}"),
            ("src/acme/inner.i", "DEFINE VARIABLE x AS INTEGER.\n"),
        ],
    );
    let inner = &model.includes[0];
    assert_eq!(inner.path, "src/acme/inner.i");
    assert_eq!(inner.included_by, ["src/acme/outer.i"]);
}

#[test]
fn an_include_over_the_expansion_limit_is_not_read() {
    let big = " ".repeat(33 * 1024 * 1024);
    let model = model(&[("a.p", "{big.i}"), ("src/big.i", &big)]);
    assert_eq!(program(&model, "a.p").incomplete, [Reason::IncludeNotRead]);
}

#[test]
fn a_value_that_gives_one_modifier_leaves_the_name_certain() {
    for after in [" ", "/* glued */ "] {
        let text = format!(
            "&IF OPSYS = \"UNIX\" &THEN\n&GLOBAL-DEFINE scope SHARED\n\
             &ELSE\n&GLOBAL-DEFINE scope NEW SHARED\n&ENDIF\n\
             DEFINE {{&scope}}{after}VARIABLE x AS INTEGER.\n"
        );
        let model = model(&[("a.p", &text)]);
        let item = program(&model, "a.p");
        assert_eq!(item.incomplete, [], "{after}");
        assert_eq!(item.shared[0].incomplete, [], "{after}");
    }
}

#[test]
fn a_value_that_can_differ_counts_behind_other_text_of_its_include() {
    let include = "MESSAGE 1.\nDEFINE VARIABLE x AS {&type}.\n";
    let model = class(
        "&IF OPSYS = \"UNIX\" &THEN\n&GLOBAL-DEFINE type INTEGER\n\
         &ELSE\n&GLOBAL-DEFINE type INT64\n&ENDIF\n{acme/two.i}\n",
        &[("src/acme/two.i", include)],
    );
    assert_eq!(reasons(&model, "x"), [Reason::PreprocessorReference]);
}

#[test]
fn an_include_named_in_an_argument_is_included_by_the_file_that_wrote_it() {
    let model = class(
        "{acme/outer.i {acme/inner.i}}\n",
        &[
            ("src/acme/outer.i", "{1}"),
            ("src/acme/inner.i", "DEFINE VARIABLE x AS INTEGER.\n"),
        ],
    );
    let inner = model.includes.iter().find(|i| i.path == "src/acme/inner.i");
    let by = inner.map(|i| i.included_by.clone());
    assert_eq!(by, Some(vec!["src/acme/A.cls".to_string()]));
}
