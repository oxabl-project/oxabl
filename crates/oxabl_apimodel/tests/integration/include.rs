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
    assert_eq!(include.named_references, ["Label"]);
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
