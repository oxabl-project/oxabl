//! Built-in Progress types through `oxabl check` (step 1 of
//! `docs/design/builtin-classes-steps.md`): a built-in type name is no
//! undefined symbol, a name that binds a built-in type for sure types the
//! variable that is declared with it (and a name that may bind a class that
//! oxabl did not look up does not), a class of the workspace and a built-in
//! class of the same name are told apart as the compiler tells them apart, and
//! the class lattice climbs the catalog. No member is read yet: every case
//! shows the type of a variable through the `LINT0004` finding of an
//! assignment, which writes the documented name of a built-in type. Each case
//! runs the built binary over a temporary workspace and reads the complete
//! list of findings of one code for one file.

use crate::common::builtin_classes_ws::{
    CONFIG, CONFIG_NO_SOURCES, Workspace, assert_findings, assert_lint0004, assert_program, check,
    errors_lint0004, errors_program, finding, lint0004_of, mismatch, types_program, types_rows,
};

// ---------------------------------------------------------------------------
// Names
// ---------------------------------------------------------------------------

const NAMES: &str = "USING Progress.Lang.*.\n\
    USING OpenEdge.Core.String.\n\
    DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oBare AS AppError NO-UNDO.\n\
    DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\n\
    DEFINE VARIABLE oShort AS String NO-UNDO.\n\
    oErr = NEW Progress.Lang.AppError().\n\
    oBare = NEW AppError(\"x\").\n\
    oStr = NEW OpenEdge.Core.String().\n\
    oShort = NEW String(\"y\").\n\
    MESSAGE oErr oBare oStr oShort.\n";

#[test]
fn a_built_in_type_name_is_no_undefined_symbol() {
    for config in [Some(CONFIG), Some(CONFIG_NO_SOURCES), None] {
        let ws = Workspace::new(config);
        ws.write("names.p", NAMES);
        let report = check(&ws, "names.p");
        assert_findings(&report, "LINT0001", vec![]);
    }
}

// ---------------------------------------------------------------------------
// Values of a built-in class: the lattice
// ---------------------------------------------------------------------------

#[test]
fn values_of_built_in_classes_meet_the_class_lattice() {
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "types.p",
        &types_program(),
        lint0004_of(&types_rows(), true),
    );
}

#[test]
fn values_of_built_in_classes_meet_the_class_lattice_with_no_search_path() {
    let ws = Workspace::new(Some(CONFIG_NO_SOURCES));
    assert_program(
        &ws,
        "types.p",
        &types_program(),
        lint0004_of(&types_rows(), false),
    );
}

#[test]
fn a_user_class_that_inherits_a_built_in_class_climbs_into_the_catalog() {
    let ws = Workspace::new(Some(CONFIG));
    assert_program(&ws, "errors.p", &errors_program(), errors_lint0004());
}

// ---------------------------------------------------------------------------
// A name that may be a class that oxabl did not look up
// ---------------------------------------------------------------------------

const UNSURE: &str = "USING acme.*.\n\
    USING Progress.Lang.*.\n\
    DEFINE VARIABLE oE AS AppError NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    i = oE.\n\
    MESSAGE oE i.\n";

const ACME_APP_ERROR: &str = "CLASS acme.AppError:\n\
    METHOD PUBLIC INTEGER GetMessage(INPUT p AS INTEGER):\n\
    RETURN p.\n\
    END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_bare_name_that_an_unread_import_may_supply_is_not_typed() {
    let one = |from: &str| vec![finding("i = oE.", mismatch(from, "INTEGER"), "i")];

    // With no search path, `acme.AppError` was not looked up: the name may bind it.
    let ws = Workspace::new(Some(CONFIG_NO_SOURCES));
    assert_program(&ws, "unsure.p", UNSURE, vec![]);

    // With a search path every earlier candidate was looked up and missed.
    let ws = Workspace::new(Some(CONFIG));
    assert_program(&ws, "unsure.p", UNSURE, one("Progress.Lang.AppError"));

    ws.write("acme/AppError.cls", ACME_APP_ERROR);
    assert_program(&ws, "unsure.p", UNSURE, one("acme.apperror"));
}

const SURE: &str = "USING Progress.Lang.*.\n\
    DEFINE VARIABLE oE AS AppError NO-UNDO.\n\
    DEFINE VARIABLE oQ AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    i = oE.\n\
    i = oQ.\n\
    MESSAGE oE oQ i.\n";

#[test]
fn a_sure_built_in_name_is_typed_with_no_search_path() {
    let want = vec![
        finding(
            "i = oE.",
            mismatch("Progress.Lang.AppError", "INTEGER"),
            "i",
        ),
        finding(
            "i = oQ.",
            mismatch("Progress.Lang.AppError", "INTEGER"),
            "i",
        ),
    ];
    for config in [Some(CONFIG_NO_SOURCES), None] {
        let ws = Workspace::new(config);
        assert_program(&ws, "sure.p", SURE, want.clone());
    }
}

// ---------------------------------------------------------------------------
// Facts the compiler settles (OpenEdge 12.8.9)
// ---------------------------------------------------------------------------

#[test]
fn a_workspace_copy_of_an_openedge_class_wins() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write(
        "OpenEdge/Core/String.cls",
        "CLASS OpenEdge.Core.String:\n\
         DEFINE PUBLIC PROPERTY Value AS CHARACTER NO-UNDO GET. SET.\n\
         END CLASS.\n",
    );
    assert_program(
        &ws,
        "copy.p",
        "DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         i = oStr.\n\
         MESSAGE oStr i.\n",
        vec![finding(
            "i = oStr.",
            mismatch("openedge.core.string", "INTEGER"),
            "i",
        )],
    );
}

const SHADOW: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    i = NEW Progress.Lang.AppError().\n\
    i = oErr.\n\
    MESSAGE oErr i.\n";

/// A workspace file `Progress/Lang/AppError.cls` on the include path does not
/// replace the built-in class: the type is the built-in class, with its documented name.
#[test]
fn a_workspace_file_with_a_progress_name_does_not_replace_the_built_in_class() {
    let shadow = "CLASS Progress.Lang.AppError:\n\
         DEFINE PUBLIC PROPERTY Extra AS INTEGER NO-UNDO GET. SET.\n\
         END CLASS.\n";
    let ws = Workspace::new(Some(CONFIG));
    ws.write("Progress/Lang/AppError.cls", shadow);
    assert_program(
        &ws,
        "shadow.p",
        SHADOW,
        vec![
            finding(
                "i = NEW Progress.Lang.AppError().",
                mismatch("Progress.Lang.AppError", "INTEGER"),
                "i",
            ),
            finding(
                "i = oErr.",
                mismatch("Progress.Lang.AppError", "INTEGER"),
                "i",
            ),
        ],
    );
}

const BARE: &str = "DEFINE VARIABLE oE AS AppError NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    i = oE.\n\
    MESSAGE oE i.\n";

/// A bare name with a class in the unnamed package and no `USING` binds the
/// workspace class; `USING Progress.Lang.*` binds the built-in class.
#[test]
fn an_unnamed_package_class_wins_a_bare_name_unless_the_import_names_progress_lang() {
    let one = |from: &str| vec![finding("i = oE.", mismatch(from, "INTEGER"), "i")];
    let ws = Workspace::new(Some(CONFIG));
    ws.write(
        "AppError.cls",
        "CLASS AppError:\n\
         METHOD PUBLIC INTEGER GetMessage(INPUT p AS INTEGER):\n\
         RETURN p.\n\
         END METHOD.\n\
         END CLASS.\n",
    );
    assert_program(&ws, "bare1.p", BARE, one("apperror"));
    assert_program(
        &ws,
        "bare2.p",
        &format!("USING Progress.Lang.*.\n{BARE}"),
        one("Progress.Lang.AppError"),
    );

    // With no workspace class the implicit `Progress.Lang` import supplies it.
    std::fs::remove_file(ws.path("AppError.cls")).unwrap();
    assert_program(&ws, "bare1.p", BARE, one("Progress.Lang.AppError"));
}

// ---------------------------------------------------------------------------
// Fail-closed cases
// ---------------------------------------------------------------------------

/// A type that the catalog does not hold whole gives no finding: its chain may leave the
/// catalog, so it may reach any class.
const CLOSED: &str = "DEFINE VARIABLE oForm AS Progress.Windows.Form NO-UNDO.\n\
    DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oList AS Progress.Collections.List<OpenEdge.Core.String> NO-UNDO.\n\
    oErr = oForm.\n\
    oList = oErr.\n\
    oErr = oList.\n\
    MESSAGE oForm oErr oList.\n";

#[test]
fn a_type_the_catalog_does_not_know_whole_gives_no_finding() {
    for config in [Some(CONFIG), Some(CONFIG_NO_SOURCES)] {
        let ws = Workspace::new(config);
        ws.write("closed.p", CLOSED);
        let report = check(&ws, "closed.p");
        assert_lint0004(&report, vec![]);
        assert_findings(&report, "LINT0001", vec![]);
    }
}

/// Uses of members that a type of the GUI for .NET client gets from its .NET base types, which
/// the catalog does not hold, and values that reach those base types.
const NET_MEMBERS: &str = "DEFINE VARIABLE oForm AS Progress.Windows.Form NO-UNDO.\n\
    DEFINE VARIABLE oMine AS MyForm NO-UNDO.\n\
    DEFINE VARIABLE oSource AS Progress.Data.BindingSource NO-UNDO.\n\
    DEFINE VARIABLE oControl AS System.Windows.Forms.Control NO-UNDO.\n\
    DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE iWide AS INTEGER NO-UNDO.\n\
    oForm = NEW Progress.Windows.Form().\n\
    oForm:Text = \"a\".\n\
    oForm:Show().\n\
    oForm:NotAMember(1, 2).\n\
    iWide = oForm:Width.\n\
    oMine = NEW MyForm().\n\
    oMine:Go().\n\
    oMine:ShowDialog().\n\
    oForm = oMine.\n\
    oControl = oForm.\n\
    oForm:Controls:Add(oControl).\n\
    oSource = NEW Progress.Data.BindingSource().\n\
    oSource:NotAMember = 3.\n\
    oErr = oSource.\n\
    iWide = Progress.Util.EnumHelper:NotAMember(1).\n\
    MESSAGE iWide oErr.\n";

const NET_SUBCLASS: &str = "CLASS MyForm INHERITS Progress.Windows.Form:\n\
    METHOD PUBLIC VOID Go():\n\
    THIS-OBJECT:Text = \"x\".\n\
    SUPER:NotAMember(1).\n\
    ResumeLayout(FALSE).\n\
    END METHOD.\n\
    END CLASS.\n";

#[test]
fn the_members_of_a_net_base_type_give_no_finding() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write("MyForm.cls", NET_SUBCLASS);
    ws.write("net.p", NET_MEMBERS);
    for file in ["net.p", "MyForm.cls"] {
        let report = check(&ws, file);
        assert_lint0004(&report, vec![]);
        assert_findings(&report, "LINT0001", vec![]);
        assert_findings(&report, "SEM0004", vec![]);
    }
}
