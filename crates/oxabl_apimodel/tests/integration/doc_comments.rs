//! The doc comments of each item: where they are read from, their parts, their
//! links and their findings.

use oxabl_apimodel::{ApiModel, Doc, DocLink, FindingKind};

use crate::{member, model, program, routine, type_named};

/// A class `acme.Order` in `src/acme/Order.cls` with `members` as its body.
fn class_of(members: &str) -> ApiModel {
    let text = format!("CLASS acme.Order:\n{members}\nEND CLASS.\n");
    model(&[("src/acme/Order.cls", &text)])
}

fn doc(doc: &Option<Box<Doc>>) -> &Doc {
    doc.as_deref().unwrap_or_else(|| panic!("no doc"))
}

fn summary(model: &ApiModel, name: &str) -> Option<String> {
    let item = type_named(model, "acme.Order");
    let member = member(item, name);
    member.doc.as_ref().and_then(|d| d.summary.clone())
}

fn method(before: &str, name: &str) -> String {
    format!("{before}\n  METHOD PUBLIC VOID {name}():\n  END METHOD.\n")
}

#[test]
fn each_form_before_a_method_is_read() {
    let forms = [
        "  /// Saves it.",
        "  /** Saves it. */",
        "  /*- Saves it. -*/",
        "  /* Saves it. */",
        "  /**\n   * Saves it.\n   */",
        "  /*------------------------------------------------------------------------------\n   Purpose: Saves it.\n   Notes:\n  ------------------------------------------------------------------------------*/",
    ];
    for (at, form) in forms.iter().enumerate() {
        let model = class_of(&method(form, "Save"));
        assert_eq!(
            summary(&model, "Save").as_deref(),
            Some("Saves it."),
            "form {at}"
        );
    }
}

#[test]
fn the_raw_comment_keeps_its_delimiters() {
    let model = class_of(&method("  /// One.\n  /// Two.", "Save"));
    let item = type_named(&model, "acme.Order");
    let save = doc(&member(item, "Save").doc);
    assert_eq!(save.raw.as_deref(), Some("/// One.\n/// Two."));
    assert_eq!(save.summary.as_deref(), Some("One.\nTwo."));
}

#[test]
fn annotations_may_stand_between_the_comment_and_the_declaration() {
    let model = class_of(
        &[
            method("  /** Above. */\n  @First.\n  @Second(a=\"1\").", "Save"),
            method("  @Third.\n  /** Below. */", "Load"),
        ]
        .concat(),
    );
    assert_eq!(summary(&model, "Save").as_deref(), Some("Above."));
    assert_eq!(summary(&model, "Load").as_deref(), Some("Below."));
}

#[test]
fn a_comment_that_is_not_directly_before_documents_nothing() {
    let model = class_of(
        &[
            method("  /* A section of the file. */\n", "AfterBlank"),
            method(
                "  /* ************  Definitions  ************ */",
                "AfterDivider",
            ),
            method("  /* _UIB-CODE-BLOCK-END */", "AfterMarker"),
            "  DEFINE PUBLIC VARIABLE a AS INTEGER NO-UNDO. /* about a */\n".to_string(),
            method("", "AfterTrailing"),
            method("  // not a doc form", "AfterLine"),
            method("  /** Marked, after a blank line. */\n", "Marked"),
        ]
        .concat(),
    );
    for name in [
        "AfterBlank",
        "AfterDivider",
        "AfterMarker",
        "AfterTrailing",
        "AfterLine",
    ] {
        assert_eq!(summary(&model, name), None, "{name}");
    }
    assert_eq!(
        summary(&model, "Marked").as_deref(),
        Some("Marked, after a blank line.")
    );
}

#[test]
fn a_blank_line_ends_a_run_of_line_comments() {
    let model = class_of(&method("  /// Other.\n\n  /// This one.", "Save"));
    assert_eq!(summary(&model, "Save").as_deref(), Some("This one."));
}

#[test]
fn a_trailing_comment_belongs_to_a_field_a_property_or_a_parameter() {
    let model = class_of(
        "  DEFINE TEMP-TABLE tt\n    FIELD qty AS INTEGER /** Quantity on hand. */\n    FIELD sku AS CHARACTER // Stock code.\n    FIELD a AS INTEGER FIELD b AS INTEGER /* Of b. */\n    /** Before c. */\n    FIELD c AS INTEGER\n    FIELD d AS INTEGER. /* Of d. */\n\
         \n  DEFINE PUBLIC PROPERTY Name AS CHARACTER NO-UNDO GET. SET. /** The name. */\n\
         \n  DEFINE PUBLIC PROPERTY Code AS CHARACTER NO-UNDO /** The code. */\n    GET.\n    SET.\n\
         \n  METHOD PUBLIC VOID Save(INPUT x AS INTEGER, /* Of x. */\n                          INPUT y AS INTEGER /* Of y. */):\n  END METHOD.\n\
         \n  METHOD PUBLIC VOID Load(INPUT x AS INTEGER, INPUT y AS INTEGER): /* In the body. */\n  END METHOD.\n",
    );
    let item = type_named(&model, "acme.Order");
    let table = member(item, "tt")
        .table
        .as_deref()
        .unwrap_or_else(|| panic!("no table"));
    let fields: Vec<(&str, Option<&str>)> = table
        .fields
        .iter()
        .map(|f| {
            (
                f.name.as_str(),
                f.doc.as_ref().and_then(|d| d.summary.as_deref()),
            )
        })
        .collect();
    assert_eq!(
        fields,
        [
            ("qty", Some("Quantity on hand.")),
            ("sku", Some("Stock code.")),
            ("a", None),
            ("b", Some("Of b.")),
            ("c", Some("Before c.")),
            ("d", Some("Of d.")),
        ]
    );
    assert_eq!(summary(&model, "Name").as_deref(), Some("The name."));
    assert_eq!(summary(&model, "Code").as_deref(), Some("The code."));
    let of = |name: &str| -> Vec<Option<String>> {
        let parameters = &member(item, name).parameters;
        parameters
            .iter()
            .map(|p| p.doc.as_ref().and_then(|d| d.summary.clone()))
            .collect()
    };
    assert_eq!(
        of("Save"),
        [Some("Of x.".to_string()), Some("Of y.".to_string())]
    );
    assert_eq!(of("Load"), [None, None]);
    assert_eq!(summary(&model, "Load").as_deref(), Some("In the body."));
}

#[test]
fn the_first_comment_of_a_body_documents_the_routine() {
    let text = "PROCEDURE enable_UI :\n\
        /*------------------------------------------------------------------------------\n\
        \x20 Purpose:     Enable the screen\n\
        \x20 Parameters:  <none>\n\
        \x20 Notes:       Here we enable\n\
        \x20              each widget.\n\
        ------------------------------------------------------------------------------*/\n\
        \x20 DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
        END PROCEDURE.\n\n\
        FUNCTION price RETURNS DECIMAL (INPUT code AS CHARACTER /* The item. */):\n\
        \x20 /* Looks up the price. */\n\
        \x20 RETURN 0.\n\
        END FUNCTION.\n\n\
        PROCEDURE second:\n\
        \x20 MESSAGE 1.\n\
        \x20 /* Not a doc. */\n\
        END PROCEDURE.\n\n\
        /* a heading */\n\
        PROCEDURE third:\n\
        \x20 /*** Purpose: The header wins. ***/\n\
        END PROCEDURE.\n";
    let model = model(&[("src/ui.p", text)]);
    let item = program(&model, "src/ui.p");
    let enable = doc(&routine(item, "enable_UI").doc);
    assert_eq!(enable.summary.as_deref(), Some("Enable the screen"));
    assert_eq!(
        enable.body.as_deref(),
        Some("Enable the screen\n\nNotes: Here we enable\neach widget.")
    );
    let price = routine(item, "price");
    assert_eq!(
        doc(&price.doc).summary.as_deref(),
        Some("Looks up the price.")
    );
    assert_eq!(
        doc(&price.parameters[0].doc).summary.as_deref(),
        Some("The item.")
    );
    assert_eq!(routine(item, "second").doc, None);
    let third = doc(&routine(item, "third").doc);
    assert_eq!(third.summary.as_deref(), Some("The header wins."));
}

#[test]
fn a_method_without_a_body_takes_no_comment_after_it() {
    let text = "INTERFACE acme.Saves:\n  METHOD PUBLIC VOID Save().\n  /* Of Load. */\n  METHOD PUBLIC VOID Load().\nEND INTERFACE.\n";
    let model = model(&[("src/acme/Saves.cls", text)]);
    let item = type_named(&model, "acme.Saves");
    assert_eq!(member(item, "Save").doc, None);
    assert_eq!(
        doc(&member(item, "Load").doc).summary.as_deref(),
        Some("Of Load.")
    );
}

#[test]
fn an_empty_template_is_no_doc() {
    let template = "  /*------------------------------------------------------------------------------\n   Purpose:\n   Parameters:  <none>\n   Notes:\n  ------------------------------------------------------------------------------*/";
    let model = class_of(&method(template, "Save"));
    assert_eq!(member(type_named(&model, "acme.Order"), "Save").doc, None);
}

#[test]
fn tags_are_read_into_their_parts() {
    let comment = "  /**\n   * Saves the order.\n   *\n   * More of it.\n   *\n   * @param INPUT pcName the name\n   *        of the order\n   * @param piQty: - how many\n   * @return TRUE when saved\n   * @throws acme.SaveError when it cannot\n   * @deprecated Use Store.\n   * @author somebody\n   */";
    let members = format!(
        "{comment}\n  METHOD PUBLIC LOGICAL Save(INPUT pcName AS CHARACTER, INPUT piQty AS INTEGER):\n  END METHOD.\n"
    );
    let model = class_of(&members);
    let save = doc(&member(type_named(&model, "acme.Order"), "Save").doc);
    assert_eq!(save.summary.as_deref(), Some("Saves the order."));
    assert_eq!(
        save.body.as_deref(),
        Some("Saves the order.\n\nMore of it.")
    );
    let params: Vec<(&str, &str)> = save
        .params
        .iter()
        .map(|p| (p.name.as_str(), p.text.as_str()))
        .collect();
    assert_eq!(
        params,
        [("pcName", "the name\nof the order"), ("piQty", "how many")]
    );
    assert_eq!(save.returns.as_deref(), Some("TRUE when saved"));
    assert_eq!(save.throws[0].ty, "acme.SaveError");
    assert_eq!(save.throws[0].text, "when it cannot");
    let deprecated = save
        .deprecated
        .as_ref()
        .unwrap_or_else(|| panic!("not deprecated"));
    assert_eq!(deprecated.message.as_deref(), Some("Use Store."));
    assert_eq!(save.tags[0].name, "author");
    assert_eq!(save.tags[0].text, "somebody");
    assert_eq!(save.findings, []);
}

#[test]
fn a_tag_in_a_code_block_is_code() {
    let comment =
        "  /// Use it so:\n  ///\n  /// ```abl\n  /// @Deprecated.\n  ///     RUN x.\n  /// ```";
    let model = class_of(&method(comment, "Save"));
    let save = doc(&member(type_named(&model, "acme.Order"), "Save").doc);
    assert_eq!(
        save.body.as_deref(),
        Some("Use it so:\n\n```abl\n@Deprecated.\n    RUN x.\n```")
    );
    assert_eq!(save.summary.as_deref(), Some("Use it so:"));
    assert_eq!(save.tags, []);
}

#[test]
fn the_deprecated_annotation_is_a_deprecation() {
    let model = class_of(
        &[
            method(
                "  @Deprecated(since=\"2.0\", message=\"Use Store.\").",
                "Save",
            ),
            method("  /** Loads. @x */\n  @deprecated.", "Load"),
        ]
        .concat(),
    );
    let item = type_named(&model, "acme.Order");
    let save = doc(&member(item, "Save").doc);
    let deprecated = save
        .deprecated
        .as_ref()
        .unwrap_or_else(|| panic!("not deprecated"));
    assert_eq!(deprecated.since.as_deref(), Some("2.0"));
    assert_eq!(deprecated.message.as_deref(), Some("Use Store."));
    assert_eq!(save.raw, None);
    let load = doc(&member(item, "Load").doc);
    assert!(load.deprecated.is_some());
    assert_eq!(load.summary.as_deref(), Some("Loads. @x"));
}

#[test]
fn a_param_or_return_that_cannot_be_true_is_a_finding() {
    let members = "  /**\n   * @param pcName the name\n   * @param pcOther no such\n   * @return nothing\n   */\n  METHOD PUBLIC VOID Save(INPUT pcname AS CHARACTER):\n  END METHOD.\n\n  /** @return the count */\n  METHOD PUBLIC INTEGER Count():\n  END METHOD.\n\n  /** @param x none */\n  DEFINE PUBLIC VARIABLE v AS INTEGER NO-UNDO.\n";
    let model = class_of(members);
    let item = type_named(&model, "acme.Order");
    let findings = |name: &str| -> Vec<(FindingKind, Option<String>)> {
        doc(&member(item, name).doc)
            .findings
            .iter()
            .map(|f| (f.kind, f.name.clone()))
            .collect()
    };
    assert_eq!(
        findings("Save"),
        [
            (FindingKind::UnknownParam, Some("pcOther".to_string())),
            (FindingKind::ReturnOnVoid, None),
        ]
    );
    assert_eq!(findings("Count"), []);
    assert_eq!(
        findings("v"),
        [(FindingKind::UnknownParam, Some("x".to_string()))]
    );
}

/// (text, type, member) of each link.
fn links(doc: &Doc) -> Vec<(&str, Option<&str>, Option<&str>)> {
    doc.links
        .iter()
        .map(|l: &DocLink| (l.text.as_str(), l.ty.as_deref(), l.member.as_deref()))
        .collect()
}

fn unresolved(doc: &Doc) -> Vec<&str> {
    doc.findings
        .iter()
        .filter(|f| f.kind == FindingKind::UnresolvedLink)
        .filter_map(|f| f.name.as_deref())
        .collect()
}

#[test]
fn links_resolve_to_types_and_members() {
    let base = "CLASS acme.Base:\n  METHOD PUBLIC VOID Store():\n  END METHOD.\nEND CLASS.\n";
    let other =
        "CLASS acme.util.Money:\n  METHOD PUBLIC VOID Round():\n  END METHOD.\nEND CLASS.\n";
    let order = "USING acme.util.Money.\n\n\
        /// [save], [Store()], [Order], [`Money`], [acme.Base], [money:round],\n\
        /// [Money#Round], {@link Money#Round the rounding}, [Order:store],\n\
        /// [the base][acme.Base].\n\
        CLASS acme.Order INHERITS acme.Base:\n\
        \x20 METHOD PUBLIC VOID Save():\n\
        \x20 END METHOD.\n\
        END CLASS.\n";
    let model = model(&[
        ("src/acme/Order.cls", order),
        ("src/acme/Base.cls", base),
        ("src/acme/util/Money.cls", other),
    ]);
    let class = doc(&type_named(&model, "acme.Order").doc);
    assert_eq!(
        links(class),
        [
            ("save", Some("acme.Order"), Some("Save")),
            ("Store()", Some("acme.Base"), Some("Store")),
            ("Order", Some("acme.Order"), None),
            ("`Money`", Some("acme.util.Money"), None),
            ("acme.Base", Some("acme.Base"), None),
            ("money:round", Some("acme.util.Money"), Some("Round")),
            ("Money#Round", Some("acme.util.Money"), Some("Round")),
            ("Order:store", Some("acme.Base"), Some("Store")),
        ]
    );
    assert_eq!(unresolved(class), [""; 0]);
}

#[test]
fn a_link_that_the_model_knows_to_be_broken_is_a_finding() {
    let order = "CLASS acme.Order:\n\
        \x20 /// [Missing], [Order:missing], [acme.Gone:x] and values[i] are not\n\
        \x20 /// the same as [a phrase] or `[code]`.\n\
        \x20 METHOD PUBLIC VOID Save():\n\
        \x20 END METHOD.\n\
        \x20 /* [Missing] and [Save] in an old comment. */\n\
        \x20 METHOD PUBLIC VOID Load():\n\
        \x20 END METHOD.\n\
        END CLASS.\n";
    let model = model(&[("src/acme/Order.cls", order)]);
    let item = type_named(&model, "acme.Order");
    let save = doc(&member(item, "Save").doc);
    assert_eq!(
        unresolved(save),
        ["Missing", "Order:missing", "acme.Gone:x"]
    );
    assert_eq!(
        links(save),
        [
            ("Missing", None, None),
            ("Order:missing", Some("acme.Order"), None),
            ("acme.Gone:x", None, None),
        ]
    );
    let load = doc(&member(item, "Load").doc);
    assert_eq!(unresolved(load), [""; 0]);
    assert_eq!(links(load), [("Save", Some("acme.Order"), Some("Save"))]);
}

#[test]
fn a_member_that_the_model_cannot_see_is_no_finding() {
    let order = "CLASS acme.Order INHERITS vendor.Outside:\n\
        \x20 /// [Missing] and [Order:missing] may come from the parent.\n\
        \x20 METHOD PUBLIC VOID Save():\n\
        \x20 END METHOD.\n\
        END CLASS.\n";
    let model = model(&[("src/acme/Order.cls", order)]);
    let save = doc(&member(type_named(&model, "acme.Order"), "Save").doc);
    assert_eq!(unresolved(save), [""; 0]);
    assert_eq!(
        links(save),
        [
            ("Missing", None, None),
            ("Order:missing", Some("acme.Order"), None),
        ]
    );
}

#[test]
fn a_program_link_names_a_routine() {
    let text = "/** Calls [Helper] and [gone]. */\nPROCEDURE main:\nEND PROCEDURE.\nPROCEDURE helper:\nEND PROCEDURE.\n";
    let model = model(&[("src/run.p", text)]);
    let main = doc(&routine(program(&model, "src/run.p"), "main").doc);
    assert_eq!(
        links(main),
        [("Helper", None, Some("helper")), ("gone", None, None)]
    );
    assert_eq!(unresolved(main), ["gone"]);
}

#[test]
fn the_file_header_documents_a_program_a_type_and_an_include() {
    let program_text = "&ANALYZE-SUSPEND _VERSION-NUMBER AB_v9r12\n&ANALYZE-RESUME\n\
        /*------------------------------------------------------------------------\n\
        \x20   File        : run.p\n\
        \x20   Purpose     : Run the report\n\
        \x20   Author(s)   : somebody\n\
        \x20 ----------------------------------------------------------------------*/\n\
        DEFINE NEW SHARED VARIABLE g AS INTEGER NO-UNDO.\n";
    let class_text =
        "/* Holds an order. */\n\nUSING acme.util.*.\n\nCLASS acme.Order:\nEND CLASS.\n";
    let include_text = "/** Shared counters. */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\n";
    let used = "{header.i}\nDEFINE VARIABLE x AS INTEGER NO-UNDO.\n";
    let model = model(&[
        ("src/run.p", program_text),
        ("src/acme/Order.cls", class_text),
        ("src/count.i", include_text),
        ("src/used.p", used),
        ("src/header.i", "/* Of the include. */\n\n"),
    ]);
    let run = program(&model, "src/run.p");
    assert_eq!(doc(&run.doc).summary.as_deref(), Some("Run the report"));
    assert_eq!(doc(&run.doc).tags[0].name, "author");
    assert_eq!(run.shared[0].doc, None);
    let order = type_named(&model, "acme.Order");
    assert_eq!(doc(&order.doc).summary.as_deref(), Some("Holds an order."));
    assert_eq!(program(&model, "src/used.p").doc, None);
    let include = |path: &str| {
        let found = model.includes.iter().find(|i| i.path == path);
        doc(&found.unwrap_or_else(|| panic!("no include {path}")).doc)
            .summary
            .clone()
    };
    assert_eq!(include("src/count.i").as_deref(), Some("Shared counters."));
    assert_eq!(include("src/header.i").as_deref(), Some("Of the include."));
}

#[test]
fn a_comment_of_the_first_declaration_is_not_the_header_of_the_program() {
    let text = "/* The count. */\nDEFINE NEW SHARED VARIABLE g AS INTEGER NO-UNDO.\n";
    let model = model(&[("src/run.p", text)]);
    let run = program(&model, "src/run.p");
    assert_eq!(run.doc, None);
    assert_eq!(
        doc(&run.shared[0].doc).summary.as_deref(),
        Some("The count.")
    );
}

#[test]
fn enums_shared_definitions_and_data_have_docs() {
    let color = "/** A color. */\nENUM acme.Color:\n  DEFINE ENUM\n    /** Like blood. */\n    Red\n    Green.\nEND ENUM.\n";
    let run = "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n\n/** The rows. */\nDEFINE TEMP-TABLE tt FIELD f AS INTEGER.\n\n/** The set. */\nDEFINE NEW SHARED DATASET ds FOR tt.\n";
    let model = model(&[("src/acme/Color.cls", color), ("src/run.p", run)]);
    let item = type_named(&model, "acme.Color");
    assert_eq!(doc(&item.doc).summary.as_deref(), Some("A color."));
    assert_eq!(
        doc(&item.values[0].doc).summary.as_deref(),
        Some("Like blood.")
    );
    assert_eq!(item.values[1].doc, None);
    let run = program(&model, "src/run.p");
    assert_eq!(doc(&run.data[0].doc).summary.as_deref(), Some("The rows."));
    assert_eq!(doc(&run.shared[0].doc).summary.as_deref(), Some("The set."));
    assert_eq!(doc(&run.data[1].doc).summary.as_deref(), Some("The set."));
}

#[test]
fn carriage_returns_change_nothing() {
    let unix = "CLASS acme.Order:\n  /**\n   * One.\n   *\n   * @param x two\n   */\n  METHOD PUBLIC VOID Save(INPUT x AS INTEGER):\n  END METHOD.\n  /// Three.\n  /// Four.\n  METHOD PUBLIC VOID Load():\n  END METHOD.\nEND CLASS.\n";
    let windows = unix.replace('\n', "\r\n");
    let of = |text: &str| {
        let model = model(&[("src/acme/Order.cls", text)]);
        let item = type_named(&model, "acme.Order");
        item.members
            .iter()
            .map(|m| m.doc.clone())
            .collect::<Vec<_>>()
    };
    assert_eq!(of(unix), of(&windows));
}

#[test]
fn a_very_long_comment_is_not_read() {
    let long = format!("  /** {} [x] */", "word ".repeat(20_000));
    let model = class_of(&method(&long, "Save"));
    let save = doc(&member(type_named(&model, "acme.Order"), "Save").doc);
    assert_eq!(save.findings[0].kind, FindingKind::TooLong);
    assert_eq!(save.raw, None);
    assert_eq!(save.summary, None);
}

#[test]
fn a_comment_with_many_links_keeps_a_bounded_number() {
    let many: String = (0..2_000).map(|i| format!("[n{i}] ")).collect();
    let model = class_of(&method(&format!("  /** {many} */"), "Save"));
    let save = doc(&member(type_named(&model, "acme.Order"), "Save").doc);
    assert_eq!(save.links.len(), 256);
}

#[test]
fn a_comment_of_an_include_documents_only_what_the_include_declares() {
    let order = "CLASS acme.Order:\n{acme/parts.i}\n  METHOD PUBLIC VOID Save():\n  END METHOD.\nEND CLASS.\n";
    let parts = "  /* Of Load. */\n  METHOD PUBLIC VOID Load():\n  END METHOD.\n  /* The last words of the include. */";
    let model = model(&[("src/acme/Order.cls", order), ("src/acme/parts.i", parts)]);
    assert_eq!(summary(&model, "Load").as_deref(), Some("Of Load."));
    assert_eq!(summary(&model, "Save"), None);
}

#[test]
fn the_comment_of_a_procedure_is_not_that_of_its_first_parameter() {
    let text = "PROCEDURE main:\n  /* Saves all. */\n  DEFINE INPUT PARAMETER a AS INTEGER NO-UNDO.\n  /* Of b. */\n  DEFINE INPUT PARAMETER b AS INTEGER NO-UNDO.\nEND PROCEDURE.\n";
    let model = model(&[("src/run.p", text)]);
    let main = routine(program(&model, "src/run.p"), "main");
    assert_eq!(doc(&main.doc).summary.as_deref(), Some("Saves all."));
    assert_eq!(main.parameters[0].doc, None);
    assert_eq!(
        doc(&main.parameters[1].doc).summary.as_deref(),
        Some("Of b.")
    );
}

#[test]
fn a_field_of_like_keeps_its_doc_unless_it_has_its_own() {
    let text = "DEFINE TEMP-TABLE a\n  FIELD qty AS INTEGER /* How many. */\n  .\n\nDEFINE TEMP-TABLE b LIKE a\n  FIELD more LIKE a.qty\n  FIELD less LIKE a.qty /* How few. */\n  .\n";
    let model = model(&[("src/run.p", text)]);
    let run = program(&model, "src/run.p");
    let table = run.data[1]
        .table
        .as_deref()
        .unwrap_or_else(|| panic!("no table"));
    let fields: Vec<Option<&str>> = table
        .fields
        .iter()
        .map(|f| f.doc.as_ref().and_then(|d| d.summary.as_deref()))
        .collect();
    assert_eq!(
        fields,
        [Some("How many."), Some("How many."), Some("How few.")]
    );
}

#[test]
fn a_comment_above_a_preprocessor_directive_is_not_of_what_follows_it() {
    let parts = "/** The state. */\n&IF DEFINED(x) = 0 &THEN\n&SCOPED-DEFINE x 1\n&ENDIF\n  DEFINE PUBLIC VARIABLE v AS INTEGER NO-UNDO INITIAL {&x}.\n";
    let order = "CLASS acme.Order:\n{acme/parts.i}\n  /** The limit. */\n  &SCOPED-DEFINE limit 3\n  DEFINE PUBLIC VARIABLE w AS INTEGER NO-UNDO INITIAL {&limit}.\n  /** Of u. */\n  DEFINE PUBLIC VARIABLE u AS INTEGER NO-UNDO.\nEND CLASS.\n";
    let model = model(&[("src/acme/Order.cls", order), ("src/acme/parts.i", parts)]);
    assert_eq!(summary(&model, "v"), None);
    assert_eq!(summary(&model, "w"), None);
    assert_eq!(summary(&model, "u").as_deref(), Some("Of u."));
}

#[test]
fn block_comments_on_following_lines_are_one_comment() {
    let text = "/*********************/\n/* Saves an order. */\n/*********************/\n/* Added by a change. */\n/*********************/\n\nPROCEDURE plain:\nEND PROCEDURE.\n\n/***********************/\n/*** Loads orders. ***/\n/***********************/\nPROCEDURE load:\nEND PROCEDURE.\n\n/* Not of count. */\n\n/* Counts them. */\n/** The count. */\nPROCEDURE count:\nEND PROCEDURE.\n\nPROCEDURE inner:\n  /* Drops them, */\n  /* all of them. */\n  MESSAGE 1.\nEND PROCEDURE.\n";
    let model = model(&[("src/run.p", text)]);
    let run = program(&model, "src/run.p");
    let header = doc(&run.doc);
    assert_eq!(header.summary.as_deref(), Some("Saves an order."));
    assert_eq!(
        header.body.as_deref(),
        Some("Saves an order.\n\nAdded by a change.")
    );
    assert_eq!(routine(run, "plain").doc, None);
    let said = |name: &str| doc(&routine(run, name).doc).summary.clone();
    assert_eq!(said("load").as_deref(), Some("Loads orders."));
    assert_eq!(said("count").as_deref(), Some("The count."));
    assert_eq!(said("inner").as_deref(), Some("Drops them,\nall of them."));
}

#[test]
fn a_comment_without_a_word_is_no_doc() {
    let text = "/* 112233 */\n\nFUNCTION a RETURNS INTEGER ():\nEND FUNCTION.\n\n/*** vv 112233 vv ***/\nFUNCTION b RETURNS INTEGER ():\nEND FUNCTION.\n\n/* Id. */\nFUNCTION c RETURNS INTEGER ():\nEND FUNCTION.\n\n/** 42 */\nFUNCTION d RETURNS INTEGER ():\nEND FUNCTION.\n";
    let model = model(&[("src/run.p", text)]);
    let run = program(&model, "src/run.p");
    assert_eq!(run.doc, None);
    assert_eq!(routine(run, "a").doc, None);
    assert_eq!(routine(run, "b").doc, None);
    assert_eq!(doc(&routine(run, "c").doc).summary.as_deref(), Some("Id."));
    assert_eq!(doc(&routine(run, "d").doc).summary.as_deref(), Some("42"));
}

#[test]
fn a_frame_of_more_than_one_star_is_removed() {
    let text = "/********************\n** Program: run.p\n** Description: Stock report\n**   * one\n********************/\n\nMESSAGE 1.\n";
    let model = model(&[("src/run.p", text)]);
    let header = doc(&program(&model, "src/run.p").doc);
    assert_eq!(header.summary.as_deref(), Some("Stock report"));
}

#[test]
fn a_direction_or_a_kind_before_a_parameter_is_not_its_name() {
    let text = "/** Saves the orders.\n  @param [in] temp-table ttOrder: the orders\n  @param [out] pOk: if it worked\n  @param {char} pMsg the error\n  [returns] nothing, [in-out] neither\n*/\nPROCEDURE saveAll:\n  DEFINE INPUT PARAMETER TABLE FOR ttOrder.\n  DEFINE OUTPUT PARAMETER pOk AS LOGICAL NO-UNDO.\n  DEFINE OUTPUT PARAMETER pMsg AS CHARACTER NO-UNDO.\nEND PROCEDURE.\n";
    let model = model(&[("src/run.p", text)]);
    let save = routine(program(&model, "src/run.p"), "saveAll");
    let found = doc(&save.doc);
    let params: Vec<&str> = found.params.iter().map(|p| p.name.as_str()).collect();
    assert_eq!(params, ["ttOrder", "pOk", "pMsg"]);
    assert_eq!(found.findings, []);
    assert_eq!(found.links, []);
}

#[test]
fn a_copyright_notice_is_no_summary() {
    let model = model(&[
        (
            "src/order.p",
            "/* Copyright 2001 Acme. All rights reserved.\n   Do not copy. */\n\
             /*------------------*/\n/* Prints the orders. */\n\nMESSAGE 1.\n",
        ),
        (
            "src/only.p",
            "/* (c) 2001 Acme, ALL RIGHTS RESERVED */\n\nMESSAGE 1.\n",
        ),
        (
            "src/after.p",
            "/* Prints the prices.\n   Copyright 2001 Acme. */\n\nMESSAGE 1.\n",
        ),
    ]);
    let summary = |unit: &str| doc(&program(&model, unit).doc).summary.clone();
    assert_eq!(
        summary("src/order.p").as_deref(),
        Some("Prints the orders.")
    );
    let only = doc(&program(&model, "src/only.p").doc);
    assert_eq!(only.summary, None);
    assert_eq!(
        only.body.as_deref(),
        Some("(c) 2001 Acme, ALL RIGHTS RESERVED")
    );
    assert_eq!(
        summary("src/after.p").as_deref(),
        Some("Prints the prices.\nCopyright 2001 Acme.")
    );
}
