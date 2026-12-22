//! Black-box tests of the `.df` edit engine (`docs/design/schema-edit.md`):
//! a golden for each kind of edit, the errors, the places a rename edits and
//! the places it only reports, and the trailer count. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_schema::{
    AttrText, DfEdit, EDITS_MAX, EditError, EditPlan, LineEnd, NameProblem, ObjectRef, Schema,
    SchemaLoader, apply_model, apply_text, parse_df_tree, plan_edits, trailer, trailer_count,
    untouched_names,
};
use oxabl_workspace::InMemoryFileSystem;

/// The schema that most tests edit. Its text before the trailer is `BODY`.
const BODY: &str = "ADD SEQUENCE \"NextOrder\"
  INITIAL 1
  INCREMENT 1
  CYCLE-ON-LIMIT no

ADD TABLE \"Customer\"
  AREA \"Schema Area\"
  VALEXP \"CAN-FIND(FIRST Order WHERE Order.Id = Id)\"
  VALMSG \"Needs an order.\"

ADD FIELD \"Id\" OF \"Customer\" AS integer 
  FORMAT \"->>>9\"
  ORDER 10

ADD FIELD \"Name\" OF \"Customer\" AS character 
  FORMAT \"x(20)\" # the name
  ORDER 20

ADD TABLE \"Order\"
  AREA \"Schema Area\"

ADD FIELD \"Id\" OF \"Order\" AS integer 
  ORDER 10

ADD INDEX \"ById\" ON \"Customer\" 
  AREA \"Schema Area\"
  PRIMARY
  INDEX-FIELD \"Id\" ASCENDING 

ADD INDEX \"ById\" ON \"Order\" 
  INDEX-FIELD \"Id\" ASCENDING 

";

/// `body` and the trailer that is right for it.
fn df(body: &str) -> String {
    format!(
        "{body}{}",
        trailer("utf-8", trailer_count(body), LineEnd::Lf)
    )
}

fn plan(text: &str, edits: &[DfEdit]) -> Result<EditPlan, EditError> {
    plan_edits(&parse_df_tree(text, FileId::new(1)), edits)
}

/// The text after `edits`; the plan must be made.
fn edited(text: &str, edits: &[DfEdit]) -> String {
    let plan = plan(text, edits).expect("the edits plan");
    apply_text(text, &plan)
}

/// The edits of `body` as the body that they make, with the trailer made again.
fn edited_body(body: &str, edits: &[DfEdit]) -> String {
    edited(&df(body), edits)
}

fn set(object: ObjectRef, keyword: &str, value: Option<&str>) -> DfEdit {
    DfEdit::SetAttribute {
        object,
        attribute: AttrText {
            keyword: keyword.to_string(),
            value: value.map(str::to_string),
        },
    }
}

fn remove_attribute(object: ObjectRef, keyword: &str) -> DfEdit {
    DfEdit::RemoveAttribute {
        object,
        keyword: keyword.to_string(),
    }
}

fn rename(object: ObjectRef, new_name: &str) -> DfEdit {
    DfEdit::Rename {
        object,
        new_name: new_name.to_string(),
    }
}

fn customer_id() -> ObjectRef {
    ObjectRef::field("Customer", "Id")
}

// ---------------------------------------------------------------------------
// Set and remove an attribute
// ---------------------------------------------------------------------------

#[test]
fn a_set_replaces_the_attribute_and_keeps_the_comment_on_its_line() {
    let after = edited_body(
        BODY,
        &[set(
            ObjectRef::field("Customer", "Name"),
            "FORMAT",
            Some("\"x(30)\""),
        )],
    );
    let expected = BODY.replace("FORMAT \"x(20)\" # the name", "FORMAT \"x(30)\" # the name");
    assert_eq!(after, df(&expected));
}

#[test]
fn a_set_of_a_missing_attribute_adds_a_line_after_the_last_one() {
    let after = edited_body(
        BODY,
        &[set(ObjectRef::table("Order"), "LABEL", Some("\"Orders\""))],
    );
    let expected = BODY.replace(
        "ADD TABLE \"Order\"\n  AREA \"Schema Area\"\n",
        "ADD TABLE \"Order\"\n  AREA \"Schema Area\"\n  LABEL \"Orders\"\n",
    );
    assert_eq!(after, df(&expected));
}

#[test]
fn a_set_of_an_attribute_on_a_directive_with_none_adds_the_first_line() {
    let text = df("ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer \n\n");
    let after = edited(
        &text,
        &[set(ObjectRef::field("t", "f"), "ORDER", Some("10"))],
    );
    assert_eq!(
        after,
        df("ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer \n  ORDER 10\n\n")
    );
}

#[test]
fn an_added_line_goes_after_a_comment_that_ends_the_last_line() {
    let text = "ADD TABLE \"t\"\n  AREA \"a\" # the area\n\n";
    let after = edited(text, &[set(ObjectRef::table("t"), "LABEL", Some("\"l\""))]);
    assert_eq!(
        after,
        "ADD TABLE \"t\"\n  AREA \"a\" # the area\n  LABEL \"l\"\n\n"
    );
}

#[test]
fn a_first_attribute_goes_on_the_line_after_a_header_that_ends_its_line() {
    let text = "ADD TABLE \"t\"\n";
    let after = edited(text, &[set(ObjectRef::table("t"), "LABEL", Some("\"x\""))]);
    assert_eq!(after, "ADD TABLE \"t\"\n  LABEL \"x\"\n");
}

#[test]
fn a_set_of_the_same_text_makes_no_edit() {
    let plan = plan(
        &df(BODY),
        &[set(customer_id(), "FORMAT", Some("\"->>>9\""))],
    )
    .expect("plans");
    assert_eq!(plan.edits, []);
}

#[test]
fn a_set_of_a_flag_replaces_the_keyword_that_clears_it() {
    let text =
        "ADD FIELD \"f\" OF \"t\" AS integer \n  NULL-ALLOWED\n  ORDER 1\n\nADD TABLE \"t\"\n";
    let after = edited(text, &[set(ObjectRef::field("t", "f"), "MANDATORY", None)]);
    assert_eq!(
        after,
        "ADD FIELD \"f\" OF \"t\" AS integer \n  MANDATORY\n  ORDER 1\n\nADD TABLE \"t\"\n"
    );
}

#[test]
fn removing_an_attribute_that_is_alone_on_its_line_removes_the_line() {
    let after = edited_body(
        BODY,
        &[remove_attribute(ObjectRef::field("Order", "Id"), "ORDER")],
    );
    let expected = BODY.replace(
        "ADD FIELD \"Id\" OF \"Order\" AS integer \n  ORDER 10\n",
        "ADD FIELD \"Id\" OF \"Order\" AS integer \n",
    );
    assert_eq!(after, df(&expected));
}

#[test]
fn removing_an_attribute_keeps_the_comment_that_follows_it() {
    let after = edited_body(
        BODY,
        &[remove_attribute(
            ObjectRef::field("Customer", "Name"),
            "FORMAT",
        )],
    );
    let expected = BODY.replace("  FORMAT \"x(20)\" # the name\n", "  # the name\n");
    assert_eq!(after, df(&expected));
}

#[test]
fn removing_one_of_two_attributes_on_a_line_keeps_the_other() {
    let text = "ADD TABLE \"t\"\n  AREA \"a\" LABEL \"b\"\n  HIDDEN\n";
    let after = edited(text, &[remove_attribute(ObjectRef::table("t"), "LABEL")]);
    assert_eq!(after, "ADD TABLE \"t\"\n  AREA \"a\"\n  HIDDEN\n");
    let after = edited(text, &[remove_attribute(ObjectRef::table("t"), "AREA")]);
    assert_eq!(after, "ADD TABLE \"t\"\n  LABEL \"b\"\n  HIDDEN\n");
}

#[test]
fn removing_a_keyword_that_repeats_removes_each_of_its_lines() {
    let text = "ADD INDEX \"i\" ON \"t\" \n  UNIQUE\n  INDEX-FIELD \"a\" ASCENDING \n  INDEX-FIELD \"b\" ASCENDING \n\nADD TABLE \"t\"\n";
    let after = edited(
        text,
        &[remove_attribute(ObjectRef::index("t", "i"), "INDEX-FIELD")],
    );
    assert_eq!(
        after,
        "ADD INDEX \"i\" ON \"t\" \n  UNIQUE\n\nADD TABLE \"t\"\n"
    );
}

// ---------------------------------------------------------------------------
// Add and remove a directive
// ---------------------------------------------------------------------------

#[test]
fn a_directive_is_added_after_the_add_of_an_object() {
    let new = "ADD FIELD \"Email\" OF \"Customer\" AS character \n  ORDER 30\n\n";
    let after = edited_body(
        BODY,
        &[DfEdit::AddDirective {
            after: Some(ObjectRef::field("Customer", "Name")),
            directive: new.to_string(),
        }],
    );
    let expected = BODY.replace(
        "  ORDER 20\n\nADD TABLE \"Order\"",
        &format!("  ORDER 20\n\n{}\n\nADD TABLE \"Order\"", new.trim_end()),
    );
    assert_eq!(after, df(&expected));
}

#[test]
fn a_directive_with_no_object_goes_before_the_trailer() {
    let new = "ADD SEQUENCE \"Last\"\n  INITIAL 5\n\n";
    let after = edited_body(
        BODY,
        &[DfEdit::AddDirective {
            after: None,
            directive: new.to_string(),
        }],
    );
    assert_eq!(after, df(&format!("{BODY}{new}")));
}

#[test]
fn a_directive_is_added_at_the_end_of_a_text_with_no_trailer() {
    let text = "ADD TABLE \"t\"\n  AREA \"a\"\n";
    let after = edited(
        text,
        &[DfEdit::AddDirective {
            after: None,
            directive: "ADD TABLE \"u\"\n\n".to_string(),
        }],
    );
    assert_eq!(
        after,
        "ADD TABLE \"t\"\n  AREA \"a\"\n\nADD TABLE \"u\"\n\n"
    );
}

#[test]
fn a_removed_table_takes_its_fields_and_indexes_and_lists_the_names_it_leaves() {
    let text = df(BODY);
    let tree = parse_df_tree(&text, FileId::new(1));
    let plan = plan_edits(
        &tree,
        &[DfEdit::RemoveDirective {
            object: ObjectRef::table("Order"),
        }],
    )
    .expect("plans");
    let expected = BODY
        .replace("ADD TABLE \"Order\"\n  AREA \"Schema Area\"\n\n", "")
        .replace(
            "ADD FIELD \"Id\" OF \"Order\" AS integer \n  ORDER 10\n\n",
            "",
        )
        .replace(
            "ADD INDEX \"ById\" ON \"Order\" \n  INDEX-FIELD \"Id\" ASCENDING \n\n",
            "",
        );
    assert_eq!(apply_text(&text, &plan), df(&expected));
    // The expression and the message of `Customer` hold the word `Order`: they
    // are shown, not edited.
    let listed: Vec<&str> = plan
        .untouched
        .iter()
        .map(|u| &text[u.span.start as usize..u.span.end as usize])
        .collect();
    assert_eq!(
        listed,
        [
            "\"CAN-FIND(FIRST Order WHERE Order.Id = Id)\"",
            "\"Needs an order.\"",
        ]
    );
}

#[test]
fn a_removed_field_leaves_the_index_field_that_names_it_and_lists_it() {
    let text = df(BODY);
    let plan = plan(
        &text,
        &[DfEdit::RemoveDirective {
            object: customer_id(),
        }],
    )
    .expect("plans");
    let expected = BODY.replace(
        "ADD FIELD \"Id\" OF \"Customer\" AS integer \n  FORMAT \"->>>9\"\n  ORDER 10\n\n",
        "",
    );
    assert_eq!(apply_text(&text, &plan), df(&expected));
    let listed: Vec<&str> = plan
        .untouched
        .iter()
        .map(|u| &text[u.span.start as usize..u.span.end as usize])
        .filter(|text| text.starts_with("\"Id\""))
        .collect();
    assert_eq!(listed, ["\"Id\""], "the INDEX-FIELD of Customer");
}

#[test]
fn a_removed_sequence_takes_only_its_directive() {
    let after = edited_body(
        BODY,
        &[DfEdit::RemoveDirective {
            object: ObjectRef::sequence("nextorder"),
        }],
    );
    let expected = BODY.replace(
        "ADD SEQUENCE \"NextOrder\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n",
        "",
    );
    assert_eq!(after, df(&expected));
}

#[test]
fn a_comment_between_directives_stays_when_the_directive_after_it_goes() {
    let text = "ADD TABLE \"a\"\n\n# about b\nADD TABLE \"b\"\n  AREA \"x\"\n\nADD TABLE \"c\"\n";
    let after = edited(
        text,
        &[DfEdit::RemoveDirective {
            object: ObjectRef::table("b"),
        }],
    );
    assert_eq!(after, "ADD TABLE \"a\"\n\n# about b\nADD TABLE \"c\"\n");
}

#[test]
fn a_comment_on_the_line_after_a_removed_directive_stays() {
    let text = "ADD TABLE \"a\"\n\nADD TABLE \"b\"\n# about c\nADD TABLE \"c\"\n";
    let after = edited(
        text,
        &[DfEdit::RemoveDirective {
            object: ObjectRef::table("b"),
        }],
    );
    assert_eq!(after, "ADD TABLE \"a\"\n\n# about c\nADD TABLE \"c\"\n");
}

#[test]
fn an_indented_directive_goes_with_its_indent() {
    let text = "ADD TABLE \"a\"\n\n  ADD TABLE \"b\"\n  AREA \"x\"\n\nADD TABLE \"c\"\n";
    let after = edited(
        text,
        &[DfEdit::RemoveDirective {
            object: ObjectRef::table("b"),
        }],
    );
    assert_eq!(after, "ADD TABLE \"a\"\n\nADD TABLE \"c\"\n");
}

#[test]
fn a_removed_directive_leaves_a_block_comment_that_follows_it_on_its_line() {
    let text = "ADD TABLE \"a\" /* kept */\nADD TABLE \"b\"\n";
    let after = edited(
        text,
        &[DfEdit::RemoveDirective {
            object: ObjectRef::table("a"),
        }],
    );
    assert_eq!(after, "/* kept */\nADD TABLE \"b\"\n");
}

#[test]
fn a_removed_last_directive_takes_the_white_space_that_ends_the_text() {
    let text = "ADD TABLE \"a\"\n\nADD TABLE \"b\"\n\n   ";
    let after = edited(
        text,
        &[DfEdit::RemoveDirective {
            object: ObjectRef::table("b"),
        }],
    );
    assert_eq!(after, "ADD TABLE \"a\"\n\n");
}

#[test]
fn an_added_directive_keeps_the_line_ends_that_it_has_and_those_of_its_strings() {
    let text = "ADD TABLE \"t\"\r\n\r\n";
    let after = edited(
        text,
        &[DfEdit::AddDirective {
            after: None,
            directive: "ADD TABLE \"u\"\r\n  DESCRIPTION \"one\ntwo\"\n\n".to_string(),
        }],
    );
    assert_eq!(
        after,
        "ADD TABLE \"t\"\r\n\r\nADD TABLE \"u\"\r\n  DESCRIPTION \"one\ntwo\"\r\n\r\n"
    );
}

#[test]
fn a_value_that_is_not_one_attribute_of_its_object_is_refused() {
    let text = df(BODY);
    let refused = |value: Option<&str>| {
        let edit = set(customer_id(), "FORMAT", value);
        assert_eq!(
            plan(&text, &[edit]),
            Err(EditError::InvalidAttribute("FORMAT".to_string())),
            "{value:?}"
        );
    };
    // The `FORMAT` of a field takes a value: only the header of a field says so.
    refused(None);
    // A comment after the value is not part of the attribute.
    refused(Some("\"x(2)\" # short"));
    // The same for the `AREA` of an index.
    let index = ObjectRef::index("Order", "ById");
    assert_eq!(
        plan(&text, &[set(index, "AREA", None)]),
        Err(EditError::InvalidAttribute("AREA".to_string()))
    );
}

// ---------------------------------------------------------------------------
// Rename
// ---------------------------------------------------------------------------

#[test]
fn a_renamed_table_changes_every_header_that_names_it() {
    let after = edited_body(BODY, &[rename(ObjectRef::table("Customer"), "Client")]);
    let expected = BODY
        .replace("ADD TABLE \"Customer\"", "ADD TABLE \"Client\"")
        .replace("OF \"Customer\"", "OF \"Client\"")
        .replace("ON \"Customer\"", "ON \"Client\"");
    assert_eq!(after, df(&expected));
}

#[test]
fn a_renamed_field_changes_the_index_fields_of_its_own_table_only() {
    let after = edited_body(BODY, &[rename(customer_id(), "CustId")]);
    let expected = BODY
        .replace(
            "ADD FIELD \"Id\" OF \"Customer\"",
            "ADD FIELD \"CustId\" OF \"Customer\"",
        )
        .replace(
            "  PRIMARY\n  INDEX-FIELD \"Id\" ASCENDING ",
            "  PRIMARY\n  INDEX-FIELD \"CustId\" ASCENDING ",
        );
    assert_eq!(after, df(&expected));
    assert!(
        after.contains("ADD INDEX \"ById\" ON \"Order\" \n  INDEX-FIELD \"Id\" ASCENDING "),
        "the index of Order names its own Id"
    );
}

#[test]
fn a_renamed_index_and_a_renamed_sequence_change_their_headers() {
    let after = edited_body(
        BODY,
        &[
            rename(ObjectRef::index("Order", "ById"), "ByKey"),
            rename(ObjectRef::sequence("NextOrder"), "NextOrderNo"),
        ],
    );
    let expected = BODY
        .replace(
            "ADD INDEX \"ById\" ON \"Order\"",
            "ADD INDEX \"ByKey\" ON \"Order\"",
        )
        .replace("ADD SEQUENCE \"NextOrder\"", "ADD SEQUENCE \"NextOrderNo\"");
    assert_eq!(after, df(&expected));
}

#[test]
fn a_rename_edits_the_names_of_the_delta_directives_that_name_the_object() {
    let text = "ADD TABLE \"t\"\n\nADD FIELD \"a\" OF \"t\" AS integer \n\nRENAME FIELD \"a\" OF \"t\" TO \"b\"\n\nUPDATE FIELD \"b\" OF \"t\"\n  ORDER 1\n\nDROP FIELD \"a\" OF \"t\"\n";
    let after = edited(text, &[rename(ObjectRef::field("t", "a"), "c")]);
    // `b` is the name that the file gives after the rename: it is another name.
    assert_eq!(
        after,
        "ADD TABLE \"t\"\n\nADD FIELD \"c\" OF \"t\" AS integer \n\nRENAME FIELD \"c\" OF \"t\" TO \"b\"\n\nUPDATE FIELD \"b\" OF \"t\"\n  ORDER 1\n\nDROP FIELD \"c\" OF \"t\"\n"
    );
    let after = edited(text, &[rename(ObjectRef::table("t"), "u")]);
    assert_eq!(
        after,
        "ADD TABLE \"u\"\n\nADD FIELD \"a\" OF \"u\" AS integer \n\nRENAME FIELD \"a\" OF \"u\" TO \"b\"\n\nUPDATE FIELD \"b\" OF \"u\"\n  ORDER 1\n\nDROP FIELD \"a\" OF \"u\"\n"
    );
}

#[test]
fn the_to_name_of_a_rename_is_edited_when_it_is_the_name_of_the_object() {
    let text = "ADD TABLE \"t\"\n\nADD FIELD \"b\" OF \"t\" AS integer \n\nRENAME FIELD \"a\" OF \"t\" TO \"b\"\n";
    let after = edited(text, &[rename(ObjectRef::field("t", "b"), "d")]);
    assert_eq!(
        after,
        "ADD TABLE \"t\"\n\nADD FIELD \"d\" OF \"t\" AS integer \n\nRENAME FIELD \"a\" OF \"t\" TO \"d\"\n"
    );
}

#[test]
fn a_rename_changes_the_headers_of_constraints_and_rename_directives() {
    let text = "ADD TABLE \"t\"\n\nADD CONSTRAINT \"c\" ON \"t\"\n  PRIMARY\n\nRENAME TABLE \"t\" TO \"u\"\n";
    let after = edited(text, &[rename(ObjectRef::table("t"), "v")]);
    assert_eq!(after, text.replace("\"t\"", "\"v\""));
    let text = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer \n\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING \n\nRENAME INDEX \"i\" TO \"j\" ON \"t\"\n";
    let after = edited(text, &[rename(ObjectRef::index("t", "i"), "k")]);
    assert_eq!(after, text.replace("\"i\"", "\"k\""));
    let text = "ADD SEQUENCE \"s\"\n\nRENAME SEQUENCE \"s\" TO \"r\"\n";
    let after = edited(text, &[rename(ObjectRef::sequence("s"), "q")]);
    assert_eq!(after, text.replace("\"s\"", "\"q\""));
}

/// The places of `text` that name `object` and that no edit changes.
fn listed_places(text: &str, object: ObjectRef) -> Vec<&str> {
    let tree = parse_df_tree(text, FileId::new(1));
    untouched_names(&tree, &object)
        .iter()
        .map(|u| &text[u.span.start as usize..u.span.end as usize])
        .collect()
}

#[test]
fn a_label_or_a_description_that_holds_the_name_is_not_listed() {
    let text = "ADD TABLE \"Customer\"\n  LABEL \"Customer\"\n  DESCRIPTION \"Each Customer.\"\n";
    assert!(listed_places(text, ObjectRef::table("Customer")).is_empty());
}

#[test]
fn an_expression_lists_a_shortened_name_and_a_message_does_not() {
    let text = "ADD TABLE \"Customer\"\n\nADD TABLE \"t\"\n  VALEXP \"CAN-FIND(FIRST Cust)\"\n  VALMSG \"Cust is missing.\"\n";
    assert_eq!(
        listed_places(text, ObjectRef::table("Customer")),
        ["\"CAN-FIND(FIRST Cust)\""]
    );
}

#[test]
fn an_index_field_outside_an_index_of_a_table_names_no_field() {
    for text in [
        "ADD TABLE \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n",
        "ADD INDEX \"i\"\n  INDEX-FIELD \"f\" ASCENDING\n",
    ] {
        assert!(listed_places(text, ObjectRef::field("t", "f")).is_empty());
    }
}

#[test]
fn a_name_in_an_expression_a_trigger_or_an_annotation_is_listed_and_not_edited() {
    let text = "@Marker(Customer)\nADD TABLE \"Customer\"\n  VALEXP \"Customer.Id > 0\"\n  VALMSG \"Customer needs an id.\"\n  TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"trg/Customer.p\" CRC \"1\" \n\nADD FIELD \"Id\" OF \"Customer\" AS integer \n  VALEXP \"Id > 0\"\n";
    let tree = parse_df_tree(text, FileId::new(1));
    let plan = plan_edits(&tree, &[rename(ObjectRef::table("Customer"), "Client")]).expect("plans");
    let after = apply_text(text, &plan);
    assert!(after.contains("ADD TABLE \"Client\""));
    assert!(after.contains("OF \"Client\""));
    let listed: Vec<&str> = plan
        .untouched
        .iter()
        .map(|u| &text[u.span.start as usize..u.span.end as usize])
        .collect();
    assert_eq!(
        listed,
        [
            "@Marker(Customer)",
            "\"Customer.Id > 0\"",
            "\"Customer needs an id.\"",
            "\"trg/Customer.p\"",
        ]
    );
    for u in &plan.untouched {
        assert!(
            after.contains(&text[u.span.start as usize..u.span.end as usize]),
            "a listed place is in the new text as it was"
        );
    }
}

#[test]
fn a_rename_that_changes_only_the_case_is_allowed_and_a_taken_name_is_not() {
    let after = edited_body(BODY, &[rename(ObjectRef::table("Order"), "ORDER")]);
    assert!(after.contains("ADD TABLE \"ORDER\""));
    let taken = plan(&df(BODY), &[rename(ObjectRef::table("Order"), "customer")]);
    assert_eq!(
        taken,
        Err(EditError::NameTaken(ObjectRef::table("customer")))
    );
    // A field name is taken in its own table only: `Name` is free in `Order`.
    assert!(
        plan(
            &df(BODY),
            &[rename(ObjectRef::field("Order", "Id"), "Name")]
        )
        .is_ok()
    );
    let taken = plan(&df(BODY), &[rename(customer_id(), "name")]);
    assert!(matches!(taken, Err(EditError::NameTaken(_))));
}

/// A rename that would make a file with `RENAME` directives load with a
/// warning that it did not give before is refused: the directives name objects
/// by the names that the file gives them in order, which the edit engine does
/// not follow.
fn assert_breaks_the_load(body: &str, edit: DfEdit) {
    let text = df(body);
    match plan(&text, &[edit]) {
        Err(EditError::ChangesTheLoad(message)) => {
            assert!(message.contains("SCHEMA0020"), "{message}");
        }
        other => panic!("the plan was not refused: {other:?}"),
    }
}

#[test]
fn a_rename_onto_the_new_name_of_a_rename_directive_is_refused() {
    let body = "ADD TABLE \"a\"\n\nADD TABLE \"x\"\n\nRENAME TABLE \"x\" TO \"b\"\n\n";
    assert_breaks_the_load(body, rename(ObjectRef::table("a"), "b"));
    let body = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer\n\n\
                ADD FIELD \"h\" OF \"t\" AS integer\n\nRENAME FIELD \"h\" OF \"t\" TO \"k\"\n\n";
    assert_breaks_the_load(body, rename(ObjectRef::field("t", "f"), "k"));
}

#[test]
fn a_rename_of_a_field_of_a_table_that_a_rename_directive_renames_is_refused() {
    // `UPDATE FIELD "f" OF "u"` names the field through the new name of the table.
    let body = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer\n\n\
                RENAME TABLE \"t\" TO \"u\"\n\nUPDATE FIELD \"f\" OF \"u\"\n  LABEL \"x\"\n\n";
    assert_breaks_the_load(body, rename(ObjectRef::field("t", "f"), "g"));
    // Control: the same rename of a file with no `RENAME` is planned.
    let plain = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer\n\n";
    assert!(plan(&df(plain), &[rename(ObjectRef::field("t", "f"), "g")]).is_ok());
}

#[test]
fn a_rename_that_a_rename_directive_follows_is_planned() {
    // Control for the guard: a file with a `RENAME` that the edit keeps whole.
    let body = "ADD TABLE \"a\"\n\nADD TABLE \"x\"\n\nRENAME TABLE \"x\" TO \"y\"\n\n";
    let after = edited_body(body, &[rename(ObjectRef::table("a"), "c")]);
    assert!(after.contains("ADD TABLE \"c\""), "{after}");
}

// ---------------------------------------------------------------------------
// Errors
// ---------------------------------------------------------------------------

#[test]
fn an_object_the_file_does_not_have_is_not_found() {
    let text = df(BODY);
    for object in [
        ObjectRef::table("Nope"),
        ObjectRef::field("Customer", "Nope"),
        ObjectRef::field("Nope", "Id"),
        ObjectRef::index("Customer", "Nope"),
        ObjectRef::sequence("Nope"),
    ] {
        let result = plan(&text, &[rename(object.clone(), "Other")]);
        assert_eq!(result, Err(EditError::NotFound(object)));
    }
    // A field with no table, and a kind that no edit names.
    let bare = ObjectRef {
        table: None,
        ..customer_id()
    };
    assert!(matches!(
        plan(&text, &[rename(bare, "Other")]),
        Err(EditError::NotFound(_))
    ));
}

#[test]
fn an_object_in_two_adds_is_ambiguous() {
    let text = "ADD TABLE \"t\"\n  AREA \"a\"\n\nADD TABLE \"T\"\n  AREA \"b\"\n";
    for edit in [
        set(ObjectRef::table("t"), "LABEL", Some("\"x\"")),
        rename(ObjectRef::table("t"), "u"),
    ] {
        assert_eq!(
            plan(text, &[edit]),
            Err(EditError::Ambiguous(ObjectRef::table("t"), 2))
        );
    }
}

#[test]
fn two_edits_of_one_byte_overlap() {
    let text = df(BODY);
    let both = [
        set(customer_id(), "FORMAT", Some("\"9\"")),
        set(customer_id(), "FORMAT", Some("\"99\"")),
    ];
    assert!(matches!(plan(&text, &both), Err(EditError::Overlap(_))));
    // A rename and the removal of a directive that holds the renamed name.
    let both = [
        rename(ObjectRef::table("Order"), "Purchase"),
        DfEdit::RemoveDirective {
            object: ObjectRef::field("Order", "Id"),
        },
    ];
    assert!(matches!(plan(&text, &both), Err(EditError::Overlap(_))));
    // Edits of different bytes, and insertions at one place, do not.
    let two = [
        set(customer_id(), "FORMAT", Some("\"9\"")),
        set(ObjectRef::field("Order", "Id"), "FORMAT", Some("\"9\"")),
    ];
    assert!(plan(&text, &two).is_ok());
}

#[test]
fn insertions_at_one_place_keep_the_order_of_their_edits() {
    let text = "ADD TABLE \"t\"\n  AREA \"a\"\n";
    let after = edited(
        text,
        &[
            set(ObjectRef::table("t"), "LABEL", Some("\"1\"")),
            set(ObjectRef::table("t"), "HIDDEN", None),
        ],
    );
    assert_eq!(
        after,
        "ADD TABLE \"t\"\n  AREA \"a\"\n  LABEL \"1\"\n  HIDDEN\n"
    );
}

#[test]
fn a_line_added_to_a_directive_comes_before_a_directive_added_after_it() {
    let text = "ADD TABLE \"t\"\n  AREA \"a\"\n\nADD TABLE \"u\"\n";
    // The directive comes first in the list, so only the rule of the plan puts
    // the attribute in `t`.
    let after = edited(
        text,
        &[
            DfEdit::AddDirective {
                after: Some(ObjectRef::table("t")),
                directive: "ADD TABLE \"n\"\n\n".to_string(),
            },
            set(ObjectRef::table("t"), "LABEL", Some("\"l\"")),
        ],
    );
    assert_eq!(
        after,
        "ADD TABLE \"t\"\n  AREA \"a\"\n  LABEL \"l\"\n\nADD TABLE \"n\"\n\nADD TABLE \"u\"\n"
    );
}

#[test]
fn a_new_name_that_is_not_a_schema_name_is_refused() {
    let text = df(BODY);
    let object = ObjectRef::table("Order");
    for (name, problem) in [
        ("", NameProblem::Empty),
        ("1abc", NameProblem::FirstCharacter { character: '1' }),
        (
            "a b",
            NameProblem::Character {
                offset: 1,
                character: ' ',
            },
        ),
        ("DEFINE", NameProblem::Reserved),
    ] {
        assert_eq!(
            plan(&text, &[rename(object.clone(), name)]),
            Err(EditError::InvalidName(problem)),
            "{name:?}"
        );
    }
    let long = "a".repeat(33);
    assert!(matches!(
        plan(&text, &[rename(object, &long)]),
        Err(EditError::InvalidName(NameProblem::TooLong { .. }))
    ));
}

#[test]
fn an_attribute_that_is_not_one_attribute_of_the_kind_is_refused() {
    let text = df(BODY);
    let table = ObjectRef::table("Order");
    for (keyword, value) in [
        ("NO-SUCH", Some("\"x\"")),
        // An attribute of a field is not one of a table.
        ("FORMAT", Some("\"x\"")),
        // A value that holds a directive.
        ("LABEL", Some("\"x\"\nADD TABLE \"z\"")),
        // A keyword with a value that does not read.
        ("LABEL", None),
    ] {
        let result = plan(&text, &[set(table.clone(), keyword, value)]);
        assert!(
            matches!(result, Err(EditError::InvalidAttribute(_))),
            "{keyword} {value:?}: {result:?}"
        );
    }
}

#[test]
fn a_keyword_that_repeats_cannot_be_set() {
    let text = df(BODY);
    let result = plan(
        &text,
        &[set(
            ObjectRef::index("Customer", "ById"),
            "INDEX-FIELD",
            Some("\"Name\" ASCENDING"),
        )],
    );
    assert_eq!(
        result,
        Err(EditError::RepeatedKeyword("INDEX-FIELD".into()))
    );
    let edit = set(
        ObjectRef::index("Customer", "ById"),
        "INDEX-FIELD",
        Some("\"Name\" ASCENDING"),
    );
    assert_eq!(
        apply_model(&mut load(&text), &[edit]),
        Err(EditError::RepeatedKeyword("INDEX-FIELD".into()))
    );
}

#[test]
fn removing_an_attribute_that_is_not_there_is_an_error() {
    let object = ObjectRef::table("Order");
    assert_eq!(
        plan(&df(BODY), &[remove_attribute(object.clone(), "LABEL")]),
        Err(EditError::NoSuchAttribute {
            object,
            keyword: "LABEL".into()
        })
    );
}

#[test]
fn a_directive_to_add_must_be_whole_directives() {
    let text = df(BODY);
    for directive in [
        "",
        "just words",
        "ADD TABLE \"x\"\n.\nPSC\ncpstream=utf-8\n.\n0000000001\n",
        "ADD FIELD \"f\" OF\n",
        "ADD TABLE \"x\"\n  LABEL\nADD TABLE \"y\"\n",
        "\"stray\" ADD TABLE \"x\"\n",
    ] {
        let result = plan(
            &text,
            &[DfEdit::AddDirective {
                after: None,
                directive: directive.to_string(),
            }],
        );
        assert!(
            matches!(result, Err(EditError::InvalidDirective(_))),
            "{directive:?}: {result:?}"
        );
    }
}

#[test]
fn a_directive_without_the_names_of_its_form_is_refused() {
    let text = df(BODY);
    // The loader skips each of these with no parse error.
    for directive in [
        "DROP TABLE\n",
        "DROP FIELD \"f\"\n",
        "DROP INDEX \"i\"\n",
        "RENAME TABLE \"a\"\n",
        "DROP VIEW \"v\"\n",
        "DROP TABLE \"a\"\nDROP FIELD \"f\"\n",
    ] {
        let result = plan(
            &text,
            &[DfEdit::AddDirective {
                after: None,
                directive: directive.to_string(),
            }],
        );
        assert_eq!(
            result,
            Err(EditError::InvalidDirective(
                "the text is not whole directives"
            )),
            "{directive:?}"
        );
    }
}

#[test]
fn an_annotation_and_each_drop_with_its_names_are_added() {
    for directive in [
        "@Marker(Customer)",
        "DROP TABLE \"a\"",
        "DROP FIELD \"f\" OF \"a\"",
    ] {
        let after = edited(
            "ADD TABLE \"t\"\n",
            &[DfEdit::AddDirective {
                after: None,
                directive: directive.to_string(),
            }],
        );
        assert_eq!(after, format!("ADD TABLE \"t\"\n\n{directive}\n\n"));
    }
}

#[test]
fn a_text_with_a_parse_error_is_not_planned() {
    let text = "ADD TABLE \"t\"\n  LABEL\nADD TABLE \"u\"\n";
    assert_eq!(
        plan(text, &[rename(ObjectRef::table("u"), "v")]),
        Err(EditError::Unparsed)
    );
}

#[test]
fn a_plan_has_at_most_the_bound_of_edits() {
    let text = df(BODY);
    let many: Vec<DfEdit> = (0..=EDITS_MAX)
        .map(|_| set(customer_id(), "FORMAT", Some("\"9\"")))
        .collect();
    assert_eq!(plan(&text, &many), Err(EditError::TooMany));
    // The bound is on the list too, when its edits change nothing.
    let mut same = vec![set(customer_id(), "FORMAT", Some("\"->>>9\"")); EDITS_MAX];
    assert_eq!(plan(&text, &same), Ok(EditPlan::default()));
    same.push(same[0].clone());
    assert_eq!(plan(&text, &same), Err(EditError::TooMany));
    // A rename expands to more edits than the list holds.
    let mut big = String::from("ADD TABLE \"t\"\n\n");
    for n in 1..EDITS_MAX {
        big.push_str(&format!("ADD FIELD \"f{n}\" OF \"t\" AS integer \n\n"));
    }
    // The header of the table and of each field: the bound itself is planned.
    let full = plan(&big, &[rename(ObjectRef::table("t"), "u")]).expect("plans");
    assert_eq!(full.edits.len(), EDITS_MAX);
    big.push_str("ADD FIELD \"last\" OF \"t\" AS integer \n\n");
    assert_eq!(
        plan(&big, &[rename(ObjectRef::table("t"), "u")]),
        Err(EditError::TooMany)
    );
}

// ---------------------------------------------------------------------------
// The trailer, the line end and the plan itself
// ---------------------------------------------------------------------------

#[test]
fn the_trailer_count_is_made_again_after_an_edit() {
    let text = df(BODY);
    let after = edited(&text, &[rename(ObjectRef::table("Order"), "PurchaseOrder")]);
    let tree = parse_df_tree(&after, FileId::new(1));
    let trailer = tree.trailer().expect("a trailer");
    let before = &after[..trailer.span.start as usize];
    assert!(after.ends_with(&format!("{:010}\n", trailer_count(before))));
    // The rule of OpenEdge, spelled out: the bytes through the first `.` of
    // the trailer and its line feed.
    let dot = after.rfind("\n.\nPSC\n").expect("a trailer") + 1;
    assert!(after.ends_with(&format!("{:010}\n", dot + 2)));
    assert_ne!(after, text.replace("Order", "PurchaseOrder"));
}

#[test]
fn a_count_that_was_already_wrong_stays_and_is_listed() {
    // OpenEdge loads a file with a stale count (it never reads the count), so
    // a wrong count does no harm. The engine leaves a count that was not right
    // before the edit, and says so, rather than hide that it was wrong.
    let text = format!("{BODY}.\nPSC\ncpstream=utf-8\n.\n0000000007\n");
    let plan = plan(&text, &[rename(ObjectRef::table("Order"), "PurchaseOrder")]).expect("plans");
    let after = apply_text(&text, &plan);
    assert!(after.ends_with("\n.\n0000000007\n"));
    let listed: Vec<_> = plan
        .untouched
        .iter()
        .filter(|u| u.reason.contains("trailer count"))
        .collect();
    assert_eq!(listed.len(), 1);
    assert_eq!(
        &text[listed[0].span.start as usize..listed[0].span.end as usize],
        "0000000007"
    );
}

#[test]
fn an_edit_of_no_net_length_keeps_the_trailer_and_a_plan_of_no_edit_lists_nothing() {
    let text = df(BODY);
    let after = edited(&text, &[rename(ObjectRef::table("Order"), "Ordem")]);
    assert_eq!(after.len(), text.len());
    assert!(after.ends_with(&text[text.len() - 12..]));
    let empty = plan(&text, &[]).expect("plans");
    assert_eq!(empty, EditPlan::default());
}

#[test]
fn a_file_with_crlf_line_ends_gets_crlf_in_what_the_engine_writes() {
    let body = BODY.replace('\n', "\r\n");
    let text = format!(
        "{body}{}",
        trailer("utf-8", trailer_count(&body), LineEnd::CrLf)
    );
    let after = edited(
        &text,
        &[
            set(ObjectRef::table("Order"), "LABEL", Some("\"Orders\"")),
            DfEdit::AddDirective {
                after: Some(ObjectRef::table("Order")),
                directive: "ADD SEQUENCE \"S\"\n  INITIAL 1\n\n".to_string(),
            },
            remove_attribute(ObjectRef::field("Order", "Id"), "ORDER"),
        ],
    );
    assert!(
        !after.replace("\r\n", "").contains('\n'),
        "a bare line feed"
    );
    assert!(after.contains("  LABEL \"Orders\"\r\n\r\nADD SEQUENCE \"S\"\r\n  INITIAL 1\r\n\r\n"));
    assert!(!after.contains("ORDER 10\r\n\r\nADD INDEX"));
    let tree = parse_df_tree(&after, FileId::new(1));
    let trailer = tree.trailer().expect("a trailer");
    assert!(after.ends_with(&format!(
        "{:010}\r\n",
        trailer_count(&after[..trailer.span.start as usize])
    )));
}

#[test]
fn a_plan_of_another_text_makes_no_edit_that_does_not_fit_and_never_panics() {
    let text = df(BODY);
    let plan = plan(&text, &[rename(ObjectRef::table("Order"), "Purchase")]).expect("plans");
    assert_eq!(apply_text("", &plan), "");
    assert_eq!(apply_text("ADD", &plan), "ADD");
    let multibyte = "é".repeat(400);
    let _ = apply_text(&multibyte, &plan);
}

// ---------------------------------------------------------------------------
// The same edits on a loaded model
// ---------------------------------------------------------------------------

fn load(text: &str) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/f.df");
    fs.insert(path.clone(), text.to_string());
    SchemaLoader::load_files(&[path], &fs).0
}

/// The schema that `apply_model` gives, and the one that the edited text loads
/// to.
fn both_models(text: &str, edits: &[DfEdit]) -> (Schema, Schema) {
    let mut model = load(text);
    apply_model(&mut model, edits).expect("the model edits");
    (model, load(&edited(text, edits)))
}

#[test]
fn a_model_edit_removes_the_triggers_of_a_field_as_the_text_edit_does() {
    let text = "ADD TABLE \"t\"\n\nADD FIELD \"a\" OF \"t\" AS clob\n  CLOB-CODEPAGE \"utf-8\"\n  FIELD-TRIGGER \"ASSIGN\" NO-OVERRIDE PROCEDURE \"a.p\" CRC \"1\" \n\nADD FIELD \"b\" OF \"t\" AS integer \n  FIELD-TRIGGER \"ASSIGN\" NO-OVERRIDE PROCEDURE \"b.p\" CRC \"1\" \n";
    let edits = [
        remove_attribute(ObjectRef::field("t", "a"), "FIELD-TRIGGER"),
        remove_attribute(ObjectRef::field("t", "b"), "FIELD-TRIGGER"),
    ];
    let details = |schema: &Schema| {
        let (_, table) = schema.tables().next().expect("the table");
        table
            .fields
            .iter()
            .map(|field| field.details.clone())
            .collect::<Vec<_>>()
    };
    let (model, loaded) = both_models(text, &edits);
    assert_eq!(details(&model), details(&loaded));
    assert!(details(&model)[0].is_some(), "the code page stays");
    assert!(details(&model)[1].is_none());
}

#[test]
fn a_model_edit_adds_the_fields_and_indexes_of_an_added_table() {
    let directive = "ADD TABLE \"n\"\n\nADD TABLE \"m\"\n\nADD FIELD \"f\" OF \"n\" AS integer \n\nADD INDEX \"i\" ON \"n\"\n  INDEX-FIELD \"f\" ASCENDING \n";
    let edits = [DfEdit::AddDirective {
        after: None,
        directive: directive.to_string(),
    }];
    let (model, loaded) = both_models(&df(BODY), &edits);
    let shape = |schema: &Schema| {
        schema
            .tables()
            .map(|(_, t)| (t.display_name.clone(), t.fields.len(), t.indexes.len()))
            .collect::<Vec<_>>()
    };
    assert_eq!(shape(&model), shape(&loaded));
    assert!(shape(&model).contains(&("n".to_string(), 1, 1)));
    assert_eq!(model.revision(), loaded.revision());
}
