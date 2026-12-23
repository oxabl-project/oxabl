//! Names that a class with a superclass that was not read, or an include file
//! read on its own, may define: a use of one is not known to miss a table.

mod support;

use oxabl_effects::{Detail, EffectUnknown, FieldAccess, FileEffects, RecordUseKind};
use oxabl_scope::Inherited;
use support::{analyze_inherited, analyze_options, schema_text, with_schema};

fn has_unknown(fe: &FileEffects, reason: EffectUnknown) -> bool {
    fe.units()
        .iter()
        .any(|u| u.unknown.iter().any(|(r, _)| *r == reason))
}

/// The effects of `source` over the shared schema, as a class body whose
/// superclass was not read.
pub fn with_unread_base(source: &str) -> FileEffects {
    let inherited = Inherited {
        records: Vec::new(),
        opaque: true,
    };
    analyze_inherited(
        source,
        Some(&schema_text()),
        Detail::Fields,
        false,
        &inherited,
    )
}

fn reasons(fe: &FileEffects) -> (bool, bool) {
    (
        has_unknown(fe, EffectUnknown::UnknownTable),
        has_unknown(fe, EffectUnknown::UnplacedTable),
    )
}

/// A search or a write of a name that the schema cannot have as a table may be
/// a search of a buffer that the unread base class defines for a table. It is
/// `UnplacedTable`, so the usage gap exists, and not `UnknownTable`, which
/// stands for a table that no search can reach.
#[test]
fn a_name_of_no_table_in_a_class_with_an_unread_base_is_unplaced() {
    for source in [
        "FIND FIRST bCust WHERE bCust.CustName = \"x\" NO-LOCK NO-ERROR.",
        "DO TRANSACTION:\n  CREATE bCust.\nEND.",
        "FIND FIRST bCust EXCLUSIVE-LOCK NO-ERROR.\nbCust.CustName = \"y\".",
    ] {
        let fe = with_unread_base(source);
        assert_eq!(reasons(&fe), (false, true), "{source}");
    }
}

#[test]
fn a_name_of_no_table_is_unknown_when_the_file_shows_every_definition() {
    for source in [
        "FIND FIRST bCust WHERE bCust.CustName = \"x\" NO-LOCK NO-ERROR.",
        "DO TRANSACTION:\n  CREATE bCust.\nEND.",
    ] {
        let fe = with_schema(source);
        assert_eq!(reasons(&fe), (true, false), "{source}");
    }
}

#[test]
fn a_name_of_no_table_in_an_include_file_read_alone_is_unplaced() {
    // The includer may define the buffer.
    let source = "FIND FIRST bCust NO-LOCK NO-ERROR.";
    let fe = analyze_options(source, Some(&schema_text()), Detail::Fields, true);
    assert_eq!(reasons(&fe), (false, true));
}

const COPY_AND_EXPORT: &str = "DEFINE TEMP-TABLE tt FIELD CustName AS CHARACTER.\nBUFFER-COPY customer TO tt.\nEXPORT customer.";

/// A whole-record statement of a buffer that an unread base class may define
/// is a use of the table only if the class does not define it: the record use
/// says so, and the unit is not complete.
#[test]
fn a_record_use_of_a_buffer_an_unread_base_may_define_is_marked_and_the_unit_is_unknown() {
    let fe = with_unread_base(COPY_AND_EXPORT);
    let uses: Vec<_> = fe
        .record_uses()
        .iter()
        .filter(|u| u.table.name() == "customer")
        .map(|u| (u.kind, u.unread))
        .collect();
    assert_eq!(
        uses,
        [
            (RecordUseKind::BufferCopySource, true),
            (RecordUseKind::Export, true)
        ]
    );
    assert!(has_unknown(&fe, EffectUnknown::UnplacedTable));
}

#[test]
fn a_record_use_in_a_class_that_inherits_nothing_is_known() {
    let fe = with_schema(COPY_AND_EXPORT);
    assert!(fe.record_uses().iter().all(|u| !u.unread));
    assert!(!has_unknown(&fe, EffectUnknown::UnplacedTable));
}

/// The operands of these statements are known, so none makes its unit
/// incomplete.
#[test]
fn a_statement_with_known_operands_leaves_the_unit_known() {
    for source in [
        "FIND FIRST customer NO-LOCK.\nPUT-KEY-VALUE SECTION \"s\" KEY \"k\" VALUE customer.CustName.",
        "FIND FIRST customer NO-LOCK.\nGET-KEY-VALUE SECTION \"s\" KEY \"k\" VALUE customer.CustName.",
        "DEFINE STREAM s1.\nFIND FIRST customer NO-LOCK.\nSEEK STREAM s1 TO LENGTH(customer.CustName).",
    ] {
        let fe = with_schema(source);
        assert!(
            !has_unknown(&fe, EffectUnknown::SkippedStatement),
            "{source}"
        );
    }
}

#[test]
fn get_key_value_writes_the_field_that_it_names() {
    let fe = with_schema(
        "FIND FIRST customer.\nGET-KEY-VALUE SECTION \"s\" KEY \"k\" VALUE customer.CustName.",
    );
    let written: Vec<_> = fe
        .field_uses()
        .iter()
        .filter(|u| matches!(u.access, FieldAccess::Write(_)))
        .map(|u| u.field.to_ascii_lowercase())
        .collect();
    assert_eq!(written, ["custname"]);
}
