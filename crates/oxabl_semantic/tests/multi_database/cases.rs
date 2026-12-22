//! Cases that the design lists beside the programs of the compiler runs.

use std::sync::Arc;

use oxabl_ast::AccessModifier;
use oxabl_schema::{CANDIDATES_MAX, NotKnownReason, OPERANDS_MAX};
use oxabl_semantic::{
    ClassDescriptor, ClassKind, ClassMembers, IndexAnswer, IndexName, IndexRevision, IndexedFileId,
    MemberDescriptor, MemberRecord, MemberType, WorkspaceIndex,
};

use super::programs::{analyzed, compiled, connected, field};
use super::*;

/// An index of the one class `kb0`, with `PROTECTED BUFFER acct FOR dbb.acct`.
struct Base;

impl WorkspaceIndex for Base {
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        if name.as_atom().as_str() != "kb0" {
            return IndexAnswer::NotFound;
        }
        IndexAnswer::Found(Arc::new(ClassDescriptor {
            name: name.clone(),
            members_complete: true,
            is_abstract: false,
            file: IndexedFileId::new(1),
            kind: ClassKind::Class,
            inherits: None,
            implements: Vec::new(),
            imports: Default::default(),
            other_names: Vec::new(),
        }))
    }

    fn class_members(&self, class: &IndexName) -> IndexAnswer<Arc<ClassMembers>> {
        if class.as_atom().as_str() != "kb0" {
            return IndexAnswer::NotFound;
        }
        IndexAnswer::Found(ClassMembers::shared(vec![MemberDescriptor {
            name: IndexName::new("acct"),
            params: None,
            kind: SymbolKind::Buffer,
            ty: MemberType::Untyped,
            access: AccessModifier::Protected,
            is_static: false,
            is_abstract: false,
            is_final: false,
            record: Some(MemberRecord {
                table: IndexName::new("dbb.acct"),
                temp_table: false,
            }),
        }]))
    }

    fn program(&self, _target: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }

    fn shared_producer(&self, _name: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }

    fn revision(&self) -> IndexRevision {
        IndexRevision::new(1)
    }
}

#[test]
fn mb33_an_inherited_buffer_wins_over_the_schema() {
    let schema = compiled();
    for (read, expected) in [("acct.kb", "kb=resolved"), ("acct.ka", "ka=unknown")] {
        let source = format!(
            "CLASS c INHERITS kb0:\nMETHOD PUBLIC VOID m():\n\
             FIND FIRST acct NO-LOCK NO-ERROR.\nMESSAGE {read}.\nEND METHOD.\nEND CLASS."
        );
        let tokens = oxabl_lexer::tokenize(&source);
        let program = oxabl_parser::Parser::new(&tokens, &source).parse_program();
        assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
        let ctx = AnalysisContext::new(FileId::UNKNOWN, &source, &schema, &program.pools)
            .with_dropped_ranges(&program.dropped_ranges)
            .with_index(&Base);
        let semantic = analyze_file(program.statements, &ctx);
        assert_eq!(records(&source, &semantic, &schema), [""; 0], "{source}");
        let found = answers(&source, &semantic);
        assert!(found.contains(&expected.to_owned()), "{source}: {found:?}");
    }
}

#[test]
fn a_catalog_abbreviation_beside_a_user_table_is_not_known() {
    let schema = connected(&["dba", "dbb"], &[("dba", "_sequenx")], &[]);
    let source = "FIND FIRST _sequen.";
    let semantic = analyzed(source, &schema);
    let found: Vec<_> = semantic.table_resolutions().values().collect();
    let [
        (
            TableResolution::NotKnown {
                candidates, reason, ..
            },
            key,
        ),
    ] = found.as_slice()
    else {
        panic!("{found:?}");
    };
    assert_eq!(*reason, NotKnownReason::MetaschemaAbbreviation);
    // The one answer of the catalog is the table of DICTDB.
    assert_eq!(
        table_names(&schema, candidates),
        "dba._Sequence,dba._sequenx"
    );
    assert_eq!(key_text(key), "any _sequen");
}

#[test]
fn a_long_list_of_candidates_is_cut() {
    let many: String = (0..CANDIDATES_MAX + 4)
        .map(|at| table(&format!("zz{at}"), &["k"]))
        .collect();
    let other = table("other", &["k"]);
    let schema = load_texts(&[("dba", Some(many)), ("dbb", Some(other))], &[]);
    let source = "FIND FIRST xx.zz.";
    let semantic = analyzed(source, &schema);
    let found: Vec<_> = semantic.table_resolutions().values().collect();
    let [
        (
            TableResolution::NotKnown {
                candidates,
                truncated,
                ..
            },
            _,
        ),
    ] = found.as_slice()
    else {
        panic!("{found:?}");
    };
    assert!(*truncated);
    assert_eq!(candidates.len(), CANDIDATES_MAX);
}

#[test]
fn a_name_after_a_cut_list_of_operands_is_not_known() {
    let columns = " dba.onlya.x".repeat(OPERANDS_MAX + 2);
    let source = format!("DEFINE BROWSE br QUERY qu DISPLAY{columns}.\nFIND FIRST onlya.");
    let schema = compiled();
    let semantic = analyzed(&source, &schema);
    let last = records(&source, &semantic, &schema).pop().unwrap();
    assert_eq!(last, "onlya: not-known Binding [dba.onlya] | any onlya");
}

#[test]
fn a_binding_of_a_name_that_is_not_known_is_not_known() {
    let schema = tables(true);
    for source in [
        "FIND FIRST audit.acct.\nFIND FIRST acct.",
        "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFOR EACH audit.acct:\n\
         DISPLAY acct.x.\nEND.",
    ] {
        let semantic = analyzed(source, &schema);
        let found = records(source, &semantic, &schema);
        assert!(
            found
                .iter()
                .any(|record| record == "acct: not-known Binding [dba.acct,dbb.acct] | any acct"),
            "{source}: {found:?}"
        );
    }
}

#[test]
fn an_abbreviation_of_a_record_under_a_name_that_is_not_known_is_not_known() {
    let schema = tables(true);
    let source = "FIND FIRST xx.onlya.\nFIND FIRST onl.";
    let semantic = analyzed(source, &schema);
    let found = records(source, &semantic, &schema);
    let last = found.last().unwrap();
    assert!(last.starts_with("onl: not-known Binding "), "{found:?}");
}

#[test]
fn a_join_header_names_the_record_of_its_second_table() {
    let schema = compiled();
    let source = "FOR EACH dba.onlya, EACH dbb.acct:\nDISPLAY acct.kb.\nEND.";
    assert_eq!(field(&schema, source, "kb"), "resolved");
}

#[test]
fn a_field_of_an_abbreviation_that_a_database_with_no_file_could_hold_is_not_known() {
    let dba = table("wza", &["x"]);
    let dbb = table("onlyb", &["y"]);
    let schema = load_texts(
        &[("dba", Some(dba)), ("dbb", Some(dbb)), ("audit", None)],
        &[],
    );
    let source = "FIND FIRST wz.\nDISPLAY wz.x.";
    assert_eq!(field(&schema, source, "x"), "external");
}

#[test]
fn a_field_of_an_ambiguous_record_has_no_type() {
    let schema = compiled();
    let source = "FIND FIRST acct.\nDISPLAY acct.ka.";
    let semantic = analyzed(source, &schema);
    assert_eq!(answers(source, &semantic), ["acct=external", "ka=external"]);
    let found: Vec<_> = semantic.table_resolutions().values().collect();
    assert!(
        found
            .iter()
            .all(|(resolution, _)| matches!(resolution, TableResolution::Ambiguous { .. })),
        "{found:?}"
    );
    assert!(!found.is_empty());
}

#[test]
fn a_header_names_the_record_of_a_preselect_and_a_shared_query() {
    let schema = compiled();
    let preselect = "REPEAT PRESELECT EACH dba.acct:\nDISPLAY acct.ka.\nLEAVE.\nEND.";
    assert_eq!(field(&schema, preselect, "ka"), "resolved");
    let source = "DEFINE NEW SHARED QUERY qry FOR dbb.acct.";
    let semantic = analyzed(source, &schema);
    let found: Vec<_> = semantic.operand_resolutions().values().collect();
    let [(TableResolution::One(id), key)] = found.as_slice() else {
        panic!("{found:?}");
    };
    assert_eq!(schema.qualified_name(*id), "dbb.acct");
    assert_eq!(key_text(key), "in(dbb) acct");
}

#[test]
fn a_qualified_sequence_operand_records_no_lookup() {
    let schema = load(&[DBA, DBB], &[]);
    let semantic = analyzed("DISPLAY NEXT-VALUE(dbb.seqab).", &schema);
    assert!(semantic.sequence_resolutions().is_empty());
    assert!(semantic.unanswered_lookups().is_empty());
}
