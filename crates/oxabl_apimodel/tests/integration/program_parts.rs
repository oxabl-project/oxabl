//! The routines, shared definitions and data that a procedure file holds.

use oxabl_apimodel::{Access, SharedKind, SharedScope};

use super::*;

#[test]
fn each_kind_of_shared_object_is_named() {
    let model = model(&[(
        "src/a.p",
        "define temp-table tt field f as integer.\n\
         define new shared variable v as integer.\n\
         define new shared buffer b for tt.\n\
         define new shared temp-table st field f as integer.\n\
         define new shared work-table wt field f as integer.\n\
         define new shared workfile wf field f as integer.\n\
         define new shared dataset ds for tt.\n\
         define new global shared data-source src for tt.\n\
         define new shared stream s.\n\
         define shared query q for tt.\n\
         define shared browse br query q display tt.f with 5 down.\n\
         define shared frame fr.\n",
    )]);
    let found: Vec<_> = program(&model, "src/a.p")
        .shared
        .iter()
        .map(|s| (s.name.as_str(), s.kind, s.scope))
        .collect();
    let (new, shared) = (SharedScope::New, SharedScope::Shared);
    assert_eq!(
        found,
        [
            ("v", SharedKind::Variable, new),
            ("b", SharedKind::Buffer, new),
            ("st", SharedKind::TempTable, new),
            ("wt", SharedKind::WorkTable, new),
            ("wf", SharedKind::WorkTable, new),
            ("ds", SharedKind::Dataset, new),
            ("src", SharedKind::DataSource, SharedScope::NewGlobal),
            ("s", SharedKind::Stream, new),
            ("q", SharedKind::Query, shared),
            ("br", SharedKind::Browse, shared),
            ("fr", SharedKind::Frame, shared),
        ]
    );
}

#[test]
fn a_definition_in_a_block_of_the_main_block_belongs_to_the_program() {
    let table = |name: &str| format!("define temp-table {name} field f as integer.");
    let text = format!(
        "if true then do:\n  {}\nend.\nelse do:\n  {}\nend.\n\
         case 1:\n  when 1 then do:\n    {}\n  end.\n  otherwise do:\n    {}\n  end.\nend case.\n\
         outer:\ndo:\n  {}\nend.\n",
        table("inThen"),
        table("inElse"),
        table("inWhen"),
        table("inOtherwise"),
        table("inLabel"),
    );
    let model = model(&[("src/a.p", &text)]);
    let names: Vec<_> = program(&model, "src/a.p")
        .data
        .iter()
        .map(|d| d.name.as_str())
        .collect();
    assert_eq!(
        names,
        ["inThen", "inElse", "inWhen", "inOtherwise", "inLabel"]
    );
}

#[test]
fn a_routine_is_public_unless_it_says_private() {
    let model = model(&[(
        "src/a.p",
        "procedure p:\nend procedure.\n\
         procedure q private:\nend procedure.\n\
         function f returns integer ():\nend function.\n\
         function g returns integer private ():\nend function.\n",
    )]);
    let found: Vec<_> = program(&model, "src/a.p")
        .routines
        .iter()
        .map(|r| (r.name.as_str(), r.access))
        .collect();
    assert_eq!(
        found,
        [
            ("p", Access::Public),
            ("q", Access::Private),
            ("f", Access::Public),
            ("g", Access::Private),
        ]
    );
}
