//! `declared_name` lexes a class source only as far as the statement that
//! names it. A build asks for the name of every class unit on every plan, so a
//! lex of the whole body is the largest cost of a plan with no change.

use oxabl_index::declared::{Declared, declared_name};
use oxabl_lexer::lex_counts;

fn lexed_bytes(source: &str) -> (Declared, usize) {
    let (_, before, _) = lex_counts();
    let declared = declared_name(source);
    let (_, after, _) = lex_counts();
    (declared, after - before)
}

#[test]
fn only_the_head_of_a_class_is_lexed() {
    let header =
        "/* a header comment */\nUSING Progress.Lang.*.\n\nCLASS app.sub.Foo INHERITS Base:\n";
    let method = "  METHOD PUBLIC VOID Run():\n    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n    DO i = 1 TO 10:\n      MESSAGE \"x\" i.\n    END.\n  END METHOD.\n";
    let source = format!("{header}{}END CLASS.\n", method.repeat(1_000));
    let (declared, lexed) = lexed_bytes(&source);
    assert_eq!(declared, Declared::Name("app.sub.Foo".to_string()));
    assert!(
        lexed < header.len() + 64,
        "lexed {lexed} of {} bytes",
        source.len()
    );

    // A source with no such statement is still read to its end.
    let source = format!("{}\n", method.repeat(100));
    let (declared, lexed) = lexed_bytes(&source);
    assert_eq!(declared, Declared::Absent);
    assert_eq!(lexed, source.len());
}
