//! A record block directly in a class body. The compiler refuses it, but the
//! parser accepts it, and a person types it before the method around it.

const SCHEMA: &str = "ADD TABLE \"Item\"\nADD FIELD \"Num\" OF \"Item\" AS integer\n";

fn refs_of_item(header: &str) -> String {
    let source = format!("CLASS a.B:\n  {header}\n  END.\nEND CLASS.\n");
    let schema = oxabl_schema::test_support::schema_from_df(SCHEMA);
    let tokens = oxabl_lexer::tokenize(&source);
    let program = oxabl_parser::Parser::new(&tokens, &source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let dump =
        oxabl_scope::analyze_file(program.statements, &program.pools, &source, Some(&schema))
            .dump(&source);
    dump.lines()
        .find(|line| line.starts_with("buffer Item"))
        .unwrap_or_else(|| panic!("no buffer for `{header}`:\n{dump}"))
        .to_string()
}

#[test]
fn the_records_of_a_block_in_a_class_body_are_references() {
    for (header, refs) in [
        ("FOR EACH Item NO-LOCK:", 1),
        ("FOR EACH Item NO-LOCK WHERE Item.Num > 1:", 2),
        ("FOR FIRST Item NO-LOCK:", 1),
        ("FOR Item NO-LOCK:", 1),
        ("DO FOR Item:", 1),
        ("DO PRESELECT EACH Item NO-LOCK:", 1),
        ("REPEAT FOR Item:", 1),
        ("REPEAT PRESELECT EACH Item NO-LOCK:", 1),
    ] {
        let line = refs_of_item(header);
        assert!(line.ends_with(&format!("refs={refs}")), "{header}: {line}");
    }
}
