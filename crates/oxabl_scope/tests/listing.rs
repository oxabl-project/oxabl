//! The LISTING parser and the comparison with the model, on synthetic
//! listings (`tests/listings/*.lst`, written by hand from the remembered
//! format, not by a compiler), and on the block rows of one compiler's
//! listing (`Locks.cls.lst`).

use std::path::Path;

use oxabl_scope::listing::{self, Disagreement};

fn dir() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests")
}

fn compare(name: &str) -> listing::Comparison {
    let df = std::fs::read_to_string(dir().join("fixtures/schema.df")).expect("schema.df");
    let source = std::fs::read_to_string(dir().join("listings").join(name)).expect("source");
    let lst = std::fs::read_to_string(dir().join("listings").join(format!("{name}.lst")))
        .expect("listing");
    listing::compare(&listing::parse(&lst), &model(name, &source, &df))
}

/// The model's blocks of `source`, the file `name`, against the schema `df`.
fn model(name: &str, source: &str, df: &str) -> Vec<listing::ModelBlock> {
    let schema = oxabl_schema::test_support::schema_from_df(df);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let scopes =
        oxabl_scope::analyze_file(program.statements, &program.pools, source, Some(&schema));
    let line_of = |at: u32| source[..at as usize].matches('\n').count() as u32 + 1;
    listing::model_blocks(
        &scopes,
        |span| Some((name.to_string(), line_of(span.start))),
        name,
    )
}

#[test]
fn a_listing_that_agrees_has_no_disagreement() {
    let c = compare("basic.p");
    assert_eq!(c.disagreements, Vec::new());
    assert_eq!(c.listing_blocks, 6);
    assert_eq!(c.model_blocks, 6);
    assert_eq!(c.matched, 6);
    assert_eq!(c.kind_agree, 6);
    assert_eq!(c.tran_agree, 6);
    assert_eq!(c.buffers_agree, 6);
    // The REPEAT's DO and the procedure are transaction blocks of their own
    // unit only, so the outermost reading agrees too.
    assert_eq!(c.tran_outermost_agree, 6);
}

const ORDER_HEAD: &str = "\
ADD TABLE \"OrderHead\"
ADD FIELD \"OrderNum\" OF \"OrderHead\" AS integer
ADD FIELD \"Total\" OF \"OrderHead\" AS decimal
";

/// Rule B3: the listing gives the buffer a method uses to the class block.
#[test]
fn a_compiler_listing_scopes_a_class_default_buffer_to_the_class() {
    let source = std::fs::read_to_string(dir().join("listings/Locks.cls")).expect("source");
    let lst = std::fs::read_to_string(dir().join("listings/Locks.cls.lst")).expect("listing");
    let c = listing::compare(
        &listing::parse(&lst),
        &model("Locks.cls", &source, ORDER_HEAD),
    );
    assert_eq!(c.disagreements, Vec::new());
    assert_eq!(
        (c.matched, c.kind_agree, c.tran_agree, c.buffers_agree),
        (3, 3, 3, 3)
    );
}

/// The same compiler gave a buffer the method defines to the method.
#[test]
fn a_buffer_a_method_defines_is_scoped_to_the_method() {
    let source = std::fs::read_to_string(dir().join("listings/Locks.cls"))
        .expect("source")
        .replace(
            "decimal):\n",
            "decimal):\n      define buffer OrderHead for OrderHead.\n",
        );
    let blocks = model("Locks.cls", &source, ORDER_HEAD);
    let buffers = |kind: &str| {
        let block = blocks.iter().find(|b| b.kind == kind).expect("a block");
        block.buffers.clone().expect("known buffers")
    };
    assert_eq!(buffers("Method"), ["orderhead"]);
    assert_eq!(buffers("Class"), Vec::<String>::new());
}

#[test]
fn every_disagreement_shows_both_sides() {
    let c = compare("disagree.p");
    assert_eq!(c.matched, 6);
    assert_eq!(c.tran_agree, 5);
    assert_eq!(c.buffers_agree, 5);
    assert_eq!(c.disagreements.len(), 2, "{:#?}", c.disagreements);
    let tran = c
        .disagreements
        .iter()
        .find_map(|d| match d {
            Disagreement::Transaction(l, m) => Some((l, m)),
            _ => None,
        })
        .expect("a transaction disagreement");
    assert_eq!((tran.0.line, tran.0.transaction), (14, true));
    assert_eq!(tran.1.transaction, Some(false));
    let buffers = c
        .disagreements
        .iter()
        .find_map(|d| match d {
            Disagreement::Buffers(l, m) => Some((l, m)),
            _ => None,
        })
        .expect("a buffer disagreement");
    assert_eq!(buffers.0.line, 5);
    assert_eq!(buffers.0.buffers, ["sports.Customer", "sports.Order"]);
    assert_eq!(
        buffers.1.buffers.as_deref(),
        Some(&["customer".to_string()][..])
    );
}

#[test]
fn the_parser_reads_pages_lists_and_spaced_file_names() {
    let text = std::fs::read_to_string(dir().join("listings/format.lst")).expect("listing");
    let l = listing::parse(&text);
    assert_eq!(l.blocks.len(), 3, "{:#?}", l.blocks);
    let main = &l.blocks[0];
    assert_eq!(
        (main.file.as_str(), main.line, main.transaction),
        ("a.p", 0, true)
    );
    assert_eq!(main.buffers, ["sports.Customer", "sports.Order"]);
    assert_eq!(main.frames, ["Unnamed"]);
    let inc = &l.blocks[1];
    assert_eq!(
        (inc.file.as_str(), inc.line, inc.kind.as_str()),
        ("inc/b.i", 12, "For")
    );
    assert_eq!(inc.label, "outer");
    assert_eq!(inc.buffers, ["ttLine", "sports.Item"]);
    let ip = &l.blocks[2];
    assert_eq!(ip.file, "C:\\My Work\\a.p");
    assert_eq!((ip.line, ip.label.as_str()), (40, "Procedure ip-name"));
}

#[test]
fn a_listing_without_a_block_table_has_no_blocks() {
    assert_eq!(
        listing::parse("{} Line Blk\n-- ---- ---\n      1     x = 1.\n")
            .blocks
            .len(),
        0
    );
}
