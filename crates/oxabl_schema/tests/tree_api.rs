//! The small accessors of the lossless tree: the keyword of a directive, the
//! text of an attribute and the place of a decoded byte. All inputs are
//! synthetic.

use oxabl_common::FileId;
use oxabl_schema::{AttributeValue, DfTree, Verb, parse_df_tree};

const TEXT: &str = "ADD TABLE \"t\"\n\
  LABEL \"a\"\"b\"\n\
  DUMP-NAME word\n\
  FROZEN\n\
UPDATE FIELD \"f\" OF \"t\"\n\
  FORMAT \"x(8)\"\n";

fn tree() -> DfTree {
    parse_df_tree(TEXT, FileId::new(1))
}

#[test]
fn a_verb_names_its_keyword() {
    for (verb, keyword) in [
        (Verb::Add, "ADD"),
        (Verb::Update, "UPDATE"),
        (Verb::Drop, "DROP"),
        (Verb::Rename, "RENAME"),
        (Verb::Change, "CHANGE"),
        (Verb::Annotation, "@"),
        (Verb::Unknown, "UNKNOWN"),
    ] {
        assert_eq!(verb.keyword(), keyword);
    }
}

#[test]
fn a_directive_gives_the_text_of_its_first_token() {
    let tree = tree();
    let keywords: Vec<_> = tree.directives().iter().map(|d| d.keyword(&tree)).collect();
    assert_eq!(keywords, ["ADD", "UPDATE"]);
}

#[test]
fn an_attribute_gives_its_text_from_its_keyword_to_its_last_token() {
    let tree = tree();
    let texts: Vec<_> = tree.directives()[0]
        .attributes
        .iter()
        .map(|a| tree.attribute_text(a))
        .collect();
    assert_eq!(texts, ["LABEL \"a\"\"b\"", "DUMP-NAME word", "FROZEN"]);
    let update = &tree.directives()[1].attributes[0];
    assert_eq!(tree.attribute_text(update), "FORMAT \"x(8)\"");
}

fn label_and_word(tree: &DfTree) -> (&oxabl_schema::Attribute, &oxabl_schema::Attribute) {
    let attributes = &tree.directives()[0].attributes;
    assert!(matches!(attributes[0].value, AttributeValue::Quoted(_)));
    assert!(matches!(attributes[1].value, AttributeValue::Word(_)));
    (&attributes[0], &attributes[1])
}

#[test]
fn a_decoded_byte_of_a_quoted_value_has_its_place_in_the_file() {
    let tree = tree();
    let (label, _) = label_and_word(&tree);
    // `"a""b"` decodes to `a"b`.
    assert_eq!(label.decoded(&tree).as_deref(), Some("a\"b"));
    let start = u32::try_from(TEXT.find("\"a\"\"b\"").unwrap()).unwrap();
    // After the opening quote: `a`, then the first quote of the pair, then `b`.
    assert_eq!(label.source_offset(&tree, 0), Some(start + 1));
    assert_eq!(label.source_offset(&tree, 1), Some(start + 2));
    assert_eq!(label.source_offset(&tree, 2), Some(start + 4));
    // The end of the value gives the byte after it: the closing quote.
    assert_eq!(label.source_offset(&tree, 3), Some(start + 5));
    assert_eq!(label.source_offset(&tree, 4), None);
    assert_eq!(label.source_offset(&tree, 100), None);
}

#[test]
fn a_decoded_byte_of_a_word_has_its_place_in_the_file() {
    let tree = tree();
    let (_, word) = label_and_word(&tree);
    assert_eq!(word.decoded(&tree).as_deref(), Some("word"));
    let start = u32::try_from(TEXT.find("word").unwrap()).unwrap();
    for offset in 0..4 {
        assert_eq!(word.source_offset(&tree, offset), Some(start + offset));
    }
    assert_eq!(word.source_offset(&tree, 4), Some(start + 4));
    assert_eq!(word.source_offset(&tree, 5), None);
}

#[test]
fn a_value_with_no_decoded_text_has_no_place() {
    let tree = tree();
    let flag = &tree.directives()[0].attributes[2];
    assert_eq!(flag.value, AttributeValue::Flag);
    assert_eq!(flag.decoded(&tree), None);
    assert_eq!(flag.source_offset(&tree, 0), None);
}

#[test]
fn a_quoted_value_with_quotes_at_its_ends_only() {
    let tree = parse_df_tree("ADD TABLE \"t\"\n  LABEL \"\"\"\"\n", FileId::new(1));
    let label = &tree.directives()[0].attributes[0];
    // `""""` is the string `"`.
    assert_eq!(label.decoded(&tree).as_deref(), Some("\""));
    let start = u32::try_from(tree.text().find("\"\"\"\"").unwrap()).unwrap();
    assert_eq!(label.source_offset(&tree, 0), Some(start + 1));
    assert_eq!(label.source_offset(&tree, 1), Some(start + 3));
    assert_eq!(label.source_offset(&tree, 2), None);
}
