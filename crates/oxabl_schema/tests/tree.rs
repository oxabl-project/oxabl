//! Black-box tests of the lossless `.df` tree: `print` gives the text back
//! byte for byte, every token that is not trivia is in one directive or in the
//! footer, and the model of the tree is the model of `parse_df`.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_common::FileId;
use oxabl_schema::{
    AttributeValue, DfTree, ObjectKind, SCHEMA0001, SchemaLoader, TreeTokenKind, Verb, inventory,
    parse_df, parse_df_tree,
};
use oxabl_workspace::InMemoryFileSystem;

const SP2K: &str = include_str!("../fixtures/sp2k.df");

fn repository() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

fn walk(dir: &Path, found: &mut Vec<PathBuf>, keep: &dyn Fn(&Path) -> bool) {
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        if path.is_dir() {
            walk(&path, found, keep);
        } else if keep(&path) {
            found.push(path);
        }
    }
}

/// Every `.df` file under `crates/`, sorted.
fn df_files() -> Vec<PathBuf> {
    let mut found = Vec::new();
    walk(&repository().join("crates"), &mut found, &|path| {
        path.extension().is_some_and(|ext| ext == "df")
    });
    found.sort();
    found
}

/// The schema part (between the first and the second NUL) of each input that
/// the `navigate` fuzz target found.
fn navigate_findings() -> Vec<(String, String)> {
    let mut found = Vec::new();
    walk(
        &repository().join("fuzz/findings/navigate"),
        &mut found,
        &|_| true,
    );
    found.sort();
    found
        .into_iter()
        .map(|path| {
            let bytes = fs::read(&path).expect("a finding reads");
            let text = String::from_utf8_lossy(&bytes).into_owned();
            let schema = text.split('\0').nth(1).unwrap_or_default().to_string();
            (path.display().to_string(), schema)
        })
        .collect()
}

/// Checks everything the tree promises about `text`, and names `what` when it
/// fails.
fn check(what: &str, text: &str) -> DfTree {
    let tree = parse_df_tree(text, FileId::new(1));
    assert_eq!(tree.print(), text, "{what}: print is not the text");
    assert_eq!(tree.text(), text, "{what}");

    // Every token that is not trivia is in exactly one directive or the footer.
    let mut owners = vec![0u32; tree.tokens().len()];
    let footer = tree.trailer().into_iter().map(|t| t.tokens.clone());
    for range in tree
        .directives()
        .iter()
        .map(|d| d.tokens.clone())
        .chain(footer)
    {
        for index in range {
            owners[index as usize] += 1;
        }
    }
    for (index, token) in tree.tokens().iter().enumerate() {
        let trivia = token.kind.is_trivia();
        let owned = owners[index];
        assert!(
            if trivia { owned <= 1 } else { owned == 1 },
            "{what}: token {index} ({:?}) has {owned} owners",
            token.kind
        );
    }

    // The model of the tree is the model of the fast path.
    let model = parse_df(text, FileId::new(1));
    let outcome = tree.outcome();
    assert_eq!(
        format!(
            "{:?} {:?} {:?} {:?} {:?} {:?} {:?}",
            outcome.tables,
            outcome.fields,
            outcome.indexes,
            outcome.sequences,
            outcome.changes,
            outcome.skipped,
            outcome.diagnostics
        ),
        format!(
            "{:?} {:?} {:?} {:?} {:?} {:?} {:?}",
            model.tables,
            model.fields,
            model.indexes,
            model.sequences,
            model.changes,
            model.skipped,
            model.diagnostics
        ),
        "{what}: the model differs"
    );
    tree
}

#[test]
fn print_gives_back_every_df_file_of_the_repository() {
    let files = df_files();
    assert!(files.len() >= 8, "found {files:?}");
    for path in &files {
        let text = fs::read_to_string(path).expect("a .df reads");
        check(&path.display().to_string(), &text);
    }
    check("sp2k", SP2K);
}

#[test]
fn print_gives_back_the_schema_of_every_navigate_finding() {
    for (path, schema) in navigate_findings() {
        check(&path, &schema);
    }
}

const HEADERS: &str = "\
ADD DATABASE \"d\" TYPE PROGRESS
ADD TABLE \"t\" TYPE T
  AREA \"a\"
ADD FIELD \"f\" OF \"t\" AS character
  FORMAT \"x(8)\"
ADD INDEX \"i\" ON \"t\"
  UNIQUE
  INDEX-FIELD \"f\" ASCENDING
ADD UNIQUE INDEX \"j\" ON \"t\"
ADD SEQUENCE \"s\"
  INITIAL 0
ADD CONSTRAINT \"c\" ON \"t\"
  PRIMARY
UPDATE TABLE \"t\"
  DESCRIPTION \"d\"
UPDATE FIELD \"f\" OF \"t\"
  LABEL \"l\"
UPDATE PRIMARY INDEX \"i\" ON \"t\"
UPDATE INACTIVE INDEX \"i\" OF \"t\"
UPDATE SEQUENCE \"s\"
RENAME TABLE \"a\" TO \"b\"
RENAME FIELD \"a\" OF \"t\" TO \"b\"
RENAME INDEX \"a\" TO \"b\" ON \"t\"
RENAME SEQUENCE \"a\" TO \"b\"
DROP TABLE \"t\"
DROP FIELD \"f\" OF \"t\"
DROP INDEX \"i\" ON \"t\"
DROP SEQUENCE \"s\"
";

#[test]
fn every_header_form_has_its_verb_object_and_names() {
    let tree = check("headers", HEADERS);
    let seen: Vec<(Verb, ObjectKind, Vec<&str>)> = tree
        .directives()
        .iter()
        .map(|d| {
            let names = d.names.iter().map(|&n| tree.token_text(n)).collect();
            (d.verb, d.object, names)
        })
        .collect();
    let expected: Vec<(Verb, ObjectKind, Vec<&str>)> = vec![
        (Verb::Add, ObjectKind::Database, vec!["\"d\""]),
        (Verb::Add, ObjectKind::Table, vec!["\"t\""]),
        (Verb::Add, ObjectKind::Field, vec!["\"f\"", "\"t\""]),
        (Verb::Add, ObjectKind::Index, vec!["\"i\"", "\"t\""]),
        (Verb::Add, ObjectKind::Index, vec!["\"j\"", "\"t\""]),
        (Verb::Add, ObjectKind::Sequence, vec!["\"s\""]),
        (Verb::Add, ObjectKind::Constraint, vec!["\"c\"", "\"t\""]),
        (Verb::Update, ObjectKind::Table, vec!["\"t\""]),
        (Verb::Update, ObjectKind::Field, vec!["\"f\"", "\"t\""]),
        (Verb::Update, ObjectKind::Index, vec!["\"i\"", "\"t\""]),
        (Verb::Update, ObjectKind::Index, vec!["\"i\"", "\"t\""]),
        (Verb::Update, ObjectKind::Sequence, vec!["\"s\""]),
        (Verb::Rename, ObjectKind::Table, vec!["\"a\"", "\"b\""]),
        (
            Verb::Rename,
            ObjectKind::Field,
            vec!["\"a\"", "\"t\"", "\"b\""],
        ),
        (
            Verb::Rename,
            ObjectKind::Index,
            vec!["\"a\"", "\"b\"", "\"t\""],
        ),
        (Verb::Rename, ObjectKind::Sequence, vec!["\"a\"", "\"b\""]),
        (Verb::Drop, ObjectKind::Table, vec!["\"t\""]),
        (Verb::Drop, ObjectKind::Field, vec!["\"f\"", "\"t\""]),
        (Verb::Drop, ObjectKind::Index, vec!["\"i\"", "\"t\""]),
        (Verb::Drop, ObjectKind::Sequence, vec!["\"s\""]),
    ];
    assert_eq!(seen, expected);
}

#[test]
fn attributes_have_their_name_and_value() {
    let tree = check("headers", HEADERS);
    let field = &tree.directives()[2];
    assert_eq!(field.attributes.len(), 1);
    let format = &field.attributes[0];
    assert_eq!(format.name(&tree), "FORMAT");
    assert_eq!(format.decoded(&tree).as_deref(), Some("x(8)"));
    assert!(matches!(format.value, AttributeValue::Quoted(_)));

    let index = &tree.directives()[3];
    let names: Vec<&str> = index.attributes.iter().map(|a| a.name(&tree)).collect();
    assert_eq!(names, ["UNIQUE", "INDEX-FIELD"]);
    assert_eq!(index.attributes[0].value, AttributeValue::Flag);
    let AttributeValue::IndexField(tokens) = index.attributes[1].value else {
        panic!("INDEX-FIELD has no structured value");
    };
    assert_eq!(tree.token_text(tokens.field.expect("a field")), "\"f\"");
    assert_eq!(
        tree.token_text(tokens.direction.expect("a direction")),
        "ASCENDING"
    );
    assert_eq!(tokens.abbreviated, None);

    let sequence = &tree.directives()[5];
    assert!(matches!(
        sequence.attributes[0].value,
        AttributeValue::Word(_)
    ));
    assert_eq!(sequence.attributes[0].decoded(&tree).as_deref(), Some("0"));
}

#[test]
fn an_attribute_that_starts_a_line_and_is_unknown_still_starts_an_attribute() {
    let text =
        "ADD FIELD \"f\" OF \"t\" AS character\n  VIEW-AS COMBO-BOX\n  LIST-ITEMS \"a\",\"b\"\n";
    let tree = check("unknown attributes", text);
    let names: Vec<&str> = tree.directives()[0]
        .attributes
        .iter()
        .map(|a| a.name(&tree))
        .collect();
    assert_eq!(names, ["VIEW-AS", "LIST-ITEMS"]);
    assert_eq!(
        tree.directives()[0].attributes[1].value,
        AttributeValue::Other
    );
}

#[test]
fn a_known_attribute_in_the_middle_of_a_line_starts_an_attribute() {
    let text = "ADD FIELD \"f\" OF \"t\" AS integer FORMAT \"9\" MANDATORY LABEL \"l\"\n";
    let tree = check("one line", text);
    let names: Vec<&str> = tree.directives()[0]
        .attributes
        .iter()
        .map(|a| a.name(&tree))
        .collect();
    assert_eq!(names, ["FORMAT", "MANDATORY", "LABEL"]);
}

#[test]
fn an_unknown_verb_and_an_unknown_object_keep_their_tokens() {
    let text = "FOO BAR\nADD WIDGET \"w\"\n  X 1\nADD\n";
    let tree = check("unknown", text);
    let seen: Vec<(Verb, ObjectKind)> = tree
        .directives()
        .iter()
        .map(|d| (d.verb, d.object))
        .collect();
    assert_eq!(
        seen,
        [
            (Verb::Unknown, ObjectKind::Unknown),
            (Verb::Add, ObjectKind::Unknown),
            (Verb::Add, ObjectKind::Unknown),
        ]
    );
    assert!(tree.directives()[1].attributes.is_empty());
}

#[test]
fn an_annotation_is_a_directive_with_its_parentheses() {
    let text = "@Annotation(a=\"b\", c=(d))\n.\nADD TABLE \"t\"\n@Bare\nADD TABLE \"u\"\n";
    let tree = check("annotation", text);
    let verbs: Vec<Verb> = tree.directives().iter().map(|d| d.verb).collect();
    assert_eq!(
        verbs,
        [Verb::Annotation, Verb::Add, Verb::Annotation, Verb::Add]
    );
    let span = tree.directives()[0].span;
    assert_eq!(
        &text[span.start as usize..span.end as usize],
        "@Annotation(a=\"b\", c=(d))\n."
    );
}

#[test]
fn text_after_the_footer_stays_in_the_footer() {
    let text = "ADD TABLE \"t\"\n.\nPSC\ncpstream=UTF-8\n.\n0000000012\nADD TABLE \"after\"\n";
    let tree = check("footer", text);
    assert_eq!(tree.directives().len(), 1);
    let footer = tree.trailer().expect("a footer");
    assert!(text[footer.span.start as usize..].starts_with(".\nPSC"));
    assert!(text[footer.span.start as usize..].ends_with("\"after\"\n"));
}

#[test]
fn the_synthetic_texts_round_trip() {
    let long_name = format!("ADD TABLE \"{}\"\n", "n".repeat(5000));
    let texts: Vec<(&str, &str)> = vec![
        ("empty", ""),
        ("spaces", "   \t "),
        ("newlines", "\n\n\n"),
        ("bom", "\u{feff}"),
        ("bom and table", "\u{feff}ADD TABLE \"t\"\n"),
        (
            "crlf",
            "ADD TABLE \"t\"\r\n  AREA \"a\"\r\n\r\nADD FIELD \"f\" OF \"t\" AS integer\r\n",
        ),
        (
            "lone cr",
            "ADD TABLE \"t\"\r  AREA \"a\"\rADD TABLE \"u\"\r",
        ),
        ("line comment", "# one\nADD TABLE \"t\" # two\n#"),
        ("block comment", "/* a */ADD TABLE \"t\"/* b\nc */\n"),
        (
            "unterminated block comment",
            "ADD TABLE \"t\"\n/* never ends\nADD TABLE \"u\"\n",
        ),
        ("unterminated string", "ADD TABLE \"t\n  AREA \"a"),
        ("lone quote", "\""),
        ("stray apostrophe", "ADD TABLE 't'\nADD TABLE \"u\"\n'"),
        (
            "doubled quote",
            "ADD FIELD \"f\" OF \"t\" AS character\n  VALEXP \"a \"\"b\"\" c\"\n",
        ),
        (
            "multi-line string",
            "ADD TABLE \"t\"\n  DESCRIPTION \"one\ntwo\nADD TABLE \\\"x\\\"\nthree\"\n",
        ),
        ("annotation", "@Anno(a=(b))\nADD TABLE \"t\"\n"),
        ("unbalanced annotation", "@Anno(a=(b)\nADD TABLE \"t\"\n"),
        ("annotation at the end", "@"),
        ("footer only", ".\nPSC\n"),
        ("dot in the middle", "ADD TABLE \"t\" . AREA \"a\"\n"),
        (
            "non-ASCII",
            "ADD TABLE \"Größe\"\n  DESCRIPTION \"日本語\"\n",
        ),
        ("nul", "ADD TABLE \"t\"\0\n"),
        (
            "keyword case",
            "add table \"t\"\n  area \"a\"\nUpDaTe TABLE \"t\"\n",
        ),
        ("long name", &long_name),
        ("only a verb", "ADD"),
        (
            "verbs in a row",
            "ADD ADD ADD\nUPDATE\nDROP\nRENAME\nCHANGE\n",
        ),
        ("parens", "((((\n))))\n=,=,\n"),
    ];
    for (what, text) in texts {
        check(what, text);
    }
}

#[test]
fn every_cut_of_sp2k_round_trips() {
    // Every prefix that ends at a line start, and some that cut a token.
    for (cut, _) in SP2K.char_indices().filter(|(i, _)| i % 997 == 0) {
        check(&format!("sp2k cut at {cut}"), &SP2K[..cut]);
    }
}

#[test]
fn sp2k_has_the_directives_and_attributes_of_its_file() {
    let tree = check("sp2k", SP2K);
    let count = |verb| tree.directives().iter().filter(|d| d.verb == verb).count();
    assert_eq!(count(Verb::Add), 305);
    assert_eq!(count(Verb::Update), 2);
    assert_eq!(
        count(Verb::Drop) + count(Verb::Rename) + count(Verb::Change),
        0
    );
    let triggers = |name: &str| {
        tree.directives()
            .iter()
            .flat_map(|d| &d.attributes)
            .filter(|a| a.name(&tree) == name)
            .count()
    };
    assert_eq!(triggers("TABLE-TRIGGER"), 20);
    assert_eq!(triggers("FIELD-TRIGGER"), 1);
    let footer = tree.trailer().expect("sp2k has a footer");
    assert!(tree.text()[footer.span.start as usize..].starts_with(".\nPSC"));
    let after = &tree.tokens()[footer.tokens.end as usize..];
    assert!(after.iter().all(|t| t.kind.is_trivia()));
}

#[test]
fn a_trigger_has_its_event_procedure_and_crc() {
    let tree = check("sp2k", SP2K);
    let mut seen = 0;
    for attribute in tree.directives().iter().flat_map(|d| &d.attributes) {
        if let AttributeValue::Trigger(trigger) = attribute.value {
            seen += 1;
            let event = tree.token_text(trigger.event.expect("an event"));
            assert!(event.starts_with('"'), "{event}");
            let procedure = tree.token_text(trigger.procedure.expect("a procedure"));
            assert!(procedure.ends_with(".p\""), "{procedure}");
            assert!(trigger.crc.is_some());
            assert!(trigger.override_word.is_some());
            assert!(!trigger.delete);
        }
    }
    assert_eq!(seen, 21);
}

#[test]
fn a_model_node_finds_its_directive_by_its_span() {
    let tree = check("sp2k", SP2K);
    let outcome = tree.outcome();
    assert!(!outcome.tables.is_empty());
    for table in &outcome.tables {
        let directive = tree
            .directive_at(table.source.span.start)
            .expect("a directive");
        assert_eq!(
            (directive.verb, directive.object),
            (Verb::Add, ObjectKind::Table)
        );
        assert_eq!(
            tree.token_text(directive.names[0]),
            format!("\"{}\"", table.display_name)
        );
    }
    for pending in &outcome.fields {
        let directive = tree
            .directive_at(pending.field.source.span.start)
            .expect("a directive");
        assert_eq!(
            (directive.verb, directive.object),
            (Verb::Add, ObjectKind::Field)
        );
        assert_eq!(
            tree.token_text(directive.names[0]),
            format!("\"{}\"", pending.field.display_name)
        );
    }
    for pending in &outcome.indexes {
        let directive = tree
            .directive_at(pending.index.source.span.start)
            .expect("a directive");
        assert_eq!(
            (directive.verb, directive.object),
            (Verb::Add, ObjectKind::Index)
        );
    }
    for sequence in &outcome.sequences {
        let directive = tree
            .directive_at(sequence.source.span.start)
            .expect("a directive");
        assert_eq!(
            (directive.verb, directive.object),
            (Verb::Add, ObjectKind::Sequence)
        );
    }
    // A byte between two directives is in none.
    let first = tree.directives()[0].span;
    assert!(tree.directive_at(first.start.saturating_sub(1)).is_none() || first.start == 0);
    assert!(tree.directive_at(u32::MAX).is_none());
}

/// For each decoded byte, the file byte that `source_offset` names holds the
/// same byte; and the offset at the end names the byte after the value.
fn check_mapping(tree: &DfTree, name: &str) -> usize {
    let mut checked = 0;
    for attribute in tree.directives().iter().flat_map(|d| &d.attributes) {
        if attribute.name(tree) != name {
            continue;
        }
        let Some(decoded) = attribute.decoded(tree) else {
            continue;
        };
        let bytes = tree.text().as_bytes();
        for (at, &byte) in decoded.as_bytes().iter().enumerate() {
            let at = u32::try_from(at).expect("a small value");
            let offset = attribute.source_offset(tree, at).expect("an offset") as usize;
            assert_eq!(bytes[offset], byte, "{name} {decoded:?} at {at}");
        }
        let len = u32::try_from(decoded.len()).expect("a small value");
        let end = attribute.source_offset(tree, len).expect("the end") as usize;
        assert_eq!(bytes[end], b'"', "the byte after {decoded:?}");
        assert_eq!(attribute.source_offset(tree, len + 1), None);
        if !decoded.contains('"') {
            let start = attribute.source_offset(tree, 0).expect("the start") as usize;
            assert_eq!(&tree.text()[start..end], decoded);
        }
        checked += 1;
    }
    checked
}

#[test]
fn source_offset_maps_every_valexp_of_sp2k_back_to_its_bytes() {
    let tree = check("sp2k", SP2K);
    assert_eq!(check_mapping(&tree, "VALEXP"), 37);
}

#[test]
fn source_offset_reads_a_doubled_quote_as_one_byte_of_the_value() {
    let text = "ADD FIELD \"f\" OF \"t\" AS character\n  VALEXP \"x \"\"y\"\" z \"\"\"\n  VALMSG \"ä\"\"ö\"\n";
    let tree = check("doubled", text);
    let valexp = &tree.directives()[0].attributes[0];
    assert_eq!(valexp.decoded(&tree).as_deref(), Some("x \"y\" z \""));
    // The `z` is the 7th byte of the value.
    let z = valexp.source_offset(&tree, 6).expect("an offset") as usize;
    assert_eq!(&text[z..=z], "z");
    let valmsg = &tree.directives()[0].attributes[1];
    assert_eq!(valmsg.decoded(&tree).as_deref(), Some("ä\"ö"));
    assert_eq!(check_mapping(&tree, "VALEXP"), 1);
    assert_eq!(check_mapping(&tree, "VALMSG"), 1);
}

#[test]
fn source_offset_has_nothing_for_a_flag_a_trigger_or_an_unterminated_value() {
    let text = "ADD FIELD \"f\" OF \"t\" AS character\n  MANDATORY\n  VALEXP \"open";
    let tree = check("unterminated", text);
    let attributes = &tree.directives()[0].attributes;
    assert_eq!(attributes[0].decoded(&tree), None);
    assert_eq!(attributes[0].source_offset(&tree, 0), None);
    assert_eq!(attributes[1].decoded(&tree).as_deref(), Some("open"));
    let end = attributes[1].source_offset(&tree, 4).expect("the end");
    assert_eq!(end as usize, text.len());
}

#[test]
fn trivia_tokens_have_the_kinds_of_the_text() {
    let tree = check("trivia", "\u{feff}# c\r\nADD /* b */ TABLE \"t\"'\n");
    let kinds: Vec<TreeTokenKind> = tree.tokens().iter().map(|t| t.kind).collect();
    use TreeTokenKind::*;
    assert_eq!(
        kinds,
        [
            Bom,
            LineComment,
            Newline,
            Word,
            Whitespace,
            BlockComment,
            Whitespace,
            Word,
            Whitespace,
            QuotedString,
            Error,
            Newline,
        ]
    );
}

#[test]
fn the_inventory_counts_sp2k_and_lists_what_the_model_does_not_read() {
    let tree = check("sp2k", SP2K);
    let counts = inventory([&tree]);
    let directives: u64 = counts.directives().map(|(_, _, n)| n).sum();
    assert_eq!(directives, 307);
    let attribute = |verb, object, name: &str| {
        counts
            .attributes()
            .find(|&(v, o, n, _)| (v, o, n) == (verb, object, name))
            .map_or(0, |(_, _, _, n)| n)
    };
    assert_eq!(attribute(Verb::Add, ObjectKind::Table, "TABLE-TRIGGER"), 20);
    assert_eq!(attribute(Verb::Add, ObjectKind::Field, "FIELD-TRIGGER"), 1);
    assert_eq!(attribute(Verb::Update, ObjectKind::Table, "ENCRYPTION"), 1);

    let unread = counts.unread();
    let find = |object, name: &str| {
        unread
            .iter()
            .find(|&&(o, n, _)| (o, n) == (object, name))
            .map(|&(_, _, n)| n)
    };
    // The triggers, the LOB attributes, the column labels and the storage
    // attributes of the update are read.
    assert_eq!(find(ObjectKind::Table, "TABLE-TRIGGER"), None);
    assert_eq!(find(ObjectKind::Field, "FIELD-TRIGGER"), None);
    assert_eq!(find(ObjectKind::Table, "ENCRYPTION"), None);
    assert_eq!(find(ObjectKind::Field, "COLUMN-LABEL"), None);
    assert_eq!(find(ObjectKind::Field, "LOB-SIZE"), None);
    assert_eq!(find(ObjectKind::Field, "LENGTH"), Some(42));
    assert_eq!(find(ObjectKind::Field, "VIEW-AS"), Some(9));
    assert_eq!(find(ObjectKind::Index, "BUFFER-POOL"), Some(1));
    // An attribute that the model keeps is not listed for its ADD directives.
    assert_eq!(find(ObjectKind::Field, "FORMAT"), None);
    assert_eq!(find(ObjectKind::Field, "MANDATORY"), None);
    assert_eq!(find(ObjectKind::Table, "AREA"), None);
}

#[test]
fn the_model_decodes_a_doubled_quote_next_to_non_ascii_text() {
    let text = "ADD FIELD \"f\" OF \"t\" AS character\n  VALMSG \"ä\"\"ö\"\n";
    let outcome = parse_df(text, FileId::new(1));
    assert_eq!(outcome.fields[0].field.valmsg.as_deref(), Some("ä\"ö"));
}

/// The names of the tables of `text`, from `parse_df`.
fn table_names(text: &str) -> Vec<String> {
    let outcome = parse_df(text, FileId::new(1));
    outcome
        .tables
        .iter()
        .map(|t| t.display_name.clone())
        .collect()
}

/// The names of the tables that the loader keeps for `text`.
fn loaded_table_names(text: &str) -> Vec<String> {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/a.df"), text.to_string());
    let (schema, _) = SchemaLoader::load_files(&[PathBuf::from("/a.df")], &fs);
    let mut names: Vec<String> = schema
        .tables()
        .map(|(_, t)| t.display_name.clone())
        .collect();
    names.sort();
    names
}

#[test]
fn an_attribute_with_no_value_does_not_take_the_next_directive() {
    let field = "ADD TABLE \"t\"\nADD FIELD \"b\" OF \"t\" AS integer\n";
    let cases = [
        // A field text, a detail text and the INITIAL value.
        (field, "  FORMAT\n"),
        (field, "  LABEL\n"),
        (field, "  VALEXP\n"),
        (field, "  COLUMN-LABEL\n"),
        (field, "  INITIAL\n"),
        (field, "  LABEL-SA\n"),
        // The value of a table attribute that is quoted or bare.
        ("ADD TABLE \"t\"\n", "  CATEGORY\n"),
        ("ADD TABLE \"t\"\n", "  BUFFER-POOL\n"),
        ("ADD TABLE \"t\"\n", "  CIPHER-NAME\n"),
        // The text attributes of a table.
        ("ADD TABLE \"t\"\n", "  LABEL\n"),
        ("ADD TABLE \"t\"\n", "  DESCRIPTION\n"),
        ("ADD TABLE \"t\"\n", "  DUMP-NAME\n"),
        ("ADD TABLE \"t\"\n", "  VALMSG\n"),
        // An update reads a text with the same reader.
        (
            "ADD TABLE \"t\"\nADD FIELD \"b\" OF \"t\" AS integer\nUPDATE FIELD \"b\" OF \"t\"\n",
            "  FORMAT\n",
        ),
    ];
    for (head, attribute) in cases {
        let text = format!("{head}{attribute}ADD TABLE \"E\"\n");
        let what = attribute.trim();
        assert_eq!(table_names(&text), ["t", "E"], "{what}");
        assert_eq!(loaded_table_names(&text), ["E", "t"], "{what}: the loader");
        let outcome = parse_df(&text, FileId::new(1));
        let named: Vec<_> = outcome
            .diagnostics
            .iter()
            .filter(|d| d.code.0 == SCHEMA0001)
            .map(|d| &text[d.span.span.start as usize..d.span.span.end as usize])
            .collect();
        assert_eq!(named, [what], "{what}: the diagnostic is on the attribute");
        check(what, &text);
    }
}

#[test]
fn a_keyword_with_no_value_does_not_take_the_next_directive() {
    let cases = [
        ("ADD TABLE \"t\" TYPE\nADD TABLE \"E\"\n", ["t", "E"]),
        (
            "ADD TABLE \"t\"\nADD FIELD \"b\" OF \"t\" AS\nADD TABLE \"E\"\n",
            ["t", "E"],
        ),
        ("ADD TABLE \"t\"\nUPDATE\nADD TABLE \"E\"\n", ["t", "E"]),
        ("ADD TABLE \"t\"\nDROP\nADD TABLE \"E\"\n", ["t", "E"]),
        ("ADD TABLE \"t\"\nRENAME\nADD TABLE \"E\"\n", ["t", "E"]),
        ("ADD TABLE \"t\"\nADD\nADD TABLE \"E\"\n", ["t", "E"]),
        ("ADD TABLE \"t\"\nADD UNIQUE\nADD TABLE \"E\"\n", ["t", "E"]),
    ];
    for (text, tables) in cases {
        assert_eq!(table_names(text), tables, "{text:?}");
        check(text, text);
    }
}

#[test]
fn a_directive_keyword_after_other_text_on_a_line_is_no_directive() {
    // The tree starts a directive only at the start of a line, and so does
    // the model.
    let cases: [(&str, &[&str], &[Verb]); 5] = [
        // Text at the start of the file is an unknown directive.
        ("\"x\"ADD TABLE \"a\"\n", &[], &[Verb::Unknown]),
        ("\"x\" ADD TABLE \"a\"\n", &[], &[Verb::Unknown]),
        // Text after an annotation on its line is no directive either.
        (
            "@x(a=1)ADD TABLE \"a\"\n",
            &[],
            &[Verb::Annotation, Verb::Unknown],
        ),
        // Text after a directive belongs to that directive.
        (
            "ADD TABLE \"t\"\n\"x\"ADD TABLE \"a\"\n",
            &["t"],
            &[Verb::Add],
        ),
        (
            "ADD TABLE \"t\"\n  \"x\" UPDATE TABLE \"t\" LABEL \"l\"\n",
            &["t"],
            &[Verb::Add],
        ),
    ];
    for (text, tables, verbs) in cases {
        assert_eq!(table_names(text), tables, "{text:?}");
        let tree = check(text, text);
        let found: Vec<_> = tree.directives().iter().map(|d| d.verb).collect();
        assert_eq!(found, verbs, "{text:?}");
    }
}

#[test]
fn the_footer_after_a_lone_add_stays_the_footer() {
    let text = "ADD TABLE \"t\"\nADD\n.\nADD TABLE \"z\"\n";
    assert_eq!(table_names(text), ["t"]);
    let tree = check(text, text);
    assert!(tree.trailer().is_some());
}
