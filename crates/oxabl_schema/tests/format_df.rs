//! Black-box tests of the `.df` formatter (`docs/design/schema-edit.md`,
//! "Format"): a golden of a messy file, idempotence, the model of every `.df`
//! file of the repository, what is kept byte for byte, the line ends, the
//! trailer, and a seeded run over damaged texts. All inline inputs are
//! synthetic.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_common::FileId;
use oxabl_schema::{
    DfFormat, LineEnd, PrintOptions, Schema, SchemaLoader, df_parse_problem, format_df,
    parse_df_tree, print_schema, trailer, trailer_count,
};
use oxabl_workspace::InMemoryFileSystem;

const MESSY: &str = include_str!("../fixtures/format/messy.input");
const MESSY_FORMATTED: &str = include_str!("../fixtures/format/messy.formatted");
const SP2K: &str = include_str!("../fixtures/sp2k.df");

/// The fixtures of the printer: each is the printer's own output, so each is
/// already formatted.
const PRINTED: &[(&str, &str)] = &[
    ("table", include_str!("../fixtures/print/table.df")),
    ("field", include_str!("../fixtures/print/field.df")),
    (
        "field-types",
        include_str!("../fixtures/print/field-types.df"),
    ),
    ("index", include_str!("../fixtures/print/index.df")),
    ("sequence", include_str!("../fixtures/print/sequence.df")),
    (
        "directives",
        include_str!("../fixtures/print/directives.df"),
    ),
];

/// Dumps that OpenEdge 12.8.9 wrote: each is already formatted, trailer count
/// included.
const DUMPS: &[(&str, &str)] = &[
    ("dump-pr01", include_str!("../fixtures/print/dump-pr01.df")),
    (
        "dump-hidden",
        include_str!("../fixtures/print/dump-hidden.df"),
    ),
    (
        "dump-table-order",
        include_str!("../fixtures/print/dump-table-order.df"),
    ),
    ("dump-utf8", include_str!("../fixtures/print/dump-utf8.df")),
];

fn repository() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

/// Every `.df` file under `crates/`, sorted.
fn df_files() -> Vec<PathBuf> {
    fn walk(dir: &Path, found: &mut Vec<PathBuf>) {
        let Ok(entries) = fs::read_dir(dir) else {
            return;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_dir() {
                walk(&path, found);
            } else if path.extension().is_some_and(|ext| ext == "df") {
                found.push(path);
            }
        }
    }
    let mut found = Vec::new();
    walk(&repository().join("crates"), &mut found);
    found.sort();
    found
}

fn load(text: &str) -> (Schema, Vec<String>) {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/f.df");
    fs.insert(path.clone(), text.to_string());
    let (schema, diagnostics) = SchemaLoader::load_files(&[path], &fs);
    let codes = diagnostics
        .iter()
        .map(|d| format!("{} {}", d.code.0, d.message))
        .collect();
    (schema, codes)
}

/// What a text means to the loader, as one text.
fn meaning(text: &str) -> String {
    let (schema, codes) = load(text);
    let printed = print_schema(&schema, &PrintOptions::default());
    #[cfg(feature = "test-support")]
    let printed = format!(
        "{}\n{printed}",
        oxabl_schema::test_support::model_text(&schema)
    );
    format!("{printed}\n{codes:?}")
}

fn formatted(text: &str) -> String {
    match format_df(text) {
        DfFormat::Formatted(out) => out,
        other => panic!("not formatted: {other:?}\n{text}"),
    }
}

/// The text after a format, or the text when there is nothing to change.
fn format_or_same(text: &str) -> String {
    match format_df(text) {
        DfFormat::Formatted(out) => out,
        DfFormat::Unchanged => text.to_string(),
        DfFormat::Refused(why) => panic!("refused: {why}\n{text}"),
    }
}

fn unchanged(text: &str) {
    assert_eq!(format_df(text), DfFormat::Unchanged, "{text}");
}

// ---------------------------------------------------------------------------
// What a format writes
// ---------------------------------------------------------------------------

#[test]
fn a_messy_file_formats_to_the_golden() {
    assert_eq!(formatted(MESSY), MESSY_FORMATTED);
    // The golden keeps the schema.
    assert_eq!(meaning(MESSY), meaning(MESSY_FORMATTED));
}

#[test]
fn the_output_of_the_printer_is_already_formatted() {
    for (name, text) in PRINTED {
        assert_eq!(
            format_df(text),
            DfFormat::Unchanged,
            "fixtures/print/{name}.df"
        );
    }
    let (schema, _) = load(SP2K);
    for codepage in [None, Some("utf-8".to_string())] {
        for line_end in [LineEnd::Lf, LineEnd::CrLf] {
            let options = PrintOptions {
                codepage: codepage.clone(),
                line_end,
            };
            unchanged(&print_schema(&schema, &options));
        }
    }
}

#[test]
fn an_openedge_dump_is_already_formatted() {
    for (name, text) in DUMPS {
        assert_eq!(
            format_df(text),
            DfFormat::Unchanged,
            "fixtures/print/{name}.df"
        );
    }
}

#[test]
fn the_trailer_count_of_a_formatted_dump_is_the_count_that_openedge_writes() {
    // A dump with an extra blank line before each directive and a count that
    // is wrong formats back to the dump itself: the layout, and the count of
    // the dump (the bytes through the first `.` of the trailer and its line
    // feed). The UTF-8 dump has multi-byte characters, so the count is in
    // bytes.
    for (name, dump) in DUMPS {
        let (body, trailer) = dump.split_once("\n.\nPSC\n").expect("a trailer");
        let loose = format!(
            "{}\n.\nPSC\n{}",
            body.replace("\n\nADD ", "\n\n\nADD "),
            trailer.replace(trailer.lines().last().expect("count"), "0000000001")
        );
        assert_ne!(&loose, dump, "{name}: control, the input is not the dump");
        assert_eq!(formatted(&loose), *dump, "{name}");
    }
}

#[test]
fn the_sports2000_dump_changes_in_its_trailer_and_three_trailing_spaces_only() {
    let out = formatted(SP2K);
    let differing: Vec<(&str, &str)> = SP2K
        .lines()
        .zip(out.lines())
        .filter(|(a, b)| a != b)
        .collect();
    assert_eq!(differing.len(), 4, "{differing:?}");
    // The dump of this fixture is older than OpenEdge 12.8.9, which ends a
    // field trigger and an index field with a space.
    for (old, new) in &differing[..3] {
        assert!(
            old.starts_with("  INDEX-FIELD") || old.starts_with("  FIELD-TRIGGER"),
            "{old}"
        );
        assert_eq!(*new, format!("{old} "));
    }
    let tree = parse_df_tree(&out, FileId::new(1));
    let trailer_start = tree.trailer().expect("a trailer").span.start as usize;
    assert!(out.ends_with(&format!("{:010}\n", trailer_start + 2)));
}

#[test]
fn each_fixture_formats_to_a_fixed_point_that_keeps_its_model() {
    let mut texts: Vec<(String, String)> =
        vec![("messy".into(), MESSY.into()), ("sp2k".into(), SP2K.into())];
    for path in df_files() {
        let text = fs::read_to_string(&path).expect("a .df file reads as UTF-8");
        texts.push((path.display().to_string(), text));
    }
    assert!(texts.len() > 8, "the repository's .df files are found");
    for (name, text) in texts {
        let once = format_or_same(&text);
        assert_eq!(meaning(&once), meaning(&text), "{name}: the model");
        assert_eq!(
            format_df(&once),
            DfFormat::Unchanged,
            "{name}: a second format"
        );
    }
}

// ---------------------------------------------------------------------------
// What is kept
// ---------------------------------------------------------------------------

#[test]
fn a_directive_with_a_comment_is_kept_byte_for_byte() {
    let text = "add table \"a\"\n  area   \"x\"   # inside\n  label \"b\"\n\nadd table \"b\" /* c */\n  area \"y\"\n\nadd table \"c\"\n  # note\n  area \"z\"\n\nadd   table \"d\"\n  label   \"w\"\n";
    let out = formatted(text);
    assert_eq!(
        out,
        "add table \"a\"\n  area   \"x\"   # inside\n  label \"b\"\n\nadd table \"b\" /* c */\n  area \"y\"\n\nadd table \"c\"\n  # note\n  area \"z\"\n\nADD TABLE \"d\"\n  LABEL \"w\"\n\n"
    );
}

#[test]
fn a_comment_at_the_end_of_the_last_line_of_a_directive_keeps_the_directive() {
    let text = "add table \"a\"\n  label   \"x\" # last\n\nadd table \"b\"\n  label   \"y\"\n";
    assert_eq!(
        formatted(text),
        "add table \"a\"\n  label   \"x\" # last\n\nADD TABLE \"b\"\n  LABEL \"y\"\n\n"
    );
}

#[test]
fn a_directive_with_an_unknown_attribute_or_a_value_of_no_form_is_kept() {
    let text = "ADD FIELD \"f\" OF \"t\" AS integer\n  order  1\n  future-thing   \"x\"\n\nADD FIELD \"g\" OF \"t\" AS integer\n  format \"a\" \"b\"\n  order  2\n\nADD TABLE \"t\"\n";
    let out = formatted(text);
    assert_eq!(
        out,
        "ADD FIELD \"f\" OF \"t\" AS integer\n  order  1\n  future-thing   \"x\"\n\nADD FIELD \"g\" OF \"t\" AS integer\n  format \"a\" \"b\"\n  order  2\n\nADD TABLE \"t\"\n\n"
    );
}

#[test]
fn a_directive_with_a_stray_word_in_its_header_is_kept() {
    // `IS` is in no form of the header. A reprint would put it at the end of a
    // line of its own header and change what the loader reads.
    let text = "ADD INDEX \"pk\" ON \"c\" IS PRIMARY UNIQUE\nINDEX-FIELD \"id\" ASCENDING\n\nADD TABLE \"c\"\n";
    assert_eq!(formatted(text), format!("{text}\n"));
}

#[test]
fn a_header_of_no_known_form_is_not_reprinted() {
    // Each header is in lower case, so a reprint would show. After the name,
    // `OF`, `ON` and `TO` take a quoted name, `AS` and `TYPE` a word, and no
    // other pair of words is part of a header.
    for header in [
        "add field \"f\" of \"t\" as integer also \"x\"",
        "add field \"f\" of \"t\" as integer also x",
        "add field \"f\" of t as integer",
    ] {
        let text = format!("{header}\n  order 1\n");
        // A kept directive may still gain the blank line at the end.
        assert_eq!(
            format_or_same(&text).trim_end(),
            text.trim_end(),
            "{header}"
        );
    }
}

#[test]
fn a_directive_with_a_value_on_the_next_line_is_kept() {
    // The loader reads a value only to the end of its line: the trigger below
    // has no event. On one line it would be a trigger.
    let text = "ADD FIELD \"f\" OF \"t\" AS integer\n  FIELD-TRIGGER\n    \"ASSIGN\" OVERRIDE PROCEDURE \"p.p\" CRC \"1\"\n  order  1\n\nADD TABLE \"t\"\n";
    assert_eq!(formatted(text), format!("{text}\n"));
}

#[test]
fn a_directive_with_tokens_that_touch_is_kept() {
    let text = "ADD TABLE \"t\"\n  TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"p.p\" CRC \"1\"TABLE-TRIGGER \"DELETE\" OVERRIDE PROCEDURE \"q.p\" CRC \"2\"\n";
    assert_eq!(formatted(text), format!("{text}\n"));
}

#[test]
fn an_attribute_that_takes_a_value_but_has_none_is_not_moved() {
    // `FORMAT` is cut short. The loader reads the word at the start of the next
    // line as its value, so a reorder would give it another one.
    let text = "ADD FIELD \"f\" OF \"t\" AS integer\n  order 10 format\n  initial \"0\"\n\nADD TABLE \"t\"\n";
    assert_eq!(formatted(text), format!("{text}\n"));
}

#[test]
fn a_text_that_mixes_line_ends_is_unchanged() {
    // A directive that is kept holds its own line ends, so no one line end
    // would make a second format give the same text.
    unchanged("add table \"a\"\r\n  label \"x\"\n\nadd table \"b\"\n");
}

#[test]
fn text_that_is_not_a_known_directive_is_kept() {
    let text = "ADD DATABASE \"d\"   TYPE   \"x\"\n\n@Note( a  b )\n\nCHANGE TABLE \"t\"\n  label   \"x\"\n\nADD   TABLE \"t\"\n";
    let out = formatted(text);
    assert_eq!(
        out,
        "ADD DATABASE \"d\"   TYPE   \"x\"\n\n@Note( a  b )\n\nCHANGE TABLE \"t\"\n  label   \"x\"\n\nADD TABLE \"t\"\n\n"
    );
}

#[test]
fn a_value_is_copied_as_written() {
    let text = "ADD FIELD \"f\" OF \"t\" AS character\n  FORMAT \"x(10)\"\n  INITIAL \"a \"\"quoted\"\" value\"\n  LABEL \"two\nlines\"\n  VALEXP \"f <> ''\"\n  LOB-SIZE 100M\n\nADD TABLE \"t\"\n";
    let out = formatted(&format!("{text}\n\n"));
    assert!(out.contains("  INITIAL \"a \"\"quoted\"\" value\"\n"));
    assert!(out.contains("  LABEL \"two\nlines\"\n"));
    assert!(out.contains("  VALEXP \"f <> ''\"\n"));
    assert!(out.contains("  LOB-SIZE 100M\n"));
    assert_eq!(meaning(&out), meaning(text));
}

#[test]
fn a_text_with_a_parse_error_is_unchanged_and_says_why() {
    let text = "ADD TABLE \"t\"\n  LABEL\nADD TABLE \"u\"\n";
    unchanged(text);
    assert!(df_parse_problem(text).is_some_and(|why| why.contains("LABEL")));
    assert_eq!(df_parse_problem(MESSY), None);
    unchanged("");
    unchanged("# only a comment\n");
}

// ---------------------------------------------------------------------------
// The attributes
// ---------------------------------------------------------------------------

#[test]
fn attributes_take_the_order_of_the_printer_and_a_repeated_keyword_keeps_its_order() {
    let text = "ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"b\" DESCENDING\n  INDEX-FIELD \"a\" ASCENDING\n  PRIMARY\n  AREA \"x\"\n  UNIQUE\n\nADD TABLE \"t\"\n";
    let out = formatted(text);
    assert_eq!(
        out,
        "ADD INDEX \"i\" ON \"t\" \n  AREA \"x\"\n  UNIQUE\n  PRIMARY\n  INDEX-FIELD \"b\" DESCENDING \n  INDEX-FIELD \"a\" ASCENDING \n\nADD TABLE \"t\"\n\n"
    );
}

#[test]
fn two_keywords_of_one_attribute_keep_their_order_so_the_last_one_wins() {
    let text = "ADD FIELD \"f\" OF \"t\" AS integer\n  NULL-ALLOWED\n  ORDER 1\n  MANDATORY\n\nADD FIELD \"g\" OF \"t\" AS integer\n  MANDATORY\n  NULL-ALLOWED\n\nADD TABLE \"t\"\n";
    let out = formatted(text);
    let (before, after) = (load(text).0, load(&out).0);
    for name in ["f", "g"] {
        let was = before
            .table("t")
            .and_then(|t| t.field(name))
            .map(|f| f.mandatory);
        let now = after
            .table("t")
            .and_then(|t| t.field(name))
            .map(|f| f.mandatory);
        assert_eq!(was, now, "{name}");
    }
}

#[test]
fn the_words_of_the_header_and_of_a_trigger_are_in_upper_case() {
    let text = "add table \"t\"\n  table-trigger \"CREATE\" no-override procedure \"p.p\" crc \"1\"\n\nadd unique index \"i\" on \"t\"\n  index-field \"a\" descending abbreviated\n\nupdate primary index \"i\" on \"t\"\n\nrename index \"i\" to \"j\" on \"t\"\n";
    let out = formatted(text);
    assert_eq!(
        out,
        "ADD TABLE \"t\"\n  TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"p.p\" CRC \"1\" \n\nADD UNIQUE INDEX \"i\" ON \"t\" \n  INDEX-FIELD \"a\" DESCENDING ABBREVIATED \n\nUPDATE PRIMARY INDEX \"i\" ON \"t\"\n\nRENAME INDEX \"i\" TO \"j\" ON \"t\"\n\n"
    );
}

// ---------------------------------------------------------------------------
// The lines between directives, the line ends and the trailer
// ---------------------------------------------------------------------------

#[test]
fn blank_lines_collapse_and_comments_stay_on_lines_of_their_own() {
    let text = "\n\n# first\n\n\n# second\nADD TABLE \"a\"\n\n\n\n# before b\n\nADD TABLE \"b\"\n# attached\nADD TABLE \"c\"\n   # indented\n\n\n";
    let out = formatted(text);
    assert_eq!(
        out,
        "# first\n\n# second\nADD TABLE \"a\"\n\n# before b\n\nADD TABLE \"b\"\n# attached\nADD TABLE \"c\"\n# indented\n\n"
    );
}

#[test]
fn a_file_with_crlf_line_ends_keeps_them_and_the_count_is_right() {
    let body = "add table \"a\"\r\n  label \"x\"  area \"y\"\r\n\r\n\r\nadd field \"f\" of \"a\" as integer\r\n  order 1\r\n";
    let text = format!("{body}.\r\nPSC\r\ncpstream=utf-8\r\n.\r\n0000000001\r\n");
    let out = formatted(&text);
    assert!(
        !out.replace("\r\n", "").contains('\n'),
        "a bare line feed in {out:?}"
    );
    let tree = parse_df_tree(&out, FileId::new(1));
    let start = tree.trailer().expect("a trailer").span.start as usize;
    assert!(out.ends_with(&format!("{:010}\r\n", trailer_count(&out[..start]))));
    assert!(out.starts_with("ADD TABLE \"a\"\r\n  AREA \"y\"\r\n  LABEL \"x\"\r\n\r\nADD FIELD"));
}

#[test]
fn comments_in_a_file_with_crlf_line_ends_get_one_line_end() {
    let text = "# top\r\nadd table \"a\"  # in header\r\n  label \"x\" # at the end\r\n\r\n# between\r\nadd table \"b\"\r\n\r\n# last\r\n";
    assert_eq!(
        formatted(text),
        "# top\r\nadd table \"a\"  # in header\r\n  label \"x\" # at the end\r\n\r\n# between\r\nADD TABLE \"b\"\r\n\r\n# last\r\n"
    );
}

#[test]
fn a_byte_order_mark_stays() {
    let out = formatted("\u{feff}add table \"a\"\n");
    assert_eq!(out, "\u{feff}ADD TABLE \"a\"\n\n");
}

#[test]
fn the_trailer_count_is_made_again_and_a_text_without_a_trailer_gets_none() {
    let body = "ADD TABLE \"a\"\n  label \"x\"\n\n";
    let text = format!("{body}{}", trailer("utf-8", 7, LineEnd::Lf));
    let out = formatted(&text);
    let expected = "ADD TABLE \"a\"\n  LABEL \"x\"\n\n";
    assert_eq!(
        out,
        format!(
            "{expected}{}",
            trailer("utf-8", trailer_count(expected), LineEnd::Lf)
        )
    );
    assert_eq!(formatted("add table \"a\"\n"), "ADD TABLE \"a\"\n\n");
    let odd = "ADD TABLE \"a\"\n\n.\nPSC\ncpstream=utf-8\n.\nnot-a-count\n";
    assert_eq!(format_df(odd), DfFormat::Unchanged);
}

// ---------------------------------------------------------------------------
// The guard
// ---------------------------------------------------------------------------

#[test]
fn damaged_texts_never_panic_and_a_formatted_result_is_a_fixed_point_that_keeps_the_model() {
    let seeds: Vec<(String, String)> = std::iter::once(("messy".to_string(), MESSY.to_string()))
        .chain(
            PRINTED
                .iter()
                .map(|(name, text)| ((*name).to_string(), (*text).to_string())),
        )
        .collect();
    let mut state = 0x2545_F491_4F6C_DD1Du64;
    let mut next = move || {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        usize::try_from(state >> 8).expect("fits")
    };
    let pieces = [
        "\"", "\n", "  ", "ADD ", "#", "/*", ".", "\r\n", "é", "?", "(", "@",
    ];
    let mut formatted_count = 0;
    for round in 0..300 {
        let (name, text) = &seeds[next() % seeds.len()];
        let mut damaged = text.clone();
        for _ in 0..=next() % 3 {
            let mut at = next() % (damaged.len() + 1);
            while !damaged.is_char_boundary(at) {
                at -= 1;
            }
            match next() % 3 {
                0 => damaged.insert_str(at, pieces[next() % pieces.len()]),
                1 => {
                    let mut end = (at + 1 + next() % 8).min(damaged.len());
                    while !damaged.is_char_boundary(end) {
                        end += 1;
                    }
                    damaged.replace_range(at..end, "");
                }
                _ => damaged.truncate(at),
            }
        }
        match format_df(&damaged) {
            DfFormat::Formatted(out) => {
                formatted_count += 1;
                assert_eq!(
                    meaning(&out),
                    meaning(&damaged),
                    "round {round} of {name}:\n{damaged}"
                );
                assert_eq!(
                    format_df(&out),
                    DfFormat::Unchanged,
                    "round {round} of {name}:\n{damaged}\n---\n{out}"
                );
            }
            DfFormat::Unchanged | DfFormat::Refused(_) => {}
        }
    }
    assert!(
        formatted_count > 30,
        "only {formatted_count} damaged texts formatted"
    );
}

#[test]
fn the_trailer_count_is_made_again_for_the_bytes_of_another_encoding() {
    let body = "ADD TABLE \"Caf\u{e9}\"\n\n";
    let text = format!("{body}.\nPSC\ncpstream=ISO8859-1\n.\n0000000999\n");
    // In Latin-1 `é` is one byte, in UTF-8 two.
    let latin1 = |part: &str| part.chars().count();
    let counted = oxabl_schema::recount_trailer(&text, latin1);
    assert!(counted.ends_with("\n0000000020\n"), "{counted:?}");
    assert_eq!(body.chars().count() + 2, 20);
    let utf8 = oxabl_schema::recount_trailer(&text, str::len);
    assert!(utf8.ends_with("\n0000000021\n"), "{utf8:?}");
    // No trailer, and a count that is no number: as they are.
    assert_eq!(oxabl_schema::recount_trailer(body, str::len), body);
    let odd = format!("{body}.\nPSC\ncpstream=x\n.\nabc\n");
    assert_eq!(oxabl_schema::recount_trailer(&odd, str::len), odd);
}

#[test]
fn an_event_without_quotes_keeps_its_case_next_to_the_words_of_a_trigger() {
    let text = "add table \"t\"\n  table-trigger Create override procedure \"p.p\" crc \"?\"\n";
    assert_eq!(
        formatted(text),
        "ADD TABLE \"t\"\n  TABLE-TRIGGER Create OVERRIDE PROCEDURE \"p.p\" CRC \"?\" \n\n"
    );
}
