//! A formatter for `.df` texts (`docs/design/schema-edit.md`, "Format").
//!
//! It reprints each directive in the layout of the printer from its own tokens:
//! the header on one line, each attribute on a line of its own with two spaces,
//! the attributes in the order of the printer, a blank line between directives.
//! A value is copied as written, so a format changes no value and no quoting.
//! A directive that the table below does not reprint is kept byte for byte.
//!
//! | What the directive holds | What the formatter does |
//! |---|---|
//! | `ADD`, `UPDATE`, `DROP`, `RENAME` of a table, field, index or sequence, with known attributes that have a value of one of the forms of the tree | reprinted |
//! | a comment, inside it or at the end of its last line | kept |
//! | an attribute with an `Other` value, or a keyword the object does not know | kept |
//! | `CHANGE`, `ADD DATABASE`, `ADD CONSTRAINT`, an annotation, text before the first directive | kept |
//! | a text that mixes `\r\n` and `\n` line ends, or holds a byte that no token reads between directives | the whole text is left as it is |
//!
//! A comment between directives stays on lines of its own. The count of the
//! trailer is made again. The output is checked: the model of the output, the
//! changes of its delta directives and its diagnostics must be those of the
//! input, or the answer is a refusal.

use std::ops::Range;
use std::sync::OnceLock;

use oxabl_ast::Span;
use oxabl_common::{FileId, FileSpan};

use crate::atom::fold_atom;
use crate::diagnostics::SCHEMA0001;
use crate::edit::file_line_end;
use crate::grammar::ObjectKind;
use crate::loader::schema_from_source;
use crate::parser::parse_df;
use crate::patch::{ChangeAction, Patch};
use crate::print::{
    PrintOptions, print_field, print_index, print_schema, print_sequence, print_table,
    trailer_count, trailer_count_of_len,
};
use crate::schema::{Field, FieldDetails, Index, IndexField, SchemaType, Sequence, Table, Trigger};
use crate::token::to_u32;
use crate::tree::{
    Attribute, AttributeValue, DfTree, Directive, TreeTokenKind, Verb, parse_df_tree,
};

/// The result of [`format_df`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DfFormat {
    /// The text is already formatted, or has a parse error and is left as it
    /// is (see [`df_parse_problem`]).
    Unchanged,
    /// The formatted text.
    Formatted(String),
    /// The formatted text would not give the same schema, so nothing changes.
    Refused(String),
}

/// The first `SCHEMA0001` error of `text`: the reason why [`format_df`] leaves
/// a text as it is.
#[must_use]
pub fn df_parse_problem(text: &str) -> Option<String> {
    if u32::try_from(text.len()).is_err() {
        return Some("the text is 4 GiB or more".to_string());
    }
    parse_df(text, FileId::UNKNOWN)
        .diagnostics
        .into_iter()
        .find(|diagnostic| diagnostic.code.0 == SCHEMA0001)
        .map(|diagnostic| diagnostic.message)
}

/// Formats a `.df` text. See the module documentation for what it changes.
///
/// A text with a parse error is [`DfFormat::Unchanged`]. The answer for a text
/// that formats is [`DfFormat::Formatted`] only when the model of the result is
/// the model of the text.
#[must_use]
pub fn format_df(text: &str) -> DfFormat {
    format_with(text, |formatted| formatted)
}

/// `text` with the count of its trailer made again for a file written with
/// `bytes_of`: the bytes of a text of the file (the count is of bytes, step
/// PR04, and the file may not be UTF-8). A text with no trailer, or with a
/// count that is not a number, is returned as it is.
#[must_use]
pub fn recount_trailer(text: &str, bytes_of: impl Fn(&str) -> usize) -> String {
    let tree = parse_df_tree(text, FileId::UNKNOWN);
    let Some(trailer) = tree.trailer() else {
        return text.to_string();
    };
    let tokens = tree.tokens();
    let count = (trailer.tokens.start..trailer.tokens.end)
        .rev()
        .find(|&at| !tokens[at as usize].kind.is_trivia());
    let Some(count) = count else {
        return text.to_string();
    };
    let (token, written) = (tokens[count as usize], tree.token_text(count));
    if token.kind != TreeTokenKind::Word || !written.bytes().all(|b| b.is_ascii_digit()) {
        return text.to_string();
    }
    let before = &text[..trailer.span.start as usize];
    let (start, end) = (token.span.start as usize, token.span.end as usize);
    let new = trailer_count_of_len(bytes_of(before));
    let width = written.len();
    format!("{}{new:0width$}{}", &text[..start], &text[end..])
}

/// [`format_df`] with `tamper` applied to the formatted text before it is
/// checked, so that a test can show that the check refuses a change.
fn format_with(text: &str, tamper: impl FnOnce(String) -> String) -> DfFormat {
    if df_parse_problem(text).is_some() {
        return DfFormat::Unchanged;
    }
    let tree = parse_df_tree(text, FileId::UNKNOWN);
    let Some(formatted) = Formatter::new(&tree).and_then(Formatter::run) else {
        return DfFormat::Unchanged;
    };
    let formatted = tamper(formatted);
    if formatted == text {
        return DfFormat::Unchanged;
    }
    if digest(text) == digest(&formatted) {
        DfFormat::Formatted(formatted)
    } else {
        DfFormat::Refused("the formatted text would change the schema".to_string())
    }
}

/// What a text means to the loader: its model as the printer writes it, the
/// directives of a delta without their places, and its diagnostics without
/// theirs.
fn digest(text: &str) -> String {
    let (schema, diagnostics) = schema_from_source(text, FileId::UNKNOWN);
    let mut out = print_schema(&schema, &PrintOptions::default());
    let outcome = parse_df(text, FileId::UNKNOWN);
    for change in &outcome.changes {
        out.push_str(&format!(
            "\n{} {}",
            change.action.keyword(),
            change.target.describe()
        ));
        match &change.action {
            ChangeAction::Rename { to } => out.push_str(&format!(" to {to}")),
            ChangeAction::Update(patch) => out.push_str(&patch_text(patch)),
            ChangeAction::Drop => {}
        }
    }
    for skipped in &outcome.skipped {
        out.push_str(&format!("\nskipped {}", skipped.keyword));
    }
    for diagnostic in &diagnostics {
        out.push_str(&format!("\n{} {}", diagnostic.code.0, diagnostic.message));
    }
    out
}

/// The values that an `UPDATE` sets, as text.
fn patch_text(patch: &Patch) -> String {
    match patch {
        Patch::Table(p) => format!(
            " {:?} {:?}\n{}",
            p.set,
            p.deleted_triggers,
            print_table(&p.table)
        ),
        Patch::Field(p) => {
            let table = Table::new("t", zero());
            format!(
                " {:?} {:?}\n{}",
                p.set,
                p.deleted_triggers,
                print_field(&table, &p.field)
            )
        }
        Patch::Index(p) => {
            let table = Table::new("t", zero());
            format!(" {:?}\n{}", p.set, print_index(&table, &p.index))
        }
        Patch::Sequence(p) => format!(" {:?}\n{}", p.set, print_sequence(&p.sequence)),
    }
}

fn zero() -> FileSpan {
    FileSpan {
        file: FileId::UNKNOWN,
        span: Span { start: 0, end: 0 },
    }
}

// ---------------------------------------------------------------------------
// The order of the attributes
// ---------------------------------------------------------------------------

/// An attribute that the printer writes: its keyword, and whether it is a flag
/// with no value.
struct Printed {
    keyword: String,
    flag: bool,
}

/// The attributes of each object kind in the order that the printer writes
/// them. It is read from the printer itself, from an object that sets each
/// attribute the model keeps, so that the formatter and the printer cannot
/// disagree.
fn layout_order(kind: ObjectKind) -> &'static [Printed] {
    static ORDER: OnceLock<[Vec<Printed>; 4]> = OnceLock::new();
    let order = ORDER.get_or_init(|| {
        let table = probe_table();
        [
            keywords_of(&print_table(&table)),
            keywords_of(&print_field(&table, &probe_field())),
            keywords_of(&print_index(&table, &probe_index())),
            keywords_of(&print_sequence(&probe_sequence())),
        ]
    });
    match kind {
        ObjectKind::Table => &order[0],
        ObjectKind::Field => &order[1],
        ObjectKind::Index => &order[2],
        _ => &order[3],
    }
}

/// The attributes of the first directive of `text`, in order.
fn keywords_of(text: &str) -> Vec<Printed> {
    let tree = parse_df_tree(text, FileId::UNKNOWN);
    let Some(directive) = tree.directives().first() else {
        return Vec::new();
    };
    directive
        .attributes
        .iter()
        .map(|attribute| Printed {
            keyword: attribute.name(&tree).to_ascii_uppercase(),
            flag: attribute.value == AttributeValue::Flag,
        })
        .collect()
}

fn probe_trigger() -> Trigger {
    Trigger {
        event: "CREATE".to_string(),
        procedure: Some("p.p".into()),
        overridable: false,
        crc: None,
    }
}

fn probe_table() -> Table {
    let mut table = Table::new("t", zero());
    table.area = Some("a".into());
    table.label = Some("l".into());
    table.description = Some("d".into());
    table.valexp = Some("v".into());
    table.valmsg = Some("m".into());
    table.frozen = true;
    table.hidden = true;
    table.category = Some("c".into());
    table.multitenant = true;
    table.keep_default_area = true;
    table.buffer_pool = Some("b".into());
    table.encryption = Some(true);
    table.cipher_name = Some("n".into());
    table.dump_name = Some("u".into());
    table.triggers.push(probe_trigger());
    table
}

fn probe_field() -> Field {
    let mut field = Field::new("f", SchemaType::Integer, zero());
    field.description = Some("d".into());
    field.format = Some("f".into());
    field.initial = Some("1".into());
    field.label = Some("l".into());
    field.position = Some(1);
    field.max_width = Some(1);
    field.column_label = Some("c".into());
    field.valexp = Some("v".into());
    field.valmsg = Some("m".into());
    field.help = Some("h".into());
    field.decimals = Some(1);
    field.extent = Some(1);
    field.order = Some(1);
    field.mandatory = true;
    field.case_sensitive = true;
    for key in ["SQL-WIDTH", "VIEW-AS", "LENGTH", "CAN-READ", "CAN-WRITE"] {
        field.extras.push((fold_atom(key), "1".to_string()));
    }
    field.details = Some(Box::new(FieldDetails {
        triggers: vec![probe_trigger()],
        lob_area: Some("a".into()),
        lob_bytes: Some(1),
        lob_size: Some("1M".into()),
        clob_codepage: Some("c".into()),
        clob_collation: Some("c".into()),
        clob_type: Some(1),
        label_sa: Some("l".into()),
        column_label_sa: Some("c".into()),
        format_sa: Some("f".into()),
        initial_sa: Some("i".into()),
        help_sa: Some("h".into()),
        valmsg_sa: Some("m".into()),
    }));
    field
}

fn probe_index() -> Index {
    let mut index = Index::new("i", zero());
    index.unique = true;
    index.primary = true;
    index.word = true;
    index.inactive = true;
    index.is_local = true;
    index.area = Some("a".into());
    index.description = Some("d".into());
    index.fields.push(IndexField {
        name: fold_atom("a"),
        display_name: "a".to_string(),
        ascending: true,
        abbreviated: true,
        unsorted: true,
    });
    index
}

fn probe_sequence() -> Sequence {
    Sequence {
        name: fold_atom("s"),
        display_name: "s".to_string(),
        initial: Some(1),
        increment: Some(1),
        min_val: Some(1),
        max_val: Some(1),
        cycle_on_limit: true,
        source: zero(),
    }
}

/// The two keywords of an attribute that two keywords write: the one that the
/// printer writes first stands for both.
const ALIASES: &[(&str, &str)] = &[
    ("NULL-ALLOWED", "MANDATORY"),
    ("NOT-CASE-SENSITIVE", "CASE-SENSITIVE"),
];

/// The keyword that the printer writes for an attribute: the second
/// keyword of an alias pair stands for the first.
fn printed_keyword(keyword: &str) -> &str {
    ALIASES
        .iter()
        .find(|(alias, _)| keyword.eq_ignore_ascii_case(alias))
        .map_or(keyword, |(_, printed)| printed)
}

/// The place of an attribute keyword in the layout: its index among the
/// printed keywords. A keyword that the printer never writes (the attributes
/// the model drops) goes after the others and keeps its order among them.
fn layout_place(kind: ObjectKind, keyword: &str) -> usize {
    let keyword = printed_keyword(keyword);
    let order = layout_order(kind);
    order
        .iter()
        .position(|known| known.keyword.eq_ignore_ascii_case(keyword))
        .unwrap_or(order.len())
}

/// Whether an attribute with no value is one that has none: a flag. A keyword
/// that takes a value but has none (a text cut short) is not one: the loader
/// reads the next line as its value when it can, so moving it changes the
/// schema.
fn is_flag(kind: ObjectKind, keyword: &str) -> bool {
    let keyword = printed_keyword(keyword);
    layout_order(kind)
        .iter()
        .any(|known| known.flag && known.keyword.eq_ignore_ascii_case(keyword))
}

// ---------------------------------------------------------------------------
// The formatter
// ---------------------------------------------------------------------------

/// A directive of the tree and the tokens that the formatter takes for it.
struct Region<'t> {
    directive: &'t Directive,
    /// The first token, and the end of the last: a comment that ends the last
    /// line of the directive is part of it.
    first: u32,
    end: u32,
    /// Whether the directive is kept as it is.
    keep: bool,
}

struct Formatter<'t> {
    tree: &'t DfTree,
    nl: &'static str,
    out: String,
}

impl<'t> Formatter<'t> {
    /// A formatter for a text whose line ends are all the same, which a format
    /// keeps. `None` for a text that mixes `\r\n` and `\n`: a directive that is
    /// kept holds its own line ends, so no one line end would make a second
    /// format give the same text.
    fn new(tree: &'t DfTree) -> Option<Self> {
        let bytes = tree.text().as_bytes();
        let (mut crlf, mut lf) = (false, false);
        for token in tree.tokens() {
            if token.kind == TreeTokenKind::Newline {
                let at = token.span.start as usize;
                if at > 0 && bytes[at - 1] == b'\r' {
                    crlf = true;
                } else {
                    lf = true;
                }
            }
        }
        (!(crlf && lf)).then(|| Formatter {
            tree,
            nl: file_line_end(tree.text()),
            out: String::with_capacity(tree.text().len()),
        })
    }

    /// The formatted text, or `None` when the text has nothing to format or a
    /// gap holds a byte that the tree does not read.
    fn run(mut self) -> Option<String> {
        let tree = self.tree;
        let regions: Vec<Region<'t>> = tree.directives().iter().map(|d| self.region(d)).collect();
        if regions.is_empty() && tree.trailer().is_none() {
            return None;
        }
        let mut from = 0u32;
        if tree
            .tokens()
            .first()
            .is_some_and(|t| t.kind == TreeTokenKind::Bom)
        {
            self.out.push_str(tree.token_text(0));
            from = 1;
        }
        let mut at_start = true;
        for region in &regions {
            self.gap(from, region.first, at_start)?;
            at_start = false;
            self.directive(region);
            from = region.end;
        }
        let Some(trailer) = tree.trailer() else {
            self.gap(from, to_u32(tree.tokens().len()), at_start)?;
            return Some(self.out);
        };
        self.gap(from, trailer.tokens.start, at_start)?;
        self.trailer(trailer.tokens.start, trailer.tokens.end);
        let last = tree.tokens()[trailer.tokens.end as usize - 1].span.end;
        self.out.push_str(&tree.text()[last as usize..]);
        Some(self.out)
    }

    /// The directive and where its tokens end. A comment on the last line
    /// belongs to the directive, which is then kept.
    fn region(&self, directive: &'t Directive) -> Region<'t> {
        let tokens = self.tree.tokens();
        let mut end = directive.tokens.end;
        let mut keep = !self.can_reprint(directive);
        let mut next = end as usize;
        loop {
            while tokens
                .get(next)
                .is_some_and(|t| t.kind == TreeTokenKind::Whitespace)
            {
                next += 1;
            }
            match tokens.get(next).map(|t| t.kind) {
                Some(TreeTokenKind::LineComment | TreeTokenKind::BlockComment) => {
                    keep = true;
                    next += 1;
                    end = to_u32(next);
                }
                _ => break,
            }
        }
        Region {
            directive,
            first: directive.tokens.start,
            end,
            keep,
        }
    }

    /// Whether the table of what is reprinted lists the directive: a known verb
    /// and object, no comment inside, a header and values of words and strings
    /// only, and attributes that the object knows.
    fn can_reprint(&self, directive: &Directive) -> bool {
        let tree = self.tree;
        let listed = matches!(
            directive.verb,
            Verb::Add | Verb::Update | Verb::Drop | Verb::Rename
        ) && matches!(
            directive.object,
            ObjectKind::Table | ObjectKind::Field | ObjectKind::Index | ObjectKind::Sequence
        );
        let words_only = |tokens: Range<u32>| {
            tokens.into_iter().all(|at| {
                let kind = tree.tokens()[at as usize].kind;
                matches!(kind, TreeTokenKind::Word | TreeTokenKind::QuotedString)
                    || (kind.is_trivia()
                        && !matches!(
                            kind,
                            TreeTokenKind::LineComment
                                | TreeTokenKind::BlockComment
                                | TreeTokenKind::Error
                        ))
            })
        };
        // The model reads a value only to the end of its line, so a value that
        // goes on in the next line is not one, and putting it on one line would
        // change what the loader reads.
        let one_line = |attribute: &Attribute| {
            (attribute.tokens.start + 1..attribute.tokens.end)
                .all(|at| tree.tokens()[at as usize].kind.is_trivia() || !self.starts_line(at))
        };
        let attributes = directive.attributes.iter().all(|attribute| {
            let keyword = attribute.name(tree);
            directive.object.attribute(keyword).is_some()
                && attribute.value != AttributeValue::Other
                && (attribute.value != AttributeValue::Flag || is_flag(directive.object, keyword))
                && one_line(attribute)
        });
        listed
            && attributes
            && words_only(directive.tokens.clone())
            && !self.glued(directive)
            && self.header_shape(directive)
    }

    /// Whether two tokens of the directive touch with no white space between
    /// them (`"1234"TABLE-TRIGGER`). A reprint would put a space there, and the
    /// loader reads the two forms apart.
    fn glued(&self, directive: &Directive) -> bool {
        let tokens =
            &self.tree.tokens()[directive.tokens.start as usize..directive.tokens.end as usize];
        tokens
            .windows(2)
            .any(|pair| !pair[0].kind.is_trivia() && !pair[1].kind.is_trivia())
    }

    /// Whether the header is the shape that the tree reads and nothing else: the
    /// verb, the modifiers, the object keyword, a name, and then `OF`, `ON`
    /// or `TO` with a name, or `AS` or `TYPE` with a word. A stray word in the
    /// header is text that the formatter does not move.
    fn header_shape(&self, directive: &Directive) -> bool {
        let tree = self.tree;
        let solid: Vec<u32> = (directive.tokens.start..self.header_end(directive))
            .filter(|&at| !tree.tokens()[at as usize].kind.is_trivia())
            .collect();
        let is_word = |at: u32, words: &[&str]| {
            tree.tokens()[at as usize].kind == TreeTokenKind::Word
                && words
                    .iter()
                    .any(|w| tree.token_text(at).eq_ignore_ascii_case(w))
        };
        let quoted = |at: u32| tree.tokens()[at as usize].kind == TreeTokenKind::QuotedString;
        let mut at = 1;
        while solid
            .get(at)
            .is_some_and(|&t| is_word(t, &["UNIQUE", "PRIMARY", "INACTIVE"]))
        {
            at += 1;
        }
        // The object keyword and the first name.
        if !solid.get(at + 1).is_some_and(|&t| quoted(t)) {
            return false;
        }
        at += 2;
        while let Some(&word) = solid.get(at) {
            let Some(&operand) = solid.get(at + 1) else {
                return false;
            };
            let name = is_word(word, &["OF", "ON", "TO"]) && quoted(operand);
            let kind = is_word(word, &["AS", "TYPE"])
                && tree.tokens()[operand as usize].kind == TreeTokenKind::Word;
            if !(name || kind) {
                return false;
            }
            at += 2;
        }
        true
    }

    /// Whether the token starts its line: only white space before it.
    fn starts_line(&self, at: u32) -> bool {
        let tokens = self.tree.tokens();
        let mut before = at as usize;
        while before > 0 && tokens[before - 1].kind == TreeTokenKind::Whitespace {
            before -= 1;
        }
        before == 0
            || matches!(
                tokens[before - 1].kind,
                TreeTokenKind::Newline | TreeTokenKind::Bom
            )
    }

    /// The end of the tokens of the header: the first attribute, or the end of
    /// the directive.
    fn header_end(&self, directive: &Directive) -> u32 {
        directive
            .attributes
            .first()
            .map_or(directive.tokens.end, |attribute| attribute.tokens.start)
    }

    fn directive(&mut self, region: &Region<'_>) {
        let tree = self.tree;
        if region.keep {
            let tokens = tree.tokens();
            let (first, last) = (
                &tokens[region.first as usize],
                &tokens[region.end as usize - 1],
            );
            // A line comment ends before its line feed and so keeps the `\r` of a
            // `\r\n`; the line end is written once, below.
            let kept = &tree.text()[first.span.start as usize..last.span.end as usize];
            self.out.push_str(kept.trim_end_matches('\r'));
            self.out.push_str(self.nl);
            return;
        }
        let directive = region.directive;
        let header = self.header(directive);
        self.out.push_str(&header);
        self.out.push_str(self.nl);
        let mut attributes: Vec<&Attribute> = directive.attributes.iter().collect();
        attributes.sort_by_key(|a| layout_place(directive.object, a.name(tree)));
        for attribute in attributes {
            let line = self.attribute(directive, attribute);
            self.out.push_str(&line);
            self.out.push_str(self.nl);
        }
    }

    /// The header on one line. The words are in upper case except the type
    /// word of a field, and a field or an index ends its header with a space,
    /// as the dump does.
    fn header(&self, directive: &Directive) -> String {
        let tree = self.tree;
        let mut words: Vec<String> = Vec::new();
        let mut previous = String::new();
        for at in directive.tokens.start..self.header_end(directive) {
            let token = tree.tokens()[at as usize];
            if token.kind.is_trivia() {
                continue;
            }
            let written = tree.token_text(at);
            let word = if token.kind == TreeTokenKind::Word
                && !matches!(previous.as_str(), "AS" | "TYPE")
            {
                written.to_ascii_uppercase()
            } else {
                written.to_string()
            };
            previous = written.to_ascii_uppercase();
            words.push(word);
        }
        let mut header = words.join(" ");
        if directive.verb == Verb::Add
            && matches!(directive.object, ObjectKind::Field | ObjectKind::Index)
        {
            header.push(' ');
        }
        header
    }

    /// One attribute line: two spaces, the keyword in upper case, the tokens of
    /// the value as written, and the space that the dump puts after a trigger
    /// and after an index field.
    fn attribute(&self, directive: &Directive, attribute: &Attribute) -> String {
        let tree = self.tree;
        let keyword = attribute.name(tree).to_ascii_uppercase();
        let mut line = format!("  {keyword}");
        let structural = matches!(
            attribute.value,
            AttributeValue::Trigger(_) | AttributeValue::IndexField(_)
        );
        for at in attribute.tokens.start + 1..attribute.tokens.end {
            let token = tree.tokens()[at as usize];
            if token.kind.is_trivia() {
                continue;
            }
            let written = tree.token_text(at);
            line.push(' ');
            if structural && token.kind == TreeTokenKind::Word && is_structural_word(written) {
                line.push_str(&written.to_ascii_uppercase());
            } else {
                line.push_str(written);
            }
        }
        let spaced = directive.verb == Verb::Add
            && matches!(
                keyword.as_str(),
                "INDEX-FIELD" | "TABLE-TRIGGER" | "FIELD-TRIGGER"
            );
        if spaced {
            line.push(' ');
        }
        line
    }

    /// The trivia between two regions, from the token `from` to the token `to`:
    /// the comments on lines of their own, one blank line where the text has
    /// one or more, and, after a directive, a blank line when there is no
    /// comment. The first line of a gap after a directive is the end of that
    /// directive's line, and holds no comment (the directive would have taken
    /// it). `None` when the gap holds a byte that the tree does not read.
    fn gap(&mut self, from: u32, to: u32, at_start: bool) -> Option<()> {
        let tokens = &self.tree.tokens()[from as usize..to as usize];
        if tokens
            .iter()
            .any(|token| token.kind == TreeTokenKind::Error)
        {
            return None;
        }
        let mut items: Vec<(bool, &str)> = Vec::new();
        let mut blank = false;
        let mut line: Option<(u32, u32)> = None;
        let mut tail = !at_start;
        for (offset, token) in tokens.iter().enumerate() {
            let at = from + to_u32(offset);
            match token.kind {
                TreeTokenKind::LineComment | TreeTokenKind::BlockComment => {
                    line = Some((line.map_or(at, |(first, _)| first), at));
                }
                TreeTokenKind::Newline => {
                    if let Some((first, last)) = line.take() {
                        items.push((blank, self.span_text(first, last)));
                        blank = false;
                    } else if !tail {
                        blank = true;
                    }
                    tail = false;
                }
                _ => {}
            }
        }
        if let Some((first, last)) = line {
            items.push((blank, self.span_text(first, last)));
            blank = false;
        }
        if at_start && let Some(first) = items.first_mut() {
            first.0 = false;
        }
        if items.is_empty() {
            if !at_start {
                self.out.push_str(self.nl);
            }
            return Some(());
        }
        for (blank_before, comment) in items {
            if blank_before {
                self.out.push_str(self.nl);
            }
            self.out.push_str(comment.trim_end_matches('\r'));
            self.out.push_str(self.nl);
        }
        if blank {
            self.out.push_str(self.nl);
        }
        Some(())
    }

    /// The text from the start of token `first` to the end of token `last`.
    fn span_text(&self, first: u32, last: u32) -> &'t str {
        let tokens = self.tree.tokens();
        let (start, end) = (
            tokens[first as usize].span.start,
            tokens[last as usize].span.end,
        );
        &self.tree.text()[start as usize..end as usize]
    }

    /// The trailer: its tokens as written, with the count made again for the
    /// text before it.
    fn trailer(&mut self, from: u32, to: u32) {
        let tree = self.tree;
        let before = self.out.len();
        let first = tree.tokens()[from as usize].span.start as usize;
        let count = (from..to)
            .rev()
            .find(|&at| !tree.tokens()[at as usize].kind.is_trivia());
        let Some(count) = count else {
            self.out.push_str(&tree.text()[first..]);
            return;
        };
        let (written, token) = (tree.token_text(count), tree.tokens()[count as usize]);
        self.out
            .push_str(&tree.text()[first..token.span.start as usize]);
        let numeric =
            token.kind == TreeTokenKind::Word && written.bytes().all(|b| b.is_ascii_digit());
        if numeric {
            let (width, new) = (written.len(), trailer_count(&self.out[..before]));
            self.out.push_str(&format!("{new:0width$}"));
        } else {
            self.out.push_str(written);
        }
    }
}

/// The words of a trigger or an index field that the formatter writes in upper
/// case.
fn is_structural_word(word: &str) -> bool {
    [
        "OVERRIDE",
        "NO-OVERRIDE",
        "PROCEDURE",
        "CRC",
        "DELETE",
        "ASCENDING",
        "DESCENDING",
        "ABBREVIATED",
        "UNSORTED",
    ]
    .iter()
    .any(|known| word.eq_ignore_ascii_case(known))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::grammar::attribute_keywords;

    /// The attributes of the grammar that the printer never writes: the ones
    /// that the model drops, and the negative keyword of a flag.
    const NOT_PRINTED: &[(ObjectKind, &str)] = &[
        (ObjectKind::Table, "CAN-CREATE"),
        (ObjectKind::Table, "CAN-DELETE"),
        (ObjectKind::Table, "CAN-DUMP"),
        (ObjectKind::Table, "CAN-LOAD"),
        (ObjectKind::Table, "CAN-READ"),
        (ObjectKind::Table, "CAN-WRITE"),
        (ObjectKind::Table, "LABEL-SA"),
        (ObjectKind::Table, "REPLICATION"),
        (ObjectKind::Table, "VALMSG-SA"),
        (ObjectKind::Index, "BUFFER-POOL"),
        (ObjectKind::Field, "NULL-ALLOWED"),
        (ObjectKind::Field, "NOT-CASE-SENSITIVE"),
    ];

    /// The place of each attribute is the printer's: every keyword of the
    /// grammar is in the order that the probe printed, or is listed as one that
    /// the printer never writes, so a keyword added to the printer's layout and
    /// to the grammar gets its place here with no change of the formatter.
    #[test]
    fn the_order_has_each_attribute_that_the_printer_writes() {
        for kind in [
            ObjectKind::Table,
            ObjectKind::Field,
            ObjectKind::Index,
            ObjectKind::Sequence,
        ] {
            for keyword in attribute_keywords(kind) {
                let printed = layout_order(kind)
                    .iter()
                    .any(|known| known.keyword == keyword);
                let listed = NOT_PRINTED
                    .iter()
                    .any(|(k, word)| *k == kind && *word == keyword);
                assert!(
                    printed != listed,
                    "{} {keyword}: printed {printed}, listed as not printed {listed}",
                    kind.keyword()
                );
            }
        }
        assert!(
            layout_place(ObjectKind::Field, "FORMAT") < layout_place(ObjectKind::Field, "ORDER")
        );
        assert_eq!(
            layout_place(ObjectKind::Field, "NULL-ALLOWED"),
            layout_place(ObjectKind::Field, "MANDATORY")
        );
    }

    #[test]
    fn a_change_of_a_value_is_refused_and_a_change_of_white_space_is_not() {
        let add = "add table \"t\"\n  label \"a\"\n";
        let update = "update table \"t\"\n  label \"a\"\n";
        let delta = "rename table \"t\" to \"u\"\n";
        for text in [add, update, delta] {
            // A control: the text formats.
            assert!(matches!(format_df(text), DfFormat::Formatted(_)), "{text}");
            let changed = format_with(text, |out| {
                out.replace("\"a\"", "\"b\"").replace("\"u\"", "\"v\"")
            });
            assert_eq!(
                changed,
                DfFormat::Refused("the formatted text would change the schema".to_string()),
                "{text}"
            );
            let spaced = format_with(text, |out| format!("{out}\n\n# a comment\n"));
            assert!(matches!(spaced, DfFormat::Formatted(_)), "{text}");
        }
        // A change of what the loader says about the text is a change too.
        let more = format_with(add, |out| {
            format!("{out}\nADD FIELD \"f\" OF \"nosuch\" AS integer\n")
        });
        assert!(matches!(more, DfFormat::Refused(_)));
    }
}
