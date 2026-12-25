//! A doc comment as the Markdown of a hover, and a hover as plain text.
//!
//! The comment is data that anyone could have written. Its Markdown is parsed
//! and written again from the parts that are allowed: paragraphs, headings,
//! lists, emphasis and code. All other text is escaped, so no HTML and no link
//! of a comment reaches a client. A `[Name]` that has a place in the workspace
//! becomes a link to it.

use oxabl_apimodel::{Deprecation, Doc, FindingKind};
use pulldown_cmark::{
    BrokenLink, CodeBlockKind, CowStr, Event, HeadingLevel, LinkType, Options, Parser, Tag, TagEnd,
};

use crate::navigate::Places;

/// The characters of one comment that are shown.
const MAX_SHOWN_CHARS: usize = 6000;
/// Lists deeper than this are written at this depth.
const MAX_LIST_DEPTH: usize = 6;

const CUT: &str = "The comment is cut here.";
const TOO_LONG: &str = "The comment is too long to show.";

/// What is left to show of one comment.
struct Budget {
    left: usize,
    cut: bool,
}

impl Budget {
    fn take<'a>(&mut self, text: &'a str) -> &'a str {
        match text.char_indices().nth(self.left) {
            Some((at, _)) => {
                self.left = 0;
                self.cut = true;
                &text[..at]
            }
            None => {
                self.left -= text.chars().count();
                text
            }
        }
    }
}

/// `doc` as Markdown: the deprecation, the body, the parameters, the return
/// value, the errors and the references. `None` when it says nothing.
pub(crate) fn markdown(doc: &Doc, places: &Places) -> Option<String> {
    let rewrite = |text: &str| rewrite(text, places);
    let mut budget = Budget {
        left: MAX_SHOWN_CHARS,
        cut: false,
    };
    let mut parts = Vec::new();
    if let Some(deprecated) = &doc.deprecated {
        parts.push(deprecation(deprecated, &mut budget, places));
    }
    if let Some(body) = &doc.body {
        parts.push(rewrite(budget.take(body)));
    }
    let item = |name: &str, text: &str, budget: &mut Budget| {
        let name = inline_code(budget.take(name));
        let text = one_line(&rewrite(budget.take(text)));
        match text.is_empty() {
            true => format!("- {name}"),
            false => format!("- {name}: {text}"),
        }
    };
    if !doc.params.is_empty() && !budget.cut {
        let mut list = Vec::new();
        for p in &doc.params {
            if budget.cut {
                break;
            }
            list.push(item(&p.name, &p.text, &mut budget));
        }
        parts.push(format!("**Parameters**\n\n{}", list.join("\n")));
    }
    if let Some(returns) = doc.returns.as_deref().filter(|_| !budget.cut) {
        parts.push(format!("**Returns** {}", rewrite(budget.take(returns))));
    }
    if !doc.throws.is_empty() && !budget.cut {
        let mut list = Vec::new();
        for t in &doc.throws {
            if budget.cut {
                break;
            }
            list.push(item(&t.ty, &t.text, &mut budget));
        }
        parts.push(format!("**Throws**\n\n{}", list.join("\n")));
    }
    let mut see = Vec::new();
    for t in doc
        .tags
        .iter()
        .filter(|t| t.name.eq_ignore_ascii_case("see"))
    {
        if budget.cut {
            break;
        }
        see.push(format!("- {}", one_line(&rewrite(budget.take(&t.text)))));
    }
    if !see.is_empty() {
        parts.push(format!("**See also**\n\n{}", see.join("\n")));
    }
    if budget.cut {
        parts.push(CUT.to_string());
    }
    if doc.findings.iter().any(|f| f.kind == FindingKind::TooLong) {
        parts.push(TOO_LONG.to_string());
    }
    parts.retain(|part| !part.is_empty());
    (!parts.is_empty()).then(|| parts.join("\n\n"))
}

/// `doc` with a line that says which type it is taken from.
pub(crate) fn from_type(name: &str, doc: &str) -> String {
    format!("From {}:\n\n{doc}", inline_code(name))
}

fn deprecation(deprecated: &Deprecation, budget: &mut Budget, places: &Places) -> String {
    let mut out = String::from("**Deprecated**");
    if let Some(since) = &deprecated.since {
        out.push_str(" since ");
        out.push_str(&one_line(&rewrite(budget.take(since), places)));
    }
    out.push('.');
    if let Some(message) = &deprecated.message {
        let message = one_line(&rewrite(budget.take(message), places));
        if !message.is_empty() {
            out.push(' ');
            out.push_str(&message);
        }
    }
    out
}

/// The lines of `text` as one, for an item of a list.
fn one_line(text: &str) -> String {
    let lines: Vec<&str> = text.lines().map(str::trim).collect();
    lines
        .iter()
        .filter(|l| !l.is_empty())
        .copied()
        .collect::<Vec<_>>()
        .join(" ")
}

/// The longest run of backticks in `text`.
fn backticks(text: &str) -> usize {
    text.split(|c| c != '`').map(str::len).max().unwrap_or(0)
}

fn inline_code(text: &str) -> String {
    let text = one_line(text);
    let fence = "`".repeat(backticks(&text) + 1);
    match text.starts_with('`') || text.ends_with('`') {
        true => format!("{fence} {text} {fence}"),
        false => format!("{fence}{text}{fence}"),
    }
}

/// Write `text` so that Markdown reads it as the characters that it is.
fn escape(text: &str, out: &mut String) {
    let mut line_start = out.is_empty() || out.ends_with('\n') || out.ends_with("- ");
    let mut before = out.chars().next_back();
    for (at, c) in text.char_indices() {
        let after = &text[at + c.len_utf8()..];
        let word = |c: Option<char>| c.is_some_and(char::is_alphanumeric);
        let escaped = match c {
            '\\' | '`' | '*' | '[' | ']' | '<' | '>' | '#' | '|' | '~' | '&' | '@' => true,
            // Between letters an underscore is no emphasis.
            '_' => !(word(before) && word(after.chars().next())),
            // Not a link that a client makes of bare text.
            ':' => after.starts_with("//"),
            '.' => {
                let word = &text.as_bytes()[..at];
                word.len() >= 3 && word[word.len() - 3..].eq_ignore_ascii_case(b"www")
            }
            '-' | '+' | '=' => line_start,
            _ => false,
        };
        // `1.` or `1)` at the start of a line starts a list.
        let numbered = matches!(c, '.' | ')')
            && (after.is_empty() || after.starts_with([' ', '\t', '\n']))
            && !out.is_empty()
            && out
                .rsplit('\n')
                .next()
                .is_some_and(|l| !l.is_empty() && l.bytes().all(|b| b.is_ascii_digit()));
        if escaped || numbered {
            out.push('\\');
        }
        out.push(c);
        line_start = line_start && c == ' ';
        before = Some(c);
    }
}

/// The Markdown of a comment, written again from the parts that are allowed.
struct Writer<'p> {
    places: &'p Places,
    /// The place of the open link.
    link: Option<String>,
    out: String,
    /// The next number of each open list; `None` for a list of bullets.
    lists: Vec<Option<u64>>,
    /// The text of the open code block and its language.
    code: Option<(String, String)>,
}

impl Writer<'_> {
    /// Start a block: a blank line after what is written, or the next line in a
    /// list.
    fn block(&mut self) {
        if self.out.is_empty() || self.out.ends_with("- ") || self.out.ends_with(". ") {
            return;
        }
        let wanted = if self.lists.is_empty() { 2 } else { 1 };
        let have = self.out.len() - self.out.trim_end_matches('\n').len();
        for _ in have..wanted {
            self.out.push('\n');
        }
    }

    fn start(&mut self, tag: &Tag<'_>) {
        match tag {
            Tag::Paragraph => self.block(),
            Tag::Heading { level, .. } => {
                self.block();
                let depth = match level {
                    HeadingLevel::H1 => 1,
                    HeadingLevel::H2 => 2,
                    HeadingLevel::H3 => 3,
                    HeadingLevel::H4 => 4,
                    HeadingLevel::H5 => 5,
                    HeadingLevel::H6 => 6,
                };
                self.out.push_str(&"#".repeat(depth));
                self.out.push(' ');
            }
            Tag::CodeBlock(kind) => {
                let language = match kind {
                    CodeBlockKind::Fenced(info) => info.split_whitespace().next().unwrap_or(""),
                    CodeBlockKind::Indented => "",
                };
                let plain = language.chars().all(|c| c.is_ascii_alphanumeric());
                let language = if plain { language } else { "" };
                self.code = Some((String::new(), language.to_string()));
            }
            Tag::List(first) => {
                if self.lists.is_empty() {
                    self.block();
                }
                self.lists.push(*first);
            }
            Tag::Item => {
                if !self.out.is_empty() && !self.out.ends_with('\n') {
                    self.out.push('\n');
                }
                let depth = self.lists.len().clamp(1, MAX_LIST_DEPTH) - 1;
                self.out.push_str(&"   ".repeat(depth));
                match self.lists.last_mut() {
                    Some(Some(next)) => {
                        self.out.push_str(&format!("{next}. "));
                        *next = next.saturating_add(1);
                    }
                    _ => self.out.push_str("- "),
                }
            }
            Tag::Emphasis => self.out.push('*'),
            Tag::Strong => self.out.push_str("**"),
            Tag::Link {
                link_type:
                    LinkType::ShortcutUnknown | LinkType::ReferenceUnknown | LinkType::CollapsedUnknown,
                dest_url,
                ..
            } => {
                self.out.push('[');
                self.link = Some(dest_url.to_string());
            }
            // Another link or an image gives its text only.
            _ => {}
        }
    }

    fn end(&mut self, tag: TagEnd) {
        match tag {
            TagEnd::CodeBlock => {
                let Some((code, language)) = self.code.take() else {
                    return;
                };
                self.block();
                let fence = "`".repeat((backticks(&code) + 1).max(3));
                let code = code.strip_suffix('\n').unwrap_or(&code);
                self.out
                    .push_str(&format!("{fence}{language}\n{code}\n{fence}"));
            }
            TagEnd::List(_) => {
                self.lists.pop();
            }
            TagEnd::Emphasis => self.out.push('*'),
            TagEnd::Strong => self.out.push_str("**"),
            TagEnd::Link => {
                if let Some(place) = self.link.take() {
                    self.out.push_str(&format!("]({place})"));
                }
            }
            _ => {}
        }
    }

    fn text(&mut self, text: &str) {
        match &mut self.code {
            Some((code, _)) => code.push_str(text),
            None => self.prose(text),
        }
    }

    /// Text of a paragraph, where `{@link name label}` can stand.
    fn prose(&mut self, mut text: &str) {
        const OPEN: &str = "{@link";
        let mut from = 0;
        while let Some(at) = text[from..].find(OPEN).map(|at| from + at) {
            from = at + OPEN.len();
            let Some((inside, rest)) = text[from..].split_once('}') else {
                break;
            };
            let inside = inside.trim();
            let (name, label) = inside
                .split_once(char::is_whitespace)
                .unwrap_or((inside, ""));
            let Some(place) = self.places.get(name) else {
                continue;
            };
            escape(&text[..at], &mut self.out);
            self.out.push('[');
            let label = label.trim();
            escape(if label.is_empty() { name } else { label }, &mut self.out);
            self.out.push_str(&format!("]({place})"));
            text = rest;
            from = 0;
        }
        escape(text, &mut self.out);
    }
}

/// `body` written again from the parts of it that are allowed.
fn rewrite(body: &str, places: &Places) -> String {
    let mut writer = Writer {
        places,
        link: None,
        out: String::new(),
        lists: Vec::new(),
        code: None,
    };
    // A `[name]` with no URL that has a place; `values[i]` is a subscript.
    let placed = |link: BrokenLink<'_>| -> Option<(CowStr<'_>, CowStr<'_>)> {
        let subscript = body[..link.span.start]
            .chars()
            .next_back()
            .is_some_and(|c| c.is_alphanumeric() || c == '_');
        let place = places.get(link.reference.as_ref())?;
        (!subscript).then(|| (place.clone().into(), "".into()))
    };
    // Text comes in pieces; the escaping looks at its neighbours.
    let mut pending = String::new();
    for event in Parser::new_with_broken_link_callback(body, Options::empty(), Some(placed)) {
        if let Event::Text(text) | Event::Html(text) | Event::InlineHtml(text) = &event {
            pending.push_str(text);
            continue;
        }
        if !pending.is_empty() {
            writer.text(pending.trim_end_matches('\n'));
            pending.clear();
        }
        match event {
            Event::Start(tag) => writer.start(&tag),
            Event::End(tag) => writer.end(tag),
            Event::Code(code) => writer.out.push_str(&inline_code(&code)),
            Event::SoftBreak => writer.text("\n"),
            Event::HardBreak => writer.out.push_str("\\\n"),
            _ => {}
        }
    }
    writer.text(&pending);
    writer.out.trim_end().to_string()
}

/// `markdown` without its marks, for a client that shows plain text only.
#[must_use]
pub fn plain_text(markdown: &str) -> String {
    let mut out = String::new();
    let block = |out: &mut String| {
        if !out.is_empty() {
            while !out.ends_with("\n\n") {
                out.push('\n');
            }
        }
    };
    // The address of the open link, which plain text cannot hide behind a word.
    let mut address = None;
    for event in Parser::new_ext(markdown, Options::empty()) {
        match event {
            Event::Start(Tag::Link { dest_url, .. }) => {
                address = dest_url.starts_with("https://").then_some(dest_url);
            }
            Event::End(TagEnd::Link) => {
                if let Some(address) = address.take() {
                    out.push_str(&format!(" ({address})"));
                }
            }
            Event::Start(Tag::Paragraph | Tag::Heading { .. } | Tag::CodeBlock(_)) => {
                if !out.ends_with("- ") {
                    block(&mut out);
                }
            }
            Event::Start(Tag::List(_)) => block(&mut out),
            Event::Start(Tag::Item) => {
                if !out.is_empty() && !out.ends_with('\n') {
                    out.push('\n');
                }
                out.push_str("- ");
            }
            Event::Text(text) | Event::Code(text) | Event::Html(text) | Event::InlineHtml(text) => {
                out.push_str(&text);
            }
            Event::SoftBreak | Event::HardBreak => out.push('\n'),
            _ => {}
        }
    }
    out.truncate(out.trim_end().len());
    out
}
