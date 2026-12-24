//! The text of a doc comment, read into its parts. The text is data: no HTML
//! is made of it.

use pulldown_cmark::{BrokenLink, CowStr, Event, LinkType, Options, Parser, Tag};

use crate::model::{Deprecation, Doc, DocLink, DocParam, DocTag, DocThrows, Finding, FindingKind};

/// A longer comment is not read.
const MAX_COMMENT_BYTES: usize = 64 * 1024;
/// The links that one doc keeps.
const MAX_LINKS: usize = 256;

/// The headings of the comment blocks that the OpenEdge tools write. The first
/// three say that a comment is such a block.
const HEADINGS: [&str; 12] = [
    "purpose",
    "description",
    "file",
    "syntax",
    "notes",
    "parameters",
    "input parameters",
    "output parameters",
    "author",
    "author(s)",
    "created",
    "history",
];

/// The doc of a comment: one comment, or a run of line comments or of block
/// comments. `None` when it says nothing.
pub(crate) fn parse(comments: &[&str]) -> Option<Doc> {
    let raw = comments.join("\n");
    let marked = is_marked(&raw);
    if raw.len() > MAX_COMMENT_BYTES {
        return Some(Doc {
            findings: vec![Finding {
                kind: FindingKind::TooLong,
                name: None,
            }],
            marked,
            strong: marked,
            ..Doc::default()
        });
    }
    let raw = raw.replace("\r\n", "\n");
    let lines = run_content(comments);
    let headed = lines
        .iter()
        .any(|l| heading(l).is_some_and(|(at, _)| at < 3));
    let parts = Parts::split(
        &lines.iter().map(String::as_str).collect::<Vec<_>>(),
        headed,
    );
    let mut doc = parts.into_doc(headed);
    let empty = doc == Doc::default();
    if empty {
        return None;
    }
    doc.marked = marked;
    doc.strong = marked || headed || !doc.tags.is_empty() || !doc.params.is_empty();
    // A change mark, as `/* 112233 */`, documents nothing.
    if !doc.strong && !lines.iter().any(|l| has_word(l)) {
        return None;
    }
    doc.raw = Some(raw);
    Some(doc)
}

/// Whether the line has a word of two letters or more that is not one letter
/// again and again.
fn has_word(line: &str) -> bool {
    line.split(|c: char| !c.is_alphanumeric()).any(|word| {
        let mut letters = word.chars().flat_map(char::to_lowercase);
        let first = letters.next();
        word.chars().all(char::is_alphabetic) && letters.any(|c| Some(c) != first)
    })
}

/// The content of each comment of a run. A comment that only draws or divides
/// is a blank line.
fn run_content(comments: &[&str]) -> Vec<String> {
    if comments.first().is_some_and(|c| c.starts_with("//")) {
        let joined = comments.join("\n").replace("\r\n", "\n");
        return content(&joined).into_iter().map(str::to_string).collect();
    }
    let mut lines: Vec<String> = Vec::new();
    for comment in comments {
        let comment = comment.replace("\r\n", "\n");
        let own = content(&comment);
        if own.is_empty() || is_divider(&own) {
            if lines.last().is_some_and(|l| !l.is_empty()) {
                lines.push(String::new());
            }
        } else {
            lines.extend(own.into_iter().map(str::to_string));
        }
    }
    if lines.last().is_some_and(String::is_empty) {
        lines.pop();
    }
    lines
}

/// `///`, or `/**` that does not start a row of stars.
pub(crate) fn is_marked(raw: &str) -> bool {
    if raw.starts_with("///") {
        return true;
    }
    raw.strip_prefix("/**")
        .is_some_and(|rest| !rest.starts_with(['*', '/']))
}

fn is_frame(c: char) -> bool {
    matches!(c, '*' | '-' | '=' | '#' | '_')
}

/// A line that only draws: three or more frame characters and no text.
fn is_rule(line: &str) -> bool {
    let line = line.trim();
    line.len() >= 3 && line.chars().all(is_frame)
}

/// The lines of the comment without its delimiters, its frame and its common
/// indentation.
fn content(raw: &str) -> Vec<&str> {
    let mut lines: Vec<&str> = if raw.starts_with("//") {
        raw.lines()
            .map(|line| {
                let line = line.trim_start().trim_start_matches('/');
                line.strip_prefix(' ').unwrap_or(line).trim_end()
            })
            .collect()
    } else {
        block_content(raw)
    };
    let blank_or_rule = |l: &&str| l.trim().is_empty() || is_rule(l);
    let end = lines.len() - lines.iter().rev().take_while(|l| blank_or_rule(l)).count();
    lines.truncate(end);
    let start = lines.iter().take_while(|l| blank_or_rule(l)).count();
    lines.split_off(start)
}

fn block_content(raw: &str) -> Vec<&str> {
    let inner = raw.strip_prefix("/*").unwrap_or(raw);
    let inner = inner.strip_suffix("*/").unwrap_or(inner);
    let inner = inner.trim_start_matches(['*', '-', '=', '!']);
    let inner = inner.trim_end_matches(['*', '-', '=']);
    let mut lines: Vec<&str> = inner.lines().map(str::trim_end).collect();
    let Some((first, rest)) = lines.split_first_mut() else {
        return lines;
    };
    *first = first.trim_start();
    let text = |l: &&str| !l.trim().is_empty() && !is_rule(l);
    let stars = |l: &str| {
        let line = l.trim_start();
        line.len() - line.trim_start_matches('*').len()
    };
    // The stars that each line of text starts with are the frame.
    let frame = rest.iter().filter(|l| text(l)).map(|l| stars(l)).min();
    if let Some(frame) = frame.filter(|frame| *frame > 0) {
        for line in rest {
            let line_text = line.trim_start();
            let line_text = &line_text[stars(line_text).min(frame)..];
            *line = line_text.strip_prefix(' ').unwrap_or(line_text);
        }
    } else {
        let indent = |l: &str| l.len() - l.trim_start_matches([' ', '\t']).len();
        let common = rest
            .iter()
            .filter(|l| text(l))
            .map(|l| indent(l))
            .min()
            .unwrap_or(0);
        for line in rest {
            *line = line.get(common..).unwrap_or_else(|| line.trim_start());
        }
    }
    lines
}

/// `/* ****  Definitions  **** */`, and the marks that the AppBuilder writes.
fn is_divider(lines: &[&str]) -> bool {
    let [line] = lines else {
        return false;
    };
    let line = line.trim();
    let framed =
        |mut ends: std::str::Chars<'_>| ends.by_ref().take_while(|c| is_frame(*c)).count() >= 3;
    let reversed: String = line.chars().rev().collect();
    (framed(line.chars()) && framed(reversed.chars())) || line.starts_with("_UIB")
}

/// Whether a line says which file the comment is about.
pub(crate) fn has_file_heading(comments: &[&str]) -> bool {
    run_content(comments)
        .iter()
        .filter_map(|l| heading(l))
        .any(|(at, _)| matches!(HEADINGS[at], "file" | "syntax"))
}

/// The index in [`HEADINGS`] and the text of a heading line.
fn heading(line: &str) -> Option<(usize, &str)> {
    let (name, text) = line.split_once(':')?;
    let name = name.trim();
    let at = HEADINGS.iter().position(|h| name.eq_ignore_ascii_case(h))?;
    Some((at, text.trim()))
}

/// `@name text`.
fn tag(line: &str) -> Option<(&str, &str)> {
    let rest = line.trim_start().strip_prefix('@')?;
    let end = rest
        .find(|c: char| !c.is_ascii_alphabetic())
        .unwrap_or(rest.len());
    let (name, text) = rest.split_at(end);
    let alone = text.is_empty() || text.starts_with(char::is_whitespace);
    (!name.is_empty() && alone).then(|| (name, text.trim()))
}

/// The text before the tags, the sections of a headed block and the tags.
#[derive(Default)]
struct Parts<'a> {
    text: Vec<&'a str>,
    sections: Vec<(usize, Vec<&'a str>)>,
    tags: Vec<(&'a str, Vec<&'a str>)>,
}

#[derive(Clone, Copy)]
enum Sink {
    Text,
    Section,
    Tag,
}

impl<'a> Parts<'a> {
    fn split(lines: &[&'a str], headed: bool) -> Self {
        let mut parts = Parts::default();
        let mut sink = Sink::Text;
        let mut fenced = false;
        for line in lines {
            if !fenced {
                if let Some((name, text)) = tag(line) {
                    parts.tags.push((name, vec![text]));
                    sink = Sink::Tag;
                    continue;
                }
                if headed && let Some((at, text)) = heading(line) {
                    parts.sections.push((at, vec![text]));
                    sink = Sink::Section;
                    continue;
                }
            }
            let trimmed = line.trim_start();
            if trimmed.starts_with("```") || trimmed.starts_with("~~~") {
                fenced = !fenced;
            }
            // The columns of a headed block are not Markdown.
            let line: &'a str = if headed && !fenced { trimmed } else { line };
            match sink {
                Sink::Text => parts.text.push(line),
                Sink::Section => {
                    if let Some((_, section)) = parts.sections.last_mut() {
                        section.push(line);
                    }
                }
                Sink::Tag => {
                    if let Some((_, tag)) = parts.tags.last_mut() {
                        tag.push(line.trim_start());
                    }
                }
            }
        }
        parts
    }

    fn into_doc(self, headed: bool) -> Doc {
        let mut doc = Doc::default();
        let body = if headed {
            headed_body(&self.text, &self.sections, &mut doc.tags)
        } else {
            joined(&self.text)
        };
        for (name, lines) in &self.tags {
            read_tag(&mut doc, name, &joined(lines));
        }
        doc.summary = first_paragraph(&body);
        collect_links(&body, &mut doc.links);
        for text in tag_texts(&doc) {
            collect_links(&text, &mut doc.links);
        }
        doc.body = (!body.is_empty()).then_some(body);
        doc
    }
}

fn joined(lines: &[&str]) -> String {
    lines.join("\n").trim_matches('\n').trim_end().to_string()
}

/// The sections of a headed block as paragraphs: the purpose first, then the
/// text before the first heading, the description and the rest.
fn headed_body(text: &[&str], sections: &[(usize, Vec<&str>)], tags: &mut Vec<DocTag>) -> String {
    let mut purpose = Vec::new();
    let mut description = Vec::new();
    let mut rest = Vec::new();
    for (at, lines) in sections {
        let said = joined(lines);
        if said.is_empty() || said.eq_ignore_ascii_case("<none>") {
            continue;
        }
        let label = match HEADINGS[*at] {
            "purpose" => {
                purpose.push(said);
                continue;
            }
            "description" => {
                description.push(said);
                continue;
            }
            // The unit names the file.
            "file" => continue,
            name @ ("syntax" | "created") => {
                tags.push(named(name, said));
                continue;
            }
            "author" | "author(s)" => {
                tags.push(named("author", said));
                continue;
            }
            "notes" => "Notes",
            "parameters" => "Parameters",
            "input parameters" => "Input Parameters",
            "output parameters" => "Output Parameters",
            _ => "History",
        };
        let join = if opens_block(&said) { "\n" } else { " " };
        rest.push(format!("{label}:{join}{said}"));
    }
    let before = Some(joined(text)).filter(|t| !t.is_empty());
    // The text before the first heading names the program and its history.
    let paragraphs: Vec<String> = purpose
        .into_iter()
        .chain(description)
        .chain(before)
        .chain(rest)
        .collect();
    paragraphs.join("\n\n")
}

/// Whether `text` starts a code fence or a list, which Markdown reads only at
/// the start of a line.
fn opens_block(text: &str) -> bool {
    ["```", "~~~", "- ", "* ", "+ ", "1. "]
        .iter()
        .any(|mark| text.trim_start().starts_with(mark))
}

fn named(name: &str, text: String) -> DocTag {
    DocTag {
        name: name.to_string(),
        text,
    }
}

/// The first word of `text`, and the rest.
fn first_word(text: &str) -> (&str, &str) {
    let end = text.find(char::is_whitespace).unwrap_or(text.len());
    let (word, rest) = text.split_at(end);
    (word, rest.trim_start())
}

/// A word that can stand between `@param` and the name: a mode, the kind of an
/// ABL parameter, or a `[in]` or `{type}` mark.
fn is_before_name(word: &str) -> bool {
    const WORDS: [&str; 9] = [
        "input",
        "output",
        "input-output",
        "table",
        "temp-table",
        "table-handle",
        "dataset",
        "dataset-handle",
        "buffer",
    ];
    WORDS.iter().any(|w| word.eq_ignore_ascii_case(w))
        || (word.starts_with('[') && word.ends_with(']'))
        || (word.starts_with('{') && word.ends_with('}'))
}

/// `[in]`, `[out]` and their like say the direction of a parameter.
fn is_direction(written: &str) -> bool {
    const WORDS: [&str; 9] = [
        "in",
        "out",
        "in-out",
        "io",
        "input",
        "output",
        "input-output",
        "return",
        "returns",
    ];
    WORDS.iter().any(|w| written.eq_ignore_ascii_case(w))
}

fn read_tag(doc: &mut Doc, name: &str, text: &str) {
    match name.to_ascii_lowercase().as_str() {
        "param" => {
            let (mut word, mut rest) = first_word(text);
            while is_before_name(word) && !rest.is_empty() {
                (word, rest) = first_word(rest);
            }
            let name = word.trim_end_matches(':');
            if !name.is_empty() {
                doc.params.push(DocParam {
                    name: name.to_string(),
                    text: rest.strip_prefix("- ").unwrap_or(rest).to_string(),
                });
            }
        }
        "return" | "returns" => doc.returns = Some(text.to_string()),
        "throws" | "exception" => {
            let (ty, rest) = first_word(text);
            if !ty.is_empty() {
                doc.throws.push(DocThrows {
                    ty: ty.to_string(),
                    text: rest.to_string(),
                });
            }
        }
        "deprecated" => {
            doc.deprecated = Some(Deprecation {
                since: None,
                message: Some(text.to_string()).filter(|t| !t.is_empty()),
            });
        }
        _ => doc.tags.push(named(name, text.to_string())),
    }
}

fn tag_texts(doc: &Doc) -> Vec<String> {
    let params = doc.params.iter().map(|p| &p.text);
    let throws = doc.throws.iter().map(|t| &t.text);
    let tags = doc.tags.iter().map(|t| &t.text);
    let deprecated = doc.deprecated.iter().filter_map(|d| d.message.as_ref());
    params
        .chain(&doc.returns)
        .chain(throws)
        .chain(deprecated)
        .chain(tags)
        .cloned()
        .collect()
}

/// The first paragraph of the Markdown `body`, as written. A copyright notice
/// says nothing about the item, and most old files open with one.
fn first_paragraph(body: &str) -> Option<String> {
    Parser::new(body)
        .into_offset_iter()
        .filter(|(event, _)| matches!(event, Event::Start(Tag::Paragraph)))
        .map(|(_, at)| body[at].trim_end())
        .find(|paragraph| !is_copyright_notice(paragraph))
        .map(str::to_string)
}

/// Whether the first line of the paragraph is a copyright notice.
fn is_copyright_notice(paragraph: &str) -> bool {
    let line = paragraph.lines().next().unwrap_or_default();
    let line = line.to_ascii_lowercase();
    ["copyright", "all rights reserved", "\u{a9}"]
        .iter()
        .any(|sign| line.contains(sign))
}

/// Add the links of `text` that `links` does not have: `[name]` with no URL,
/// and `{@link name label}`.
fn collect_links(text: &str, links: &mut Vec<DocLink>) {
    let mut found: Vec<(usize, String)> = Vec::new();
    let callback = |link: BrokenLink<'_>| -> Option<(CowStr<'_>, CowStr<'_>)> {
        let wanted = matches!(
            link.link_type,
            LinkType::Shortcut | LinkType::Collapsed | LinkType::Reference
        );
        // `values[i]` is a subscript.
        let subscript = text[..link.span.start]
            .chars()
            .next_back()
            .is_some_and(|c| c.is_alphanumeric() || c == '_');
        if wanted && !subscript && found.len() < MAX_LINKS {
            found.push((link.span.start, link.reference.to_string()));
        }
        None
    };
    Parser::new_with_broken_link_callback(text, Options::empty(), Some(callback)).for_each(drop);
    for (at, _) in text.match_indices("{@link").take(MAX_LINKS) {
        let rest = text[at + "{@link".len()..].trim_start();
        let end = rest.find(|c: char| c == '}' || c.is_whitespace());
        if let Some(end) = end {
            found.push((at, rest[..end].to_string()));
        }
    }
    found.sort_by_key(|(at, _)| *at);
    for (_, written) in found {
        if links.len() >= MAX_LINKS {
            return;
        }
        if is_item_name(&written)
            && !is_direction(&written)
            && !links.iter().any(|l| l.text == written)
        {
            links.push(DocLink {
                text: written,
                ty: None,
                member: None,
                class: None,
            });
        }
    }
}

/// The parts of a link: the type or member it names, and the member after
/// `:` or `#`.
pub(crate) fn link_parts(written: &str) -> (&str, Option<&str>) {
    let written = written.trim_matches('`');
    let written = written.strip_suffix("()").unwrap_or(written);
    match written.split_once([':', '#']) {
        Some((name, member)) => (name, Some(member)),
        None => (written, None),
    }
}

/// Whether the text of a link can name an item: `a.b.Name` or `Name:member`.
fn is_item_name(written: &str) -> bool {
    let (name, member) = link_parts(written);
    let word = |w: &str| {
        w.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && w.chars()
                .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-'))
    };
    name.split('.').all(word) && member.is_none_or(word)
}
