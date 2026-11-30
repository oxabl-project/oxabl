//! The text of the views, in the shape OpenEdge 12.8 writes: the listing with
//! its page headers and block table, the debug list, the preprocessed text,
//! and the XREF as text and as XML. The shapes come from a real compile; the
//! tests below hold the real text.

use std::path::Path;

use super::resolve;
use super::scan::scan;

/// How deep an include may nest in a view.
const DEPTH: usize = 8;
/// The date and time of every header, so that a test can compare text.
pub const STAMP: &str = "01/01/2026 00:00:00";
/// The `Source-guid` of every compile.
const GUID: &str = "qCgY0ArnxZD8FFgoQMeA8A";

/// One line of the expanded source.
pub struct Line {
    /// The number of the include that holds the line; `0` for the unit.
    pub include: usize,
    /// The line in its own file, from 1.
    pub number: usize,
    pub text: String,
    /// The line is an include reference, which the debug list leaves empty.
    pub reference: bool,
}

/// One reference of the cross-reference.
pub struct Reference {
    pub file: String,
    pub line: usize,
    pub kind: &'static str,
    pub identifier: String,
}

/// What a walk over the unit and its includes finds.
#[derive(Default)]
pub struct Walk {
    pub lines: Vec<Line>,
    pub references: Vec<Reference>,
    /// The files of the includes, by number minus one.
    includes: Vec<String>,
    /// An include is read byte by byte (`Context::latin1`).
    latin1: bool,
}

/// The name of the variable that `DEFINE VARIABLE <name> ...` declares.
fn defined(line: &str) -> Option<&str> {
    let mut words = line.split_whitespace();
    let (define, variable) = (words.next()?, words.next()?);
    (define.eq_ignore_ascii_case("DEFINE") && variable.eq_ignore_ascii_case("VARIABLE"))
        .then(|| words.next())?
}

/// The include that a line is made of alone: `{name args}`.
fn include_of(line: &str) -> Option<&str> {
    let inner = line.trim().strip_prefix('{')?.strip_suffix('}')?;
    inner.split_whitespace().next().map(|n| n.trim_matches('"'))
}

impl Walk {
    /// Walks `source`, which `shown` names, through the includes on `propath`.
    pub fn of(shown: &str, source: &str, found: (&[String], &Path), latin1: bool) -> Walk {
        let (propath, dlc) = found;
        let mut walk = Walk {
            latin1,
            ..Walk::default()
        };
        walk.add(shown, source, 0, (propath, dlc));
        walk
    }

    fn add(&mut self, shown: &str, source: &str, include: usize, found: (&[String], &Path)) {
        for (at, line) in source.lines().enumerate() {
            let number = at + 1;
            let found_in_line = scan(line);
            let target = include_of(line)
                .filter(|_| include < DEPTH)
                .and_then(|name| resolve::find(found.0, name, found.1));
            self.lines.push(Line {
                include,
                number,
                text: line.to_string(),
                reference: target.is_some(),
            });
            if let Some(name) = defined(line) {
                self.references.push(Reference {
                    file: shown.to_string(),
                    line: number,
                    kind: "STRING",
                    identifier: name.to_string(),
                });
            }
            for text in &found_in_line.include_texts {
                self.references.push(Reference {
                    file: shown.to_string(),
                    line: number,
                    kind: "INCLUDE",
                    identifier: text.clone(),
                });
            }
            for class in &found_in_line.classes {
                self.references.push(Reference {
                    file: shown.to_string(),
                    line: number,
                    kind: "NEW",
                    identifier: class.clone(),
                });
            }
            let Some(target) = target else { continue };
            let Ok(bytes) = std::fs::read(&target.real) else {
                continue;
            };
            let body = match self.latin1 {
                true => bytes.iter().map(|byte| char::from(*byte)).collect(),
                false => String::from_utf8_lossy(&bytes).into_owned(),
            };
            let known = self.includes.iter().position(|file| *file == target.shown);
            let index = known.unwrap_or_else(|| {
                self.includes.push(target.shown.clone());
                self.includes.len() - 1
            });
            self.add(&target.shown, &body, index + 1, found);
            // What follows the include on the line of the reference.
            self.lines.push(Line {
                include,
                number,
                text: " ".to_string(),
                reference: false,
            });
        }
    }
}

fn header(name: &str, page: usize) -> String {
    format!("{name:<38}{STAMP}   PROGRESS(R) Page {page}   \n\n")
}

/// The listing: the numbered lines with the number of the include and the
/// block, then the block table.
pub fn listing(shown: &str, walk: &Walk) -> String {
    let mut text = header(shown, 1);
    text.push_str("{} Line Blk\n-- ---- ---\n");
    for line in &walk.lines {
        let include = match line.include {
            0 => String::new(),
            number => number.to_string(),
        };
        text.push_str(&format!(
            "{include:>2} {:>4} {:>3} {}\n",
            line.number, "", line.text
        ));
    }
    text.push('\u{c}');
    text.push_str(&header(shown, 2));
    text.push_str(
        "     File Name       Line Blk. Type   Tran            Blk. Label            \n\
         -------------------- ---- ----------- ---- --------------------------------\n",
    );
    text.push_str(&format!(
        "{shown:<20} {:>4} {:<11} {:<4} {:<33}\n\u{c}",
        0, "Procedure", "No", ""
    ));
    text
}

/// The debug list: every line of the expanded source, numbered in a row.
pub fn debug_list(walk: &Walk) -> String {
    walk.lines
        .iter()
        .enumerate()
        .map(|(at, line)| {
            let text = if line.reference { "" } else { &line.text };
            format!("{:>9}   {text}\n", at + 1)
        })
        .collect()
}

/// The preprocessed text: the includes in place of their references.
pub fn preprocessed(walk: &Walk) -> String {
    walk.lines
        .iter()
        .filter(|line| !line.reference)
        .map(|line| format!("{}\n", line.text))
        .collect()
}

/// A field of a text XREF row: in quotes, with doubled quotes, when it holds
/// a space or a quote.
fn field(text: &str) -> String {
    match text.contains([' ', '"']) {
        true => format!("\"{}\"", text.replace('"', "\"\"")),
        false => text.to_string(),
    }
}

/// The text XREF: the `COMPILE` row, the code pages, and a row for each
/// reference in source order. The source column names the unit; the second
/// column names the file that holds the reference.
pub fn xref_text(name: &str, shown: &str, walk: &Walk) -> String {
    let unit = field(shown);
    let mut text = format!("{unit} {unit} 1 COMPILE {}\n", field(name));
    for kind in ["CPINTERNAL", "CPSTREAM"] {
        text.push_str(&format!("{unit} {unit} 1 {kind} UTF-8\n"));
    }
    for reference in &walk.references {
        let file = field(&reference.file);
        let line = reference.line;
        let identifier = &reference.identifier;
        text.push_str(&match reference.kind {
            "STRING" => format!(
                "{unit} {file} {line} STRING \"{identifier}\" {} NONE UNTRANSLATABLE \n",
                identifier.len()
            ),
            kind => format!("{unit} {file} {line} {kind} {}\n", field(identifier)),
        });
    }
    text
}

/// Escapes an attribute value as OpenEdge 12.8 does: `>` stays as it is.
fn escape(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('"', "&quot;")
}

const NAMESPACE: &str = "uri:schemas-progress-com:XREFD:0005";

fn xml_reference(out: &mut String, number: usize, seq: usize, reference: &Reference) {
    let (kind, identifier) = (reference.kind, escape(&reference.identifier));
    out.push_str(&format!(
        "    <Reference Reference-type=\"{kind}\" Object-identifier=\"{identifier}\">\n\
         \x20     <Source-guid>{GUID}</Source-guid>\n\
         \x20     <File-num>{number}</File-num>\n\
         \x20     <Ref-seq>{seq}</Ref-seq>\n\
         \x20     <Line-num>{}</Line-num>\n\
         \x20     <Object-context/>\n\
         \x20     <Access-mode/>\n\
         \x20     <Data-member-ref/>\n\
         \x20     <Temp-ref/>\n\
         \x20     <Detail/>\n\
         \x20     <Is-static>false</Is-static>\n\
         \x20     <Is-abstract>false</Is-abstract>\n",
        reference.line
    ));
    if kind == "STRING" {
        out.push_str(&format!(
            "      <String-ref>\n\
             \x20       <Source-guid>{GUID}</Source-guid>\n\
             \x20       <Ref-seq>{seq}</Ref-seq>\n\
             \x20       <Max-length>{}</Max-length>\n\
             \x20       <Justification>NONE</Justification>\n\
             \x20       <Translatable>false</Translatable>\n\
             \x20     </String-ref>\n",
            reference.identifier.len()
        ));
    }
    out.push_str("    </Reference>\n");
}

/// The XML XREF: a `Source` element for each file in the order of first
/// reference, each with the references that sit in it. `Ref-seq` counts in
/// source order across the files.
pub fn xref_xml(name: &str, shown: &str, walk: &Walk) -> String {
    let mut files: Vec<&str> = vec![shown];
    let compile = Reference {
        file: shown.to_string(),
        line: 1,
        kind: "COMPILE",
        identifier: name.to_string(),
    };
    let code_pages = ["CPINTERNAL", "CPSTREAM"].map(|kind| Reference {
        file: shown.to_string(),
        line: 1,
        kind,
        identifier: "UTF-8".to_string(),
    });
    let all: Vec<&Reference> = std::iter::once(&compile)
        .chain(&code_pages)
        .chain(&walk.references)
        .collect();
    for reference in &all {
        if !files.contains(&reference.file.as_str()) {
            files.push(&reference.file);
        }
    }
    let mut out = format!(
        "<?xml version=\"1.0\"?>\n<Cross-reference xmlns=\"{NAMESPACE}\" xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\">\n"
    );
    for (at, file) in files.iter().enumerate() {
        out.push_str(&format!(
            "  <Source xmlns=\"{NAMESPACE}\" File-name=\"{}\">\n    <Source-guid>{GUID}</Source-guid>\n    <File-num>{}</File-num>\n",
            escape(file),
            at + 1
        ));
        for (seq, reference) in all.iter().enumerate() {
            if reference.file == *file {
                xml_reference(&mut out, at + 1, seq + 1, reference);
            }
        }
        out.push_str("  </Source>\n");
    }
    out.push_str("</Cross-reference>\n");
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn real_walk() -> Walk {
        let line = |include, number, text: &str, reference| Line {
            include,
            number,
            text: text.to_string(),
            reference,
        };
        let reference = |file: &str, line, kind, identifier: &str| Reference {
            file: file.to_string(),
            line,
            kind,
            identifier: identifier.to_string(),
        };
        Walk {
            lines: vec![
                line(0, 1, "DEFINE VARIABLE x AS INTEGER NO-UNDO.", false),
                line(0, 2, "{view_inc.i}", true),
                line(1, 1, "DEFINE VARIABLE y AS INTEGER NO-UNDO.", false),
                line(0, 2, " ", false),
                line(0, 3, "x = 1.", false),
            ],
            references: vec![
                reference("src/view_main.p", 1, "STRING", "x"),
                reference("src/view_main.p", 2, "INCLUDE", "view_inc.i"),
                reference("src/view_inc.i", 1, "STRING", "y"),
            ],
            includes: vec!["src/view_inc.i".to_string()],
            latin1: false,
        }
    }

    /// The listing that OpenEdge 12.8.9 wrote for the same source, with its
    /// own date.
    #[test]
    fn the_listing_is_the_text_of_the_real_one() {
        let real = "src/view_main.p                       11/30/2026 04:49:19   PROGRESS(R) Page 1   \n\n{} Line Blk\n-- ---- ---\n      1     DEFINE VARIABLE x AS INTEGER NO-UNDO.\n      2     {view_inc.i}\n 1    1     DEFINE VARIABLE y AS INTEGER NO-UNDO.\n      2      \n      3     x = 1.\n\u{c}src/view_main.p                       11/30/2026 04:49:19   PROGRESS(R) Page 2   \n\n     File Name       Line Blk. Type   Tran            Blk. Label            \n-------------------- ---- ----------- ---- --------------------------------\nsrc/view_main.p         0 Procedure   No                                    \n\u{c}";
        let made = listing("src/view_main.p", &real_walk());
        assert_eq!(made, real.replace("11/30/2026 04:49:19", STAMP));
    }

    #[test]
    fn the_debug_list_and_the_preprocessed_text_are_the_real_ones() {
        assert_eq!(
            debug_list(&real_walk()),
            "        1   DEFINE VARIABLE x AS INTEGER NO-UNDO.\n        2   \n        3   DEFINE VARIABLE y AS INTEGER NO-UNDO.\n        4    \n        5   x = 1.\n"
        );
        assert_eq!(
            preprocessed(&real_walk()),
            "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nDEFINE VARIABLE y AS INTEGER NO-UNDO.\n \nx = 1.\n"
        );
    }

    #[test]
    fn the_text_xref_has_the_real_rows() {
        assert_eq!(
            xref_text("view_main.p", "src/view_main.p", &real_walk()),
            "src/view_main.p src/view_main.p 1 COMPILE view_main.p\nsrc/view_main.p src/view_main.p 1 CPINTERNAL UTF-8\nsrc/view_main.p src/view_main.p 1 CPSTREAM UTF-8\nsrc/view_main.p src/view_main.p 1 STRING \"x\" 1 NONE UNTRANSLATABLE \nsrc/view_main.p src/view_main.p 2 INCLUDE view_inc.i\nsrc/view_main.p src/view_inc.i 1 STRING \"y\" 1 NONE UNTRANSLATABLE \n"
        );
    }

    #[test]
    fn the_xml_xref_has_the_real_shape() {
        let text = xref_xml("view_main.p", "src/view_main.p", &real_walk());
        assert!(text.starts_with("<?xml version=\"1.0\"?>\n<Cross-reference xmlns=\"uri:schemas-progress-com:XREFD:0005\" xmlns:xsi="));
        assert!(text.contains("  <Source xmlns=\"uri:schemas-progress-com:XREFD:0005\" File-name=\"src/view_main.p\">\n    <Source-guid>qCgY0ArnxZD8FFgoQMeA8A</Source-guid>\n    <File-num>1</File-num>\n    <Reference Reference-type=\"COMPILE\" Object-identifier=\"view_main.p\">\n      <Source-guid>qCgY0ArnxZD8FFgoQMeA8A</Source-guid>\n      <File-num>1</File-num>\n      <Ref-seq>1</Ref-seq>\n      <Line-num>1</Line-num>\n      <Object-context/>\n"));
        // The include's own Source element comes last, with the sequence
        // number that source order gives its reference.
        assert!(text.contains("File-name=\"src/view_inc.i\">\n    <Source-guid>qCgY0ArnxZD8FFgoQMeA8A</Source-guid>\n    <File-num>2</File-num>\n    <Reference Reference-type=\"STRING\" Object-identifier=\"y\">\n      <Source-guid>qCgY0ArnxZD8FFgoQMeA8A</Source-guid>\n      <File-num>2</File-num>\n      <Ref-seq>6</Ref-seq>\n      <Line-num>1</Line-num>\n"));
        assert!(text.contains("      <String-ref>\n        <Source-guid>qCgY0ArnxZD8FFgoQMeA8A</Source-guid>\n        <Ref-seq>6</Ref-seq>\n        <Max-length>1</Max-length>\n        <Justification>NONE</Justification>\n        <Translatable>false</Translatable>\n      </String-ref>\n"));
        assert!(text.ends_with("  </Source>\n</Cross-reference>\n"));
    }
}
