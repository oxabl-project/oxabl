//! A source file as the fake debugger sees it: which lines run, and where each procedure, method
//! and constructor starts and ends. The rules are a small model of ABL, enough for the stepping
//! tests, and are not the compiler's.

use std::collections::HashMap;
use std::path::{Path, PathBuf};

use super::declare::Decls;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnitKind {
    /// The lines outside every procedure, method and constructor.
    Main,
    Procedure,
    Method,
    Constructor,
}

/// A block of lines that a call runs. `last` is the `END` line.
#[derive(Debug, Clone)]
pub struct Unit {
    pub name: String,
    pub kind: UnitKind,
    pub last: u32,
}

#[derive(Debug)]
pub struct Source {
    pub path: String,
    lines: Vec<String>,
    // `exec[n - 1]` is true when line `n` runs a statement.
    exec: Vec<bool>,
    // Index 0 is the main block, whose `last` is 0.
    pub units: Vec<Unit>,
    // The unit of each line, as an index into `units`.
    unit_of: Vec<usize>,
    pub class_name: Option<String>,
    pub base_class: Option<String>,
    pub decls: Decls,
    // The file and the line in it of each expanded line. A line of an include is in the include.
    origin: Vec<(String, u32)>,
    // The include file of each expansion, in the order of the expanded text.
    expansions: Vec<String>,
    // For each expansion: the include file, the number of lines of the include file, and the
    // expanded line of the blank line after it.
    spans: Vec<Span>,
    /// Set when the program asks to run as r-code (`FAKE-RCODE <debug list> <r-code>`).
    pub rcode: Option<RCode>,
}

/// A program that the fake runs as r-code: the AVM names the debug-list file as the file of
/// every line that is not in an include, and names the r-code as the program.
#[derive(Debug, Clone)]
pub struct RCode {
    /// The debug-list file. `None` for r-code compiled with no debug list: the AVM then names the
    /// source file, and sets no breakpoint on a line of the unit.
    pub listing: Option<String>,
    pub program: String,
}

/// The first word of a statement, in upper case.
fn first_word(text: &str) -> String {
    text.split(|c: char| c.is_whitespace() || c == '(' || c == ':')
        .next()
        .unwrap_or("")
        .to_ascii_uppercase()
}

// The name that follows the keyword of a header, as in `PROCEDURE sub1:` or `METHOD PUBLIC
// CHARACTER Greet(INPUT pWho AS CHARACTER):`. A method name is the word before the `(`.
fn header_name(text: &str, kind: UnitKind) -> String {
    match kind {
        UnitKind::Procedure => text
            .split_whitespace()
            .nth(1)
            .unwrap_or("")
            .trim_end_matches(':')
            .to_string(),
        _ => {
            let before = text.split('(').next().unwrap_or("");
            before.split_whitespace().last().unwrap_or("").to_string()
        }
    }
}

fn header_kind(word: &str) -> Option<UnitKind> {
    match word {
        "PROCEDURE" => Some(UnitKind::Procedure),
        "METHOD" => Some(UnitKind::Method),
        "CONSTRUCTOR" => Some(UnitKind::Constructor),
        _ => None,
    }
}

fn is_declaration(word: &str) -> bool {
    matches!(
        word,
        "DEFINE" | "DEF" | "VAR" | "USING" | "CLASS" | "BLOCK-LEVEL" | "FUNCTION"
    )
}

// The first `.` outside quotes that ends a statement: it is followed by a blank or the end.
fn statement_end(text: &str) -> Option<usize> {
    let mut quote: Option<char> = None;
    let mut chars = text.char_indices().peekable();
    while let Some((at, character)) = chars.next() {
        match (quote, character) {
            (Some(open), c) if c == open => quote = None,
            (None, '"' | '\'') => quote = Some(character),
            (None, '.') if chars.peek().is_none_or(|(_, next)| next.is_whitespace()) => {
                return Some(at + 1);
            }
            _ => {}
        }
    }
    None
}

// The `DEFINE` statements of a file, each with the unit that holds its first line. A statement
// that goes on over several lines is joined.
fn collect_decls(lines: &[String], unit_of: &[usize]) -> Decls {
    let mut decls = Decls::default();
    let mut at = 0;
    while at < lines.len() {
        let text = lines[at].trim();
        let unit = unit_of.get(at).copied().unwrap_or(0);
        if matches!(first_word(text).as_str(), "METHOD" | "CONSTRUCTOR") {
            decls.add_header(text, unit);
        }
        if !matches!(first_word(text).as_str(), "DEFINE" | "DEF") {
            at += 1;
            continue;
        }
        let mut statement = String::new();
        let mut last = at;
        for (next, line) in lines.iter().enumerate().skip(at) {
            last = next;
            statement.push(' ');
            statement.push_str(line.trim());
            if let Some(end) = statement_end(&statement) {
                statement.truncate(end);
                break;
            }
        }
        decls.add(&statement, unit);
        at = last + 1;
    }
    decls
}

/// What the scan of a file keeps between lines.
#[derive(Default)]
struct Scan {
    in_comment: bool,
    // The statement that began on an earlier line has not ended.
    in_statement: bool,
    open_unit: Option<usize>,
}

impl Source {
    /// Reads and models the file, or `None` when it cannot be read. `dirs` are searched for the
    /// includes, after the directory of the file that holds the reference.
    pub fn load(path: &str, dirs: &[PathBuf]) -> Option<Source> {
        let text = std::fs::read_to_string(path).ok()?;
        Some(Source::parse_with(path, &text, dirs))
    }

    #[cfg(test)]
    pub fn parse(path: &str, text: &str) -> Source {
        Source::parse_with(path, text, &[])
    }

    pub fn parse_with(path: &str, text: &str, dirs: &[PathBuf]) -> Source {
        let mut expander = Expander {
            dirs,
            out: Expanded::default(),
        };
        expander.expand(path, text, &Args::default(), 0);
        let expanded = expander.out;
        let mut source = Source {
            path: path.to_string(),
            lines: expanded.lines,
            exec: Vec::new(),
            units: vec![Unit {
                name: String::new(),
                kind: UnitKind::Main,
                last: 0,
            }],
            unit_of: Vec::new(),
            class_name: None,
            base_class: None,
            decls: Decls::default(),
            origin: expanded.origin,
            expansions: expanded.expansions,
            spans: expanded.spans,
            rcode: rcode_marker(path, text),
        };
        let mut scan = Scan::default();
        for number in 1..=source.lines.len() {
            let line = source.lines[number - 1].clone();
            source.scan_line(&mut scan, number, &line);
        }
        source.decls = collect_decls(&source.lines, &source.unit_of);
        source
    }

    /// The file of an expanded line and the line in that file.
    #[must_use]
    pub fn origin(&self, line: u32) -> (&str, u32) {
        let at = usize::try_from(line).unwrap_or(0);
        match at.checked_sub(1).and_then(|at| self.origin.get(at)) {
            Some((file, number)) => (file, *number),
            None => (&self.path, line),
        }
    }

    /// The files that hold a line of this source: the file itself and its includes.
    #[must_use]
    pub fn files(&self) -> Vec<&str> {
        let mut files: Vec<&str> = vec![&self.path];
        for (file, _) in &self.origin {
            if !files.contains(&file.as_str()) {
                files.push(file);
            }
        }
        files
    }

    /// How many times the file is expanded in this source. The main file counts once.
    #[must_use]
    pub fn expansions_of(&self, file: &str) -> usize {
        match file == self.path {
            true => 1,
            false => self.expansions.iter().filter(|name| *name == file).count(),
        }
    }

    /// The places where the AVM puts a breakpoint at or after `from` in an include when it does not
    /// list it as a line of that include: one for each expansion. Each is the listed line and the
    /// expanded line of the stop (observed on a real AVM).
    ///
    /// - The next statement is in a nested include: the listed line counts the expanded lines from
    ///   the start of the include, so it can be a comment or a blank line of the include.
    /// - The include has no statement from there on: the listed line is past its end, the length of
    ///   the include plus 2 for the first expansion, whatever line was asked for. The later
    ///   expansions have larger values by a rule that is not known, so this gives two more for
    ///   each. It stops at the next statement of the unit.
    #[must_use]
    pub fn places_elsewhere(&self, file: &str, from: u32) -> Vec<(u32, Option<u32>)> {
        if file == self.path {
            return Vec::new();
        }
        self.spans
            .iter()
            .filter(|span| span.file == file)
            .zip(1..)
            .filter_map(|(span, ordinal)| {
                let asked = (span.start..span.close).find(|&at| {
                    let (name, number) = self.origin(at);
                    name == file && number >= from.max(1)
                });
                match asked.and_then(|asked| (asked..span.close).find(|&at| self.is_exec(at))) {
                    Some(at) if self.origin(at).0 == file => None,
                    Some(at) => Some((at - span.start + 1, Some(at))),
                    None => Some((span.length + 2 * ordinal, self.next_exec_after(span.close))),
                }
            })
            .collect()
    }

    /// The first line at or after `from`, in `file` (as that file counts), that runs a statement.
    #[must_use]
    pub fn first_exec_in(&self, file: &str, from: u32) -> Option<u32> {
        self.origin
            .iter()
            .enumerate()
            .filter(|(at, (name, number))| {
                name == file
                    && *number >= from.max(1)
                    && self.exec.get(*at).copied().unwrap_or(false)
            })
            .map(|(_, (_, number))| *number)
            .min()
    }

    fn scan_line(&mut self, scan: &mut Scan, number: usize, line: &str) {
        let text = line.trim();
        let unit = scan.open_unit.unwrap_or(0);
        self.unit_of.push(unit);
        if scan.in_comment {
            scan.in_comment = !text.contains("*/");
            self.exec.push(false);
            return;
        }
        if text.is_empty() || text.starts_with("//") {
            self.exec.push(false);
            return;
        }
        if text.starts_with("/*") {
            scan.in_comment = !text.contains("*/");
            self.exec.push(false);
            return;
        }
        if scan.in_statement {
            scan.in_statement = !(text.ends_with('.') || text.ends_with(':'));
            self.exec.push(false);
            return;
        }
        let runs = self.classify(scan, number, text);
        self.exec.push(runs);
        scan.in_statement = !(text.ends_with('.') || text.ends_with(':'));
    }

    // Decides whether a statement that starts on this line runs, and opens or closes a unit.
    fn classify(&mut self, scan: &mut Scan, number: usize, text: &str) -> bool {
        let word = first_word(text);
        let line = u32::try_from(number).unwrap_or(u32::MAX);
        if let Some(kind) = header_kind(&word) {
            self.units.push(Unit {
                name: header_name(text, kind),
                kind,
                last: line,
            });
            scan.open_unit = Some(self.units.len() - 1);
            let at = self.unit_of.len() - 1;
            self.unit_of[at] = self.units.len() - 1;
            return false;
        }
        if word == "END" {
            let second = text
                .split_whitespace()
                .nth(1)
                .unwrap_or("")
                .trim_end_matches('.')
                .to_ascii_uppercase();
            if header_kind(&second).is_some() {
                if let Some(open) = scan.open_unit.take() {
                    self.units[open].last = line;
                    let at = self.unit_of.len() - 1;
                    self.unit_of[at] = open;
                }
                return true;
            }
            return second != "CLASS";
        }
        if word == "CLASS" {
            self.read_class_header(text);
        }
        !is_declaration(&word)
    }

    fn read_class_header(&mut self, text: &str) {
        let words: Vec<&str> = text
            .trim_end_matches(':')
            .split_whitespace()
            .map(|word| word.trim_end_matches(':'))
            .collect();
        self.class_name = words.get(1).map(|word| (*word).to_string());
        if let Some(at) = words
            .iter()
            .position(|word| word.eq_ignore_ascii_case("INHERITS"))
        {
            self.base_class = words.get(at + 1).map(|word| (*word).to_string());
        }
    }

    #[must_use]
    pub fn line_count(&self) -> u32 {
        u32::try_from(self.lines.len()).unwrap_or(u32::MAX)
    }

    /// The text of a line, or `""` outside the file.
    #[must_use]
    pub fn text(&self, line: u32) -> &str {
        let at = usize::try_from(line).unwrap_or(0);
        match at {
            0 => "",
            _ => self.lines.get(at - 1).map_or("", |text| text.trim()),
        }
    }

    #[must_use]
    pub fn is_exec(&self, line: u32) -> bool {
        let at = usize::try_from(line).unwrap_or(0);
        at > 0 && self.exec.get(at - 1).copied().unwrap_or(false)
    }

    #[must_use]
    pub fn unit_at(&self, line: u32) -> usize {
        let at = usize::try_from(line).unwrap_or(0);
        match at {
            0 => 0,
            _ => self.unit_of.get(at - 1).copied().unwrap_or(0),
        }
    }

    /// The first line after `line` that runs a statement of the same unit.
    #[must_use]
    pub fn next_exec_after(&self, line: u32) -> Option<u32> {
        let unit = self.unit_at(line);
        (line + 1..=self.line_count()).find(|&at| self.is_exec(at) && self.unit_at(at) == unit)
    }

    /// The first line of a unit that runs a statement.
    #[must_use]
    pub fn first_exec_of(&self, unit: usize) -> Option<u32> {
        (1..=self.line_count()).find(|&at| self.is_exec(at) && self.unit_at(at) == unit)
    }

    /// The unit of that name and one of the kinds, case-blind.
    #[must_use]
    pub fn find_unit(&self, name: &str, kinds: &[UnitKind]) -> Option<usize> {
        self.units
            .iter()
            .position(|unit| kinds.contains(&unit.kind) && unit.name.eq_ignore_ascii_case(name))
    }

    /// The unit of that name and kind with `count` parameters, or the first of the name.
    #[must_use]
    pub fn find_overload(&self, name: &str, kind: UnitKind, count: usize) -> Option<usize> {
        (0..self.units.len())
            .find(|&at| {
                self.units[at].kind == kind
                    && self.units[at].name.eq_ignore_ascii_case(name)
                    && self.decls.params.iter().filter(|p| p.unit == at).count() == count
            })
            .or_else(|| self.find_unit(name, &[kind]))
    }

    #[must_use]
    pub fn directory(&self) -> &Path {
        Path::new(&self.path).parent().unwrap_or(Path::new("."))
    }
}

#[derive(Default)]
struct Expanded {
    lines: Vec<String>,
    origin: Vec<(String, u32)>,
    expansions: Vec<String>,
    spans: Vec<Span>,
}

/// One expansion of an include: the expanded lines of its content and the lines of its file.
#[derive(Debug)]
struct Span {
    file: String,
    start: u32,
    close: u32,
    length: u32,
}

/// The arguments of an include reference: `{1}` and `{&name}`.
#[derive(Default, Clone)]
struct Args {
    positional: Vec<String>,
    named: HashMap<String, String>,
}

const INCLUDE_DEPTH_MAX: u8 = 8;

// Splits the inside of a reference on blanks, keeping a quoted text whole.
fn words(text: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut word = String::new();
    let mut quote: Option<char> = None;
    for c in text.chars() {
        match (quote, c) {
            (Some(open), c) if c == open => quote = None,
            (None, '"' | '\'') => quote = Some(c),
            (None, c) if c.is_whitespace() => {
                if !word.is_empty() {
                    out.push(std::mem::take(&mut word));
                }
            }
            (_, c) => word.push(c),
        }
    }
    if !word.is_empty() {
        out.push(word);
    }
    out
}

// `{name args}` alone on a line (a comment may follow): the name and the arguments.
fn include_reference(line: &str) -> Option<(String, Args)> {
    let text = line.trim();
    let inner = text.strip_prefix('{')?;
    let end = inner.find('}')?;
    let after = inner[end + 1..].trim();
    if !(after.is_empty() || after.starts_with("/*") || after.starts_with("//")) {
        return None;
    }
    let mut words = words(&inner[..end]).into_iter();
    let name = words.next()?;
    if name.starts_with('&') || name.chars().all(|c| c.is_ascii_digit()) {
        return None;
    }
    let mut args = Args::default();
    for word in words {
        match word.strip_prefix('&').and_then(|w| w.split_once('=')) {
            Some((key, value)) => {
                args.named
                    .insert(key.to_ascii_lowercase(), value.to_string());
            }
            None => args.positional.push(word),
        }
    }
    Some((name, args))
}

// Replaces `{&name}` and `{n}` by the argument, and leaves any other brace as it is.
fn substitute(line: &str, args: &Args) -> String {
    let mut out = String::with_capacity(line.len());
    let mut rest = line;
    while let Some(open) = rest.find('{') {
        out.push_str(&rest[..open]);
        let Some(close) = rest[open..].find('}') else {
            rest = &rest[open..];
            break;
        };
        let inner = &rest[open + 1..open + close];
        let value = match inner.strip_prefix('&') {
            Some(name) => args.named.get(&name.to_ascii_lowercase()),
            None => inner
                .parse::<usize>()
                .ok()
                .and_then(|n| n.checked_sub(1))
                .and_then(|n| args.positional.get(n)),
        };
        match value {
            Some(value) => out.push_str(value),
            None => out.push_str(&rest[open..=open + close]),
        }
        rest = &rest[open + close + 1..];
    }
    out.push_str(rest);
    out
}

// The text of `path` with each include reference replaced by the lines of the include, between
// two blank lines, as the listing of the AVM has it: the lines after a reference move by the
// lines of the include plus one.
struct Expander<'a> {
    dirs: &'a [PathBuf],
    out: Expanded,
}

impl Expander<'_> {
    fn expand(&mut self, path: &str, text: &str, args: &Args, depth: u8) {
        let directory = Path::new(path).parent().map(Path::to_path_buf);
        for (index, raw) in text.lines().enumerate() {
            let number = u32::try_from(index + 1).unwrap_or(u32::MAX);
            let line = substitute(raw, args);
            let found = include_reference(&line).and_then(|(name, inner_args)| {
                if depth >= INCLUDE_DEPTH_MAX {
                    return None;
                }
                let places = directory.iter().chain(self.dirs.iter());
                places.map(|place| place.join(&name)).find_map(|candidate| {
                    let included = std::fs::read_to_string(&candidate).ok()?;
                    let name = candidate.to_string_lossy().into_owned();
                    Some((name, included, inner_args.clone()))
                })
            });
            let Some((included_path, included, inner_args)) = found else {
                self.out.lines.push(line);
                self.out.origin.push((path.to_string(), number));
                continue;
            };
            self.out.lines.push(String::new());
            self.out.origin.push((path.to_string(), number));
            self.out.expansions.push(included_path.clone());
            let start = u32::try_from(self.out.lines.len() + 1).unwrap_or(u32::MAX);
            self.expand(&included_path, &included, &inner_args, depth + 1);
            let close = u32::try_from(self.out.lines.len() + 1).unwrap_or(u32::MAX);
            let length = u32::try_from(included.lines().count()).unwrap_or(u32::MAX);
            self.out.spans.push(Span {
                file: included_path.clone(),
                start,
                close,
                length,
            });
            self.out.lines.push(String::new());
            self.out.origin.push((path.to_string(), number));
        }
    }
}

// `FAKE-RCODE <debug list> <r-code>` (a `-` for no debug list), each beside the program unless it is absolute.
fn rcode_marker(path: &str, text: &str) -> Option<RCode> {
    let (_, rest) = text.split_once("FAKE-RCODE")?;
    let mut names = rest.split_whitespace();
    let (listing, program) = (names.next()?, names.next()?);
    let beside = |name: &str| -> String {
        match Path::new(name).is_absolute() {
            true => name.to_string(),
            false => {
                let directory = Path::new(path).parent().unwrap_or(Path::new("."));
                let shown = directory.to_string_lossy();
                // A Unix-style program path keeps `/`, though a Windows host
                // joins with `\`.
                match shown.is_empty() || shown.contains('\\') {
                    true => directory.join(name).to_string_lossy().into_owned(),
                    false => format!("{}/{name}", shown.trim_end_matches('/')),
                }
            }
        }
    };
    Some(RCode {
        listing: (listing != "-").then(|| beside(listing)),
        program: beside(program.trim_end_matches("*/")),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    const PROGRAM: &str = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
        \n\
        PROCEDURE sub1:\n\
        \x20   DEFINE INPUT PARAMETER p AS INTEGER NO-UNDO.\n\
        \x20   i = p.\n\
        END PROCEDURE.\n\
        /* c */\n\
        i = 1.\n\
        RUN sub1 (INPUT 2).\n";

    #[test]
    fn declarations_and_headers_do_not_run() {
        let source = Source::parse("/w/a.p", PROGRAM);
        let runs: Vec<u32> = (1..=source.line_count())
            .filter(|&n| source.is_exec(n))
            .collect();
        assert_eq!(runs, vec![5, 6, 8, 9]);
    }

    #[test]
    fn a_procedure_is_a_unit_with_its_own_lines() {
        let source = Source::parse("/w/a.p", PROGRAM);
        let unit = source.find_unit("SUB1", &[UnitKind::Procedure]).unwrap();
        assert_eq!(source.first_exec_of(unit), Some(5));
        assert_eq!(source.units[unit].last, 6);
        assert_eq!(source.next_exec_after(5), Some(6));
        assert_eq!(source.next_exec_after(6), None);
        assert_eq!(source.next_exec_after(8), Some(9));
    }

    #[test]
    fn a_breakpoint_line_without_a_statement_moves_forward() {
        let source = Source::parse("/w/a.p", PROGRAM);
        assert_eq!(source.first_exec_in("/w/a.p", 1), Some(5));
        assert_eq!(source.first_exec_in("/w/a.p", 7), Some(8));
        assert_eq!(source.first_exec_in("/w/a.p", 10), None);
    }

    #[test]
    fn a_class_header_gives_the_class_and_its_base() {
        let source = Source::parse(
            "/w/Child.cls",
            "CLASS Child INHERITS Base:\n\
             \x20   CONSTRUCTOR PUBLIC Child(INPUT n AS CHARACTER):\n\
             \x20       SUPER(n).\n\
             \x20   END CONSTRUCTOR.\n\
             END CLASS.\n",
        );
        assert_eq!(source.class_name.as_deref(), Some("Child"));
        assert_eq!(source.base_class.as_deref(), Some("Base"));
        assert!(
            source
                .find_unit("Child", &[UnitKind::Constructor])
                .is_some()
        );
        assert!(!source.is_exec(5));
    }

    fn directory(label: &str) -> PathBuf {
        let dir =
            std::env::temp_dir().join(format!("fake-avm-source-{label}-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    #[test]
    fn a_line_after_the_last_statement_of_an_include_is_listed_past_the_end_of_the_include() {
        // The real AVM lists it on the length of the include plus 2, wherever the unit expands it.
        let dir = directory("tail");
        std::fs::write(dir.join("t.i"), "i = 1.\n/* c2 */\n/* c3 */\n/* c4 */\n").unwrap();
        let inc = dir.join("t.i").to_string_lossy().into_owned();
        for (label, text, stops) in [
            ("near", "{t.i}\nj = 2.\n", vec![Some(7)]),
            (
                "far",
                "a = 1.\nb = 2.\nc = 3.\n{t.i}\nj = 2.\n",
                vec![Some(10)],
            ),
        ] {
            let path = dir
                .join(format!("{label}.p"))
                .to_string_lossy()
                .into_owned();
            let source = Source::parse_with(&path, text, &[]);
            let places: Vec<(u32, Option<u32>)> = source.places_elsewhere(&inc, 2);
            assert_eq!(
                places.iter().map(|place| place.0).collect::<Vec<_>>(),
                [6],
                "{label}"
            );
            assert_eq!(
                places.iter().map(|place| place.1).collect::<Vec<_>>(),
                stops
            );
        }
        // Expanded twice: a second place, 2 more.
        let path = dir.join("twice.p").to_string_lossy().into_owned();
        let source = Source::parse_with(&path, "{t.i}\nj = 1.\n{t.i}\nj = 2.\n", &[]);
        let listed: Vec<u32> = source
            .places_elsewhere(&inc, 2)
            .iter()
            .map(|place| place.0)
            .collect();
        assert_eq!(listed, [6, 8]);
        // A line that has a statement from there on is not a tail line.
        assert!(source.places_elsewhere(&inc, 1).is_empty());
    }

    #[test]
    fn an_include_sits_between_two_blank_lines_and_keeps_its_own_file_and_lines() {
        let dir = directory("include");
        std::fs::write(dir.join("inc.i"), "/* c */\ni = i + {1}.\nj = {&k}.\n").unwrap();
        let path = dir.join("a.p").to_string_lossy().into_owned();
        let text = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n{inc.i 5 }\n{inc.i &k=7}\nj = 2.\n";
        let source = Source::parse_with(&path, text, &[]);
        let inc = dir.join("inc.i").to_string_lossy().into_owned();
        // 1 + (1 + 3 + 1) + (1 + 3 + 1) + 1 lines.
        assert_eq!(source.line_count(), 12);
        assert_eq!(source.origin(4), (inc.as_str(), 2));
        assert_eq!(source.text(4), "i = i + 5.");
        assert_eq!(source.text(10), "j = 7.");
        assert_eq!(source.origin(12), (path.as_str(), 4));
        assert_eq!(source.origin(2), (path.as_str(), 2));
        assert_eq!(source.expansions_of(&inc), 2);
        assert_eq!(source.expansions_of(&path), 1);
        // The comment line of the include is no statement; the next line of it is.
        assert_eq!(source.first_exec_in(&inc, 1), Some(2));
        assert_eq!(source.first_exec_in(&path, 2), Some(4));
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_missing_include_and_a_cycle_stay_as_lines() {
        let dir = directory("cycle");
        std::fs::write(dir.join("loop.i"), "{loop.i}\n").unwrap();
        let path = dir.join("a.p").to_string_lossy().into_owned();
        let source = Source::parse_with(&path, "{nothing.i}\n{loop.i}\n", &[]);
        assert_eq!(source.text(1), "{nothing.i}");
        // The cycle ends at the depth limit.
        assert!(source.line_count() < 40);
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn the_rcode_marker_names_a_debug_list_and_a_program_beside_the_source() {
        let source = Source::parse("/w/a.p", "/* FAKE-RCODE rc/a.dbg rc/a.r */\ni = 1.\n");
        let rcode = source.rcode.unwrap();
        assert_eq!(rcode.listing.as_deref(), Some("/w/rc/a.dbg"));
        assert_eq!(rcode.program, "/w/rc/a.r");
        let source = Source::parse("/w/a.p", "/* FAKE-RCODE - rc/a.r */\ni = 1.\n");
        let rcode = source.rcode.unwrap();
        assert_eq!(rcode.listing, None);
    }
}
