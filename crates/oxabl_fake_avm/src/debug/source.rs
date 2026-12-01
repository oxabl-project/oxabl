//! A source file as the fake debugger sees it: which lines run, and where each procedure, method
//! and constructor starts and ends. The rules are a small model of ABL, enough for the stepping
//! tests, and are not the compiler's.

use std::path::Path;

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
    /// Reads and models the file, or `None` when it cannot be read.
    pub fn load(path: &str) -> Option<Source> {
        let text = std::fs::read_to_string(path).ok()?;
        Some(Source::parse(path, &text))
    }

    pub fn parse(path: &str, text: &str) -> Source {
        let mut source = Source {
            path: path.to_string(),
            lines: text.lines().map(str::to_string).collect(),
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
        };
        let mut scan = Scan::default();
        for number in 1..=source.lines.len() {
            let line = source.lines[number - 1].clone();
            source.scan_line(&mut scan, number, &line);
        }
        source.decls = collect_decls(&source.lines, &source.unit_of);
        source
    }

    /// The file that a stop on line `number` reports as the file of its line: the include named
    /// by `FAKE-INCLUDE <name>` in a comment of that line, as a path beside this file. The fake
    /// expands no include, so a program says where a line would be.
    pub fn include_of(&self, number: u32) -> Option<String> {
        let text = self
            .lines
            .get(usize::try_from(number).ok()?.checked_sub(1)?)?;
        let (_, rest) = text.split_once("FAKE-INCLUDE")?;
        let name = rest.split_whitespace().next()?;
        let dir = Path::new(&self.path).parent()?;
        Some(dir.join(name).to_string_lossy().into_owned())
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

    /// The first line at or after `line` that runs a statement: where the AVM moves a breakpoint
    /// that is on a line with none.
    #[must_use]
    pub fn first_exec_from(&self, line: u32) -> Option<u32> {
        (line.max(1)..=self.line_count()).find(|&at| self.is_exec(at))
    }

    /// The unit of that name and one of the kinds, case-blind.
    #[must_use]
    pub fn find_unit(&self, name: &str, kinds: &[UnitKind]) -> Option<usize> {
        self.units
            .iter()
            .position(|unit| kinds.contains(&unit.kind) && unit.name.eq_ignore_ascii_case(name))
    }

    #[must_use]
    pub fn directory(&self) -> &Path {
        Path::new(&self.path).parent().unwrap_or(Path::new("."))
    }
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
        assert_eq!(source.first_exec_from(1), Some(5));
        assert_eq!(source.first_exec_from(7), Some(8));
        assert_eq!(source.first_exec_from(10), None);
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
}
