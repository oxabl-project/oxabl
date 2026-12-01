//! The frames of the debug protocol as the fake writes them. Written from
//! `docs/design/debugger.md`: it shares no code with `oxabl_debug`.

use super::machine::{Frame, Machine};
use super::source::UnitKind;

/// One breakpoint the fake holds. `line` is where the fake set it.
#[derive(Debug, Clone)]
pub struct Breakpoint {
    pub id: u32,
    pub path: String,
    pub line: u32,
}

/// `a` and `b` are the same file when they are equal or one ends with the other after a `/`.
pub fn same_file(a: &str, b: &str) -> bool {
    let a = a.strip_prefix("./").unwrap_or(a);
    let b = b.strip_prefix("./").unwrap_or(b);
    a == b || a.ends_with(&format!("/{b}")) || b.ends_with(&format!("/{a}"))
}

/// A number that is stable for a path, like the id of a listing.
fn listing_id(path: &str) -> u32 {
    let mut hash: u32 = 2_166_136_261;
    for byte in path.bytes() {
        hash ^= u32::from(byte);
        hash = hash.wrapping_mul(16_777_619);
    }
    hash % 100_000
}

fn base_name(path: &str) -> &str {
    path.rsplit('/').next().unwrap_or(path)
}

/// `MSG_LISTING` for the file of the top frame, with the breakpoints of that file.
pub fn listing(machine: &Machine, breakpoints: &[Breakpoint]) -> String {
    listing_of(machine, machine.top(), breakpoints)
}

/// The listing that `up` and `down` answer with: the file of the selected frame and its line.
/// `None` is the wrapper, which is a file that the model has no source of.
pub fn listing_of_selected(
    machine: &Machine,
    ctx: Option<usize>,
    wrapper: &str,
    breakpoints: &[Breakpoint],
) -> String {
    match ctx.and_then(|ctx| machine.stack.get(ctx)) {
        Some(frame) => listing_of(machine, frame, breakpoints),
        None => format!(
            "MSG_LISTING;{wrapper};{} (LOCAL);{wrapper};{};0;5\0",
            base_name(wrapper),
            listing_id(wrapper)
        ),
    }
}

fn listing_of(machine: &Machine, frame: &Frame, breakpoints: &[Breakpoint]) -> String {
    let path = &machine.source(frame.source).path;
    let mine: Vec<&Breakpoint> = breakpoints
        .iter()
        .filter(|breakpoint| same_file(&breakpoint.path, path))
        .collect();
    let mut text = format!(
        "MSG_LISTING;{path};{} (LOCAL);{path};{};{};{}",
        base_name(path),
        listing_id(path),
        mine.len(),
        frame.line
    );
    for breakpoint in mine {
        text.push_str(&format!(";{};{}", breakpoint.line, breakpoint.id));
    }
    text.push('\0');
    text
}

/// The name that the AVM gives a location in a status: `<procedure> <program>` in a procedure or
/// method and the file name in a main block.
fn location(machine: &Machine) -> String {
    let frame = machine.top();
    let source = machine.source(frame.source);
    let unit = &source.units[frame.unit];
    match unit.kind {
        UnitKind::Main => base_name(&source.path).to_string(),
        _ => format!("{} {}", unit.name, base_name(&source.path)),
    }
}

pub fn stopped_status(machine: &Machine) -> String {
    format!(
        "MSG_STATUS;\nStopped at {} in {}. (3061)\n\0",
        machine.top().line,
        location(machine)
    )
}

pub fn interrupted_status(machine: &Machine) -> String {
    format!(
        "MSG_STATUS;\nInterrupted at {} in {}. (20599)\n\0",
        machine.top().line,
        base_name(&machine.source(machine.top().source).path)
    )
}

/// `STACK-IDE`: the wrapper frame, then the frames of the program, oldest first. The row of the
/// selected frame, counted from the newest, has the flag `Y`.
pub fn stack(machine: &Machine, wrapper: &str, selected: usize) -> String {
    let depth = machine.stack.len();
    let wrapper_flag = if selected >= depth { "Y" } else { "N" };
    let mut text = format!(
        "STACK-IDE;\n{wrapper_flag};5;*LOCAL*;N;{wrapper};{wrapper};*NO_LABEL*;{wrapper};5;\n"
    );
    for (index, frame) in machine.stack.iter().enumerate() {
        let source = machine.source(frame.source);
        let unit = &source.units[frame.unit];
        let (internal, name) = match unit.kind {
            UnitKind::Main => ("N", "*NO_LABEL*"),
            _ => ("Y", unit.name.as_str()),
        };
        let program = source.class_name.as_deref().unwrap_or(&source.path);
        let line_file = source
            .include_of(frame.line)
            .unwrap_or_else(|| source.path.clone());
        text.push_str(&format!(
            "{};{};*LOCAL*;{internal};{};{program};{name};{line_file};{};\n",
            if depth - 1 - index == selected {
                "Y"
            } else {
                "N"
            },
            frame.line,
            source.path,
            frame.line
        ));
    }
    text.push_str("\n\0");
    text
}

pub fn error(text: &str, number: u32) -> String {
    format!("MSG_ERROR;\n{text} ({number})\n\0")
}

/// The breakpoint entries of a `break` command: `B;<id>;E;<path>;<line>; ;` for each one. An
/// entry with no trailing blank and `;` sets nothing, as in the AVM.
pub fn parse_break(command: &str) -> Vec<(String, u32)> {
    let fields: Vec<&str> = command.split(';').collect();
    let mut entries = Vec::new();
    let mut at = 0;
    while at + 5 < fields.len() {
        let [mark, _, kind, path, line, blank] = [
            fields[at],
            fields[at + 1],
            fields[at + 2],
            fields[at + 3],
            fields[at + 4],
            fields[at + 5],
        ];
        let complete = mark.trim().ends_with('B') && kind == "E" && blank == " ";
        if let (true, Ok(line)) = (complete, line.parse::<u32>()) {
            entries.push((path.to_string(), line));
        }
        at += 6;
    }
    entries
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_break_entry_needs_its_trailing_blank() {
        let whole = parse_break("break B;1;E;/w/a.p;36; ;B;2;E;/w/a.p;44; ;");
        assert_eq!(
            whole,
            vec![("/w/a.p".to_string(), 36), ("/w/a.p".to_string(), 44)]
        );
        assert!(parse_break("break B;1;E;/w/a.p;36;").is_empty());
        assert!(parse_break("break;").is_empty());
    }

    #[test]
    fn files_match_by_their_tail() {
        assert!(same_file("/w/a.p", "a.p"));
        assert!(same_file("./a.p", "/w/a.p"));
        assert!(!same_file("/w/ba.p", "a.p"));
    }
}
