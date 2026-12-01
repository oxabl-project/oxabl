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
    /// A line of an include after its last statement: the AVM lists it in the coordinates of the
    /// unit, once for each expansion, and stops at the next statement of the unit.
    pub tail: bool,
}

/// `a` and `b` are the same file for a breakpoint when their names are the same with no regard
/// to case, whatever their directories: the real AVM matched `/other/dir/u3.p` and `U3.P` to
/// `u3.p`, and a breakpoint in `a/util.i` to `b/util.i`.
pub fn same_file(a: &str, b: &str) -> bool {
    base_name(a).eq_ignore_ascii_case(base_name(b))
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
    path.rsplit(['/', '\\']).next().unwrap_or(path)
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
    let source = machine.source(frame.source);
    let (file, line) = source.origin(frame.line);
    // A stop in r-code names the debug list as the file of its own lines, and lists no
    // breakpoint for it.
    let (shown, title, listed) = match (&source.rcode, file == source.path) {
        (Some(rcode), true) => match &rcode.listing {
            Some(listing) => (listing.as_str(), base_name(&rcode.program), false),
            // No debug list: the AVM names the source, and lists no breakpoint of the unit.
            None => (file, base_name(&rcode.program), false),
        },
        (Some(rcode), false) => (file, base_name(&rcode.program), true),
        // The title of a class, and of an include in it, is its type name (real AVM).
        _ => (
            file,
            source
                .class_name
                .as_deref()
                .unwrap_or_else(|| base_name(&source.path)),
            true,
        ),
    };
    // One entry for each place the file is expanded in, as the AVM lists an include.
    let times = source.expansions_of(file);
    let mine: Vec<&Breakpoint> = breakpoints
        .iter()
        .filter(|breakpoint| listed && same_file(&breakpoint.path, file))
        .collect();
    let mut entries: Vec<(u32, u32)> = Vec::new();
    for breakpoint in mine {
        if breakpoint.tail {
            for (listed, _) in source.tail_places(&breakpoint.path, breakpoint.line) {
                entries.push((listed, breakpoint.id));
            }
        } else {
            for _ in 0..times {
                entries.push((breakpoint.line, breakpoint.id));
            }
        }
    }
    let mut text = format!(
        "MSG_LISTING;{shown};{title} (LOCAL);{shown};{};{};{line}",
        listing_id(file),
        entries.len(),
    );
    for (listed, id) in entries {
        text.push_str(&format!(";{listed};{id}"));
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
    let name = match &source.rcode {
        Some(rcode) => base_name(&rcode.program),
        None => base_name(&source.path),
    };
    match unit.kind {
        UnitKind::Main => name.to_string(),
        _ => format!("{} {name}", unit.name),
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
        let (unit_file, program) = match &source.rcode {
            Some(rcode) => (
                rcode.listing.as_deref().unwrap_or(source.path.as_str()),
                rcode.program.as_str(),
            ),
            None => (
                source.path.as_str(),
                source.class_name.as_deref().unwrap_or(&source.path),
            ),
        };
        let (file, line) = source.origin(frame.line);
        let line_file = match &source.rcode {
            Some(rcode) if file == source.path => rcode.listing.as_deref().unwrap_or(file),
            _ => file,
        };
        text.push_str(&format!(
            "{};{};*LOCAL*;{internal};{unit_file};{program};{name};{line_file};{line};\n",
            if depth - 1 - index == selected {
                "Y"
            } else {
                "N"
            },
            frame.line,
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
    fn files_match_by_their_name_with_no_case() {
        assert!(same_file("/w/a.p", "a.p"));
        assert!(same_file("./a.p", "/w/a.p"));
        assert!(same_file("/other/dir/U3.P", "/w/u3.p"));
        assert!(same_file("C:\\w\\sub\\x.i", "/w/x.i"));
        assert!(!same_file("/w/ba.p", "a.p"));
    }
}
