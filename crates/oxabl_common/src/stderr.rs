use std::fmt;
use std::io::Write as _;

/// Write one line to stderr, and say whether it was written.
///
/// The stderr of a daemon can be a pipe whose reader has gone or a file on a full disk,
/// where `eprintln!` panics. A line that cannot be written has no other place to go.
pub fn stderr_line(line: fmt::Arguments<'_>) -> bool {
    writeln!(std::io::stderr(), "{line}").is_ok()
}
