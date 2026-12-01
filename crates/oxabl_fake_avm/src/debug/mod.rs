//! A fake AVM that speaks the classic debug protocol, for black-box tests of the debug adapter.
//!
//! It stands in for `_progres -b -debugReady <port> -param <program> -p <wrapper>`: the wrapper
//! is only named (the fake shows it as the frame below the program), and the program is a source
//! file that the fake runs in a small model of ABL (`statement.rs`): `RUN` of an internal
//! procedure, an external file or a persistent procedure, `NEW`, a method call, `SUPER`, a trigger
//! with `ON ... RUN` and `APPLY`, `MESSAGE` and `PAUSE`, `CREATE QUERY` and `BUFFER t:HANDLE`
//! (`handle.rs`). It answers `assign` and `display` (`assign.rs`). Every other line is a statement
//! that does nothing; `DEFINE` lines, headers, comments and blank lines are not executable.
//!
//! It is as strict about the start-up as the AVM: it announces its first stop only after the key
//! on its standard input and two commands, clears the breakpoints at that stop, and answers a
//! `cont` that comes before it with error 11823. It moves a breakpoint on a line with no
//! statement to the next statement, and drops one in a file that does not exist; the real AVM
//! moves lines by a rule that D0 did not find. A program with the text `FAKE-COMPILE-ERROR` does
//! not compile: the fake prints an error and the first stop is in the wrapper. `PROPATH` (entries split at `,`, `;` and `:`, but not at the colon of a drive letter) is where
//! it looks for the program, when it is a name and not a file, and for the files that it runs.
//!
//! The fake expands includes (`{name}`, `{name 5}`, `{name &key=value}`, alone on a line, nested)
//! as the listing of the AVM has them: the lines of the include sit between two blank lines, so
//! the expanded line of a statement is not its source line. The stop and the stack name the file
//! and the line in it. A breakpoint matches by the file name with no regard to case, as the AVM
//! was seen to do, and an include that is expanded twice lists its breakpoint twice. A program
//! with the text `FAKE-RCODE <debug list> <r-code>` runs as r-code: the debug-list file is the
//! file of its own lines and lists no breakpoint. `OXABL_FAKE_AVM_PRESENT=<real>=<shown>` shows
//! the files under `<real>` as the same files under `<shown>` (`present.rs`).

mod assign;
mod data;
mod declare;
mod handle;
mod inspect;
mod machine;
mod present;
mod server;
mod source;
mod statement;
mod val;
mod wire;

use std::path::PathBuf;

/// The form `-debugReady <port>` among the arguments; `None` for any other form.
pub fn run(args: &[String]) -> Option<Result<(), String>> {
    let port = value_of(args, "-debugReady")?;
    Some(start(args, port))
}

fn start(args: &[String], port: &str) -> Result<(), String> {
    let port: u16 = port
        .parse()
        .map_err(|_| format!("-debugReady needs a port, not {port}"))?;
    let target = value_of(args, "-param").ok_or("-param <program> is missing")?;
    let wrapper = value_of(args, "-p").ok_or("-p <wrapper> is missing")?;
    let propath: Vec<PathBuf> =
        crate::propath::entries(&std::env::var("PROPATH").unwrap_or_default())
            .into_iter()
            .map(PathBuf::from)
            .collect();
    // The paths that the AVM is given are in the form that it shows, so a test can name a file
    // as a container or Windows would.
    let propath: Vec<PathBuf> = propath
        .iter()
        .map(|entry| PathBuf::from(present::inn(&entry.to_string_lossy())))
        .collect();
    server::serve(server::Config {
        port,
        target: on_propath(&present::inn(target), &propath),
        wrapper: present::inn(wrapper),
        propath,
    })
}

/// The AVM runs a program by its name, and finds it on the PROPATH, as an absolute path. A name
/// that is a file as it stands, or that no entry holds, is left as it is.
fn on_propath(target: &str, propath: &[PathBuf]) -> String {
    if std::path::Path::new(target).exists() {
        return target.to_string();
    }
    propath
        .iter()
        .map(|entry| entry.join(target))
        .find(|candidate| candidate.is_file())
        .map_or_else(
            || target.to_string(),
            |found| found.to_string_lossy().into_owned(),
        )
}

fn value_of<'a>(args: &'a [String], flag: &str) -> Option<&'a str> {
    let at = args.iter().position(|arg| arg == flag)?;
    args.get(at + 1).map(String::as_str)
}
