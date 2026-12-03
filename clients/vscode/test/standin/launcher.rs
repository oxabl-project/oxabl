//! The launcher of a stand-in program on Windows, which runs `.exe` files and no script.
//!
//! The test helper `src/standIn.ts` copies this program and appends a payload: the path of Node, a
//! line feed, the JavaScript of the stand-in, and the length of all that as 8 bytes. This program
//! reads its own file, runs the JavaScript with Node and gives it the path of this file and the
//! arguments it got, as a script started through its shebang line would see them. The payload is in
//! the file, so a copy or a rename of the file keeps it.

use std::process::{Command, exit};

const TRAILER_BYTES: usize = 8;

fn payload_of(file: &[u8]) -> Result<&str, String> {
    if file.len() < TRAILER_BYTES {
        return Err("the file is too short to hold a payload".to_string());
    }
    let (body, trailer) = file.split_at(file.len() - TRAILER_BYTES);
    let mut length_bytes = [0u8; TRAILER_BYTES];
    length_bytes.copy_from_slice(trailer);
    let length = usize::try_from(u64::from_le_bytes(length_bytes))
        .map_err(|_| "the payload length does not fit".to_string())?;
    if length > body.len() {
        return Err("the payload is longer than the file".to_string());
    }
    std::str::from_utf8(&body[body.len() - length..])
        .map_err(|_| "the payload is not UTF-8 text".to_string())
}

fn run() -> Result<i32, String> {
    let own = std::env::current_exe().map_err(|error| format!("own path: {error}"))?;
    let file = std::fs::read(&own).map_err(|error| format!("read {}: {error}", own.display()))?;
    let payload = payload_of(&file)?;
    let (node, source) = payload
        .split_once('\n')
        .ok_or_else(|| "the payload has no Node path".to_string())?;
    let status = Command::new(node)
        .arg("-e")
        .arg(source)
        .arg("--")
        .arg(&own)
        .args(std::env::args_os().skip(1))
        .status()
        .map_err(|error| format!("start {node}: {error}"))?;
    Ok(status.code().unwrap_or(1))
}

fn main() {
    match run() {
        Ok(code) => exit(code),
        Err(message) => {
            eprintln!("stand-in launcher: {message}");
            exit(127);
        }
    }
}
