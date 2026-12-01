//! The thread that reads a worker's stdout.

use std::fs::File;
use std::io::{BufRead, BufReader, Read, Write};
use std::sync::mpsc::Sender;
use std::thread::JoinHandle;

use super::frame::{MAX_LINE, PREFIX};

/// What the reader reports.
pub enum Event {
    /// A protocol line, without its line end.
    Line(Vec<u8>),
    /// A protocol line longer than the limit.
    TooLong,
    /// Stdout ended.
    Eof,
    Failed(String),
}

/// Longest noise line kept in the log, in bytes.
const NOISE_KEPT: usize = 2_000;

/// Reads lines from `stdout`. Lines that are not protocol lines are noise:
/// they go to `noise` and are never parsed.
pub fn spawn(
    stdout: impl Read + Send + 'static,
    mut noise: File,
    events: Sender<Event>,
) -> JoinHandle<()> {
    std::thread::spawn(move || {
        let mut reader = BufReader::new(stdout);
        let mut line: Vec<u8> = Vec::new();
        let mut overflow = false;
        loop {
            let chunk = match reader.fill_buf() {
                Ok([]) => {
                    if !line.is_empty() && finish(&mut line, overflow, &mut noise, &events).is_err()
                    {
                        return;
                    }
                    let _ = events.send(Event::Eof);
                    return;
                }
                Ok(chunk) => chunk,
                Err(error) => {
                    let _ = events.send(Event::Failed(error.to_string()));
                    return;
                }
            };
            let (take, ended) = match chunk.iter().position(|byte| *byte == b'\n') {
                Some(at) => (at, true),
                None => (chunk.len(), false),
            };
            let room = (MAX_LINE + 2).saturating_sub(line.len());
            line.extend_from_slice(&chunk[..take.min(room)]);
            overflow |= take > room;
            reader.consume(take + usize::from(ended));
            if ended {
                if finish(&mut line, overflow, &mut noise, &events).is_err() {
                    return;
                }
                overflow = false;
            }
        }
    })
}

fn finish(
    line: &mut Vec<u8>,
    overflow: bool,
    noise: &mut File,
    events: &Sender<Event>,
) -> Result<(), ()> {
    let mut text = std::mem::take(line);
    if text.last() == Some(&b'\r') {
        text.pop();
    }
    if text.starts_with(PREFIX) {
        let event = if overflow || text.len() > MAX_LINE {
            Event::TooLong
        } else {
            Event::Line(text)
        };
        return events.send(event).map_err(|_| ());
    }
    text.truncate(NOISE_KEPT);
    text.push(b'\n');
    let _ = noise.write_all(&text);
    Ok(())
}

#[cfg(test)]
mod tests {
    use std::io::Cursor;
    use std::sync::mpsc::channel;

    use super::*;

    /// Reads `bytes` as the stdout of a worker and gives the protocol lines
    /// and the noise that the reader kept.
    fn read(bytes: &[u8]) -> (Vec<Vec<u8>>, String) {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("noise.log");
        let noise = File::create(&path).unwrap();
        let (sender, events) = channel();
        spawn(Cursor::new(bytes.to_vec()), noise, sender)
            .join()
            .unwrap();
        let mut lines = Vec::new();
        for event in events {
            match event {
                Event::Line(line) => lines.push(line),
                Event::Eof => break,
                Event::TooLong | Event::Failed(_) => panic!("the read failed"),
            }
        }
        (lines, std::fs::read_to_string(path).unwrap())
    }

    /// ABL on Windows ends each `SKIP` with CR LF. A line that ends with CR
    /// is the same line, and a protocol line holds no CR at its end.
    #[test]
    fn a_line_that_ends_with_cr_lf_is_the_same_line_as_one_that_ends_with_lf() {
        let unix = read(b"OXW1\tPONG\t1\nnoise\nOXW1\tBYE\n");
        let windows = read(b"OXW1\tPONG\t1\r\nnoise\r\nOXW1\tBYE\r\n");
        assert_eq!(windows, unix);
        assert_eq!(unix.0, [b"OXW1\tPONG\t1".to_vec(), b"OXW1\tBYE".to_vec()]);
        assert_eq!(unix.1, "noise\n");
    }

    #[test]
    fn a_last_line_with_no_line_end_is_still_read() {
        let (lines, _) = read(b"OXW1\tBYE\r");
        assert_eq!(lines, [b"OXW1\tBYE".to_vec()]);
    }
}
