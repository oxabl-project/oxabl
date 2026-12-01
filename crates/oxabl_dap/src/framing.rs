//! The framing of the Debug Adapter Protocol: a header block that ends with an empty line, and
//! a body of `Content-Length` bytes. Every read is bounded, so a client that sends a very long
//! header or a very large length cannot make the adapter use more memory than the limits below.

use std::fmt;
use std::io::{self, BufRead, Read, Write};

/// The largest body that the adapter reads. A launch request with a long environment is a few
/// KiB, so this is far above any real message. The queue of the main loop holds 64 items, so
/// the messages that wait take at most 16 MiB.
pub const BODY_BYTES_MAX: usize = 256 * 1024;

/// The longest header line, and the most header lines in one message.
pub const HEADER_LINE_BYTES_MAX: usize = 4096;
pub const HEADER_LINES_MAX: usize = 32;

#[derive(Debug)]
pub enum FrameError {
    Io(io::Error),
    /// The stream ended inside a message.
    Truncated,
    HeaderTooLong,
    TooManyHeaders,
    /// The header block has no `Content-Length`.
    MissingLength,
    /// The `Content-Length` is not a number, or the header appears twice with two values.
    BadLength(String),
    BodyTooLarge {
        bytes: u64,
    },
}

impl fmt::Display for FrameError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FrameError::Io(error) => write!(out, "cannot read the message: {error}"),
            FrameError::Truncated => write!(out, "the input ended inside a message"),
            FrameError::HeaderTooLong => {
                write!(
                    out,
                    "a header line is longer than {HEADER_LINE_BYTES_MAX} bytes"
                )
            }
            FrameError::TooManyHeaders => {
                write!(
                    out,
                    "a message has more than {HEADER_LINES_MAX} header lines"
                )
            }
            FrameError::MissingLength => write!(out, "a message has no Content-Length header"),
            FrameError::BadLength(text) => write!(out, "bad Content-Length: {text}"),
            FrameError::BodyTooLarge { bytes } => {
                write!(
                    out,
                    "a message of {bytes} bytes is over the limit of {BODY_BYTES_MAX}"
                )
            }
        }
    }
}

impl std::error::Error for FrameError {}

/// Reads one message body. `None` is the end of the input between two messages.
///
/// # Errors
///
/// A header or a length that is not valid, a message over the limits, or the end of the input
/// inside a message. The stream cannot be read on after an error: the next byte is not known to
/// be the start of a message.
pub fn read_message<R: BufRead>(reader: &mut R) -> Result<Option<Vec<u8>>, FrameError> {
    let mut length: Option<usize> = None;
    for line_number in 0..=HEADER_LINES_MAX {
        let Some(line) = read_line(reader)? else {
            return match line_number {
                0 => Ok(None),
                _ => Err(FrameError::Truncated),
            };
        };
        if line.is_empty() {
            return read_body(reader, length.ok_or(FrameError::MissingLength)?).map(Some);
        }
        if let Some(value) = header_value(&line, "content-length") {
            let parsed = parse_length(value)?;
            if length.is_some_and(|earlier| earlier != parsed) {
                return Err(FrameError::BadLength("two different values".to_string()));
            }
            length = Some(parsed);
        }
    }
    Err(FrameError::TooManyHeaders)
}

// The value of a header line with this name, whatever the case of the name.
fn header_value<'a>(line: &'a [u8], name: &str) -> Option<&'a [u8]> {
    let colon = line.iter().position(|&byte| byte == b':')?;
    let (head, tail) = line.split_at(colon);
    match head.eq_ignore_ascii_case(name.as_bytes()) {
        true => Some(&tail[1..]),
        false => None,
    }
}

fn parse_length(value: &[u8]) -> Result<usize, FrameError> {
    let text = String::from_utf8_lossy(value);
    let text = text.trim();
    let bad = || FrameError::BadLength(text.chars().take(32).collect());
    if text.is_empty() || !text.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(bad());
    }
    let bytes: u64 = text.parse().map_err(|_| bad())?;
    match usize::try_from(bytes) {
        Ok(length) if length <= BODY_BYTES_MAX => Ok(length),
        _ => Err(FrameError::BodyTooLarge { bytes }),
    }
}

fn read_body<R: BufRead>(reader: &mut R, length: usize) -> Result<Vec<u8>, FrameError> {
    let mut body = Vec::with_capacity(length.min(64 * 1024));
    let wanted = u64::try_from(length).map_err(|_| FrameError::BodyTooLarge { bytes: u64::MAX })?;
    let read = reader
        .take(wanted)
        .read_to_end(&mut body)
        .map_err(FrameError::Io)?;
    match read == length {
        true => Ok(body),
        false => Err(FrameError::Truncated),
    }
}

// One line without its line break (`\n` or `\r\n`). `None` at the end of the input with no byte.
fn read_line<R: BufRead>(reader: &mut R) -> Result<Option<Vec<u8>>, FrameError> {
    let mut line: Vec<u8> = Vec::new();
    loop {
        let available = match reader.fill_buf() {
            Ok(bytes) => bytes,
            Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
            Err(error) => return Err(FrameError::Io(error)),
        };
        if available.is_empty() {
            return match line.is_empty() {
                true => Ok(None),
                false => Err(FrameError::Truncated),
            };
        }
        let newline = available.iter().position(|&byte| byte == b'\n');
        let take = newline.unwrap_or(available.len());
        if line.len() + take > HEADER_LINE_BYTES_MAX {
            return Err(FrameError::HeaderTooLong);
        }
        line.extend_from_slice(&available[..take]);
        let used = newline.map_or(take, |at| at + 1);
        reader.consume(used);
        if newline.is_some() {
            if line.last() == Some(&b'\r') {
                line.pop();
            }
            return Ok(Some(line));
        }
    }
}

/// Writes one message: the length header, an empty line and the body.
///
/// # Errors
///
/// The error of the writer.
pub fn write_message<W: Write>(writer: &mut W, body: &[u8]) -> io::Result<()> {
    write!(writer, "Content-Length: {}\r\n\r\n", body.len())?;
    writer.write_all(body)?;
    writer.flush()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Read;

    fn read(bytes: &[u8]) -> Result<Option<Vec<u8>>, FrameError> {
        read_message(&mut io::BufReader::new(bytes))
    }

    #[test]
    fn reads_a_message_and_then_the_end() {
        let mut reader =
            io::BufReader::new(&b"Content-Length: 2\r\n\r\n{}Content-Length: 1\r\n\r\n7"[..]);
        assert_eq!(read_message(&mut reader).unwrap(), Some(b"{}".to_vec()));
        assert_eq!(read_message(&mut reader).unwrap(), Some(b"7".to_vec()));
        assert!(read_message(&mut reader).unwrap().is_none());
    }

    #[test]
    fn the_header_name_is_case_blind_and_other_headers_are_ignored() {
        let got = read(b"X-Other: 1\r\ncontent-LENGTH:  3 \r\n\r\nabc").unwrap();
        assert_eq!(got, Some(b"abc".to_vec()));
    }

    #[test]
    fn a_bare_line_feed_ends_a_header_line() {
        assert_eq!(
            read(b"Content-Length: 1\n\nx").unwrap(),
            Some(b"x".to_vec())
        );
    }

    #[test]
    fn bad_input_is_an_error_and_never_a_panic() {
        assert!(matches!(read(b"\r\n"), Err(FrameError::MissingLength)));
        assert!(matches!(
            read(b"Content-Length: x\r\n\r\n"),
            Err(FrameError::BadLength(_))
        ));
        assert!(matches!(
            read(b"Content-Length: -1\r\n\r\n"),
            Err(FrameError::BadLength(_))
        ));
        assert!(matches!(
            read(b"Content-Length: 1\r\nContent-Length: 2\r\n\r\nab"),
            Err(FrameError::BadLength(_))
        ));
        assert!(matches!(
            read(b"Content-Length: 5\r\n\r\nab"),
            Err(FrameError::Truncated)
        ));
        assert!(matches!(
            read(b"Content-Length: 5\r\n"),
            Err(FrameError::Truncated)
        ));
        assert!(matches!(
            read(b"Content-Length: 99999999999999999999\r\n\r\n"),
            Err(FrameError::BadLength(_))
        ));
        assert!(matches!(
            read(b"Content-Length: 4194305\r\n\r\n"),
            Err(FrameError::BodyTooLarge { .. })
        ));
    }

    #[test]
    fn the_header_block_is_bounded() {
        let long = vec![b'a'; HEADER_LINE_BYTES_MAX + 1];
        assert!(matches!(read(&long), Err(FrameError::HeaderTooLong)));
        let many = "X: 1\r\n".repeat(HEADER_LINES_MAX + 1);
        assert!(matches!(
            read(many.as_bytes()),
            Err(FrameError::TooManyHeaders)
        ));
    }

    // A reader that gives at most `piece` bytes at a time, as a pipe cuts a stream anywhere.
    struct Pieces<'a> {
        rest: &'a [u8],
        piece: usize,
    }

    impl Read for Pieces<'_> {
        fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
            let count = self.piece.min(buffer.len()).min(self.rest.len());
            buffer[..count].copy_from_slice(&self.rest[..count]);
            self.rest = &self.rest[count..];
            Ok(count)
        }
    }

    fn all_messages(stream: &[u8], piece: usize) -> (Vec<Vec<u8>>, Option<String>) {
        let mut reader = io::BufReader::with_capacity(
            piece,
            Pieces {
                rest: stream,
                piece,
            },
        );
        let mut bodies = Vec::new();
        loop {
            match read_message(&mut reader) {
                Ok(Some(body)) => bodies.push(body),
                Ok(None) => return (bodies, None),
                Err(error) => return (bodies, Some(error.to_string())),
            }
        }
    }

    #[test]
    fn the_messages_never_depend_on_where_the_stream_is_cut() {
        let streams: [&[u8]; 4] = [
            b"Content-Length: 2\r\n\r\n{}Content-Length: 3\r\nX: y\r\n\r\nabc",
            b"Content-Length: 2\r\n\r\n{}Content-Length: 9\r\n\r\nabc",
            b"Content-Length: 2\r\n\r\n{}Content-Length: x\r\n\r\n",
            b"Content-Length: 1\n\nzContent-Length: 1\r\n\r\ny",
        ];
        for stream in streams {
            let whole = all_messages(stream, stream.len());
            for piece in 1..=stream.len() {
                assert_eq!(
                    all_messages(stream, piece),
                    whole,
                    "piece {piece} of {stream:?}"
                );
            }
        }
    }

    #[test]
    fn a_written_message_reads_back() {
        let mut bytes = Vec::new();
        write_message(&mut bytes, b"{\"a\":1}").unwrap();
        assert_eq!(read(&bytes).unwrap(), Some(b"{\"a\":1}".to_vec()));
    }
}
