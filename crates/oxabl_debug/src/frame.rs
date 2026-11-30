//! Framing: the AVM ends every frame with a NUL byte, and TCP cuts frames anywhere.

use std::fmt;

/// The largest frame the buffer accepts. The largest frame seen was 32 KB.
pub const FRAME_BYTES_MAX: usize = 4 * 1024 * 1024;

/// The code page of the AVM session (`-cpinternal`). It decides how the bytes of a frame read as
/// text, and what a character count in a value means.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Encoding {
    /// ISO8859-1, the default of a session with no parameter file: one byte is one character.
    Latin1,
    Utf8,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FrameError {
    /// A frame, or the start of one, is longer than the limit.
    TooLong { limit_bytes: usize },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DecodeError {
    InvalidUtf8 { valid_up_to: usize },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EncodeError {
    /// The character has no byte in the session's code page.
    Unrepresentable { character: char },
}

/// Collects bytes from a socket and gives back whole frames, one at a time.
///
/// Call `push`, then `next_frame` until it gives `None`, before the next `push`: the buffer then
/// holds at most one partial frame, and the limit bounds its memory.
///
/// A frame over the limit is an error for that frame only. The buffer drops its bytes, also the
/// ones that have not arrived yet, up to its NUL, and the frames after it are read as usual: the
/// NUL is the one delimiter, so the stream can find its place again.
#[derive(Debug)]
pub struct FrameBuffer {
    pending: Vec<u8>,
    // Bytes of `pending` already known to hold no NUL, so that a big frame that arrives in many
    // small pieces is scanned once, not once for each piece.
    scanned: usize,
    limit_bytes: usize,
    // The end of a frame over the limit has not arrived: its bytes are dropped.
    skipping: bool,
}

impl Default for FrameBuffer {
    fn default() -> Self {
        Self::new()
    }
}

impl FrameBuffer {
    #[must_use]
    pub fn new() -> FrameBuffer {
        FrameBuffer::with_limit(FRAME_BYTES_MAX)
    }

    #[must_use]
    pub fn with_limit(limit_bytes: usize) -> FrameBuffer {
        assert!(limit_bytes > 0);
        FrameBuffer {
            pending: Vec::new(),
            scanned: 0,
            limit_bytes,
            skipping: false,
        }
    }

    /// Bytes of a frame that is not complete yet.
    #[must_use]
    pub fn pending_bytes(&self) -> usize {
        self.pending.len()
    }

    pub fn push(&mut self, bytes: &[u8]) {
        let mut bytes = bytes;
        if self.skipping {
            let Some(end) = bytes.iter().position(|&byte| byte == 0) else {
                return;
            };
            self.skipping = false;
            bytes = &bytes[end + 1..];
        }
        self.pending.extend_from_slice(bytes);
    }

    /// The next whole frame, without its NUL, or `None` when the bytes held end inside a frame.
    ///
    /// # Errors
    ///
    /// `TooLong` for a frame over the limit. The frame is dropped and the next call goes on with
    /// the frame after it.
    pub fn next_frame(&mut self) -> Result<Option<Vec<u8>>, FrameError> {
        assert!(self.scanned <= self.pending.len());
        let too_long = FrameError::TooLong {
            limit_bytes: self.limit_bytes,
        };
        let tail = &self.pending[self.scanned..];
        let Some(offset) = tail.iter().position(|&byte| byte == 0) else {
            self.scanned = self.pending.len();
            if self.pending.len() > self.limit_bytes {
                self.pending.clear();
                self.scanned = 0;
                self.skipping = true;
                return Err(too_long);
            }
            return Ok(None);
        };
        let end = self.scanned + offset;
        let mut frame: Vec<u8> = self.pending.drain(..=end).collect();
        self.scanned = 0;
        frame.pop();
        if frame.len() > self.limit_bytes {
            return Err(too_long);
        }
        Ok(Some(frame))
    }
}

impl Encoding {
    /// # Errors
    ///
    /// `InvalidUtf8` for bytes that are not UTF-8 in a UTF-8 session. Latin-1 never fails.
    pub fn decode(self, bytes: &[u8]) -> Result<String, DecodeError> {
        match self {
            Encoding::Latin1 => Ok(bytes.iter().map(|&byte| char::from(byte)).collect()),
            Encoding::Utf8 => match std::str::from_utf8(bytes) {
                Ok(text) => Ok(text.to_owned()),
                Err(error) => Err(DecodeError::InvalidUtf8 {
                    valid_up_to: error.valid_up_to(),
                }),
            },
        }
    }

    /// # Errors
    ///
    /// `Unrepresentable` for a character that the code page has no byte for.
    pub fn encode(self, text: &str) -> Result<Vec<u8>, EncodeError> {
        match self {
            Encoding::Utf8 => Ok(text.as_bytes().to_vec()),
            Encoding::Latin1 => {
                let mut bytes = Vec::with_capacity(text.len());
                for character in text.chars() {
                    match u8::try_from(u32::from(character)) {
                        Ok(byte) => bytes.push(byte),
                        Err(_) => return Err(EncodeError::Unrepresentable { character }),
                    }
                }
                Ok(bytes)
            }
        }
    }
}

impl fmt::Display for FrameError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FrameError::TooLong { limit_bytes } => {
                write!(out, "a frame is longer than {limit_bytes} bytes")
            }
        }
    }
}

impl fmt::Display for DecodeError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            DecodeError::InvalidUtf8 { valid_up_to } => {
                write!(out, "the frame is not UTF-8 after {valid_up_to} bytes")
            }
        }
    }
}

impl fmt::Display for EncodeError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            EncodeError::Unrepresentable { character } => {
                write!(out, "{character:?} is not in the session code page")
            }
        }
    }
}

impl std::error::Error for FrameError {}
impl std::error::Error for DecodeError {}
impl std::error::Error for EncodeError {}
