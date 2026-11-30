//! The cursor that reads the fields of a frame, and the values in them.
//!
//! A field ends with `;`. A string value starts with the byte 0x12 and its length, so it can hold
//! `;` and line breaks. The reader goes by that length and never splits a value on `;` or `\n`.

/// The prefix of a string value.
const LENGTH_PREFIX: char = '\u{12}';

/// A value as the AVM prints it in a variable, parameter, field, array item or watch.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Value {
    /// A bare `?`.
    Unknown,
    /// A quoted string. The text has `~n` and `~r` turned into a line feed and a carriage return,
    /// and the line feeds that the AVM inserts into long values taken out.
    Text(String),
    /// A `LONGCHAR`: its size in characters and the start of it, as the AVM shows them.
    LongText { size: u64, preview: String },
    /// A number, `yes` or `no`, a date, a handle id, `[3]` for an array, `<id>  (Class <name>)`
    /// for an object, `** Unavailable **`: left as the AVM wrote it.
    Bare(String),
    /// A value with a length prefix that is neither of the two forms above.
    Counted(String),
}

#[derive(Debug)]
pub(crate) struct Cursor<'a> {
    text: &'a str,
    position: usize,
}

impl<'a> Cursor<'a> {
    pub(crate) fn new(text: &'a str) -> Cursor<'a> {
        Cursor { text, position: 0 }
    }

    pub(crate) fn at_end(&self) -> bool {
        self.position >= self.text.len()
    }

    pub(crate) fn rest(&self) -> &'a str {
        &self.text[self.position..]
    }

    pub(crate) fn peek(&self) -> Option<char> {
        self.rest().chars().next()
    }

    pub(crate) fn skip_line_breaks(&mut self) {
        let trimmed = self.rest().trim_start_matches('\n');
        self.position = self.text.len() - trimmed.len();
    }

    /// The text up to the next `;`, and the `;` is read too.
    pub(crate) fn field(&mut self) -> Result<&'a str, String> {
        let rest = self.rest();
        let Some(end) = rest.find(';') else {
            return Err(format!("no `;` after byte {}", self.position));
        };
        self.position += end + 1;
        Ok(&rest[..end])
    }

    pub(crate) fn number<T: std::str::FromStr>(&mut self, what: &str) -> Result<T, String> {
        let field = self.field()?;
        match field.parse::<T>() {
            Ok(number) => Ok(number),
            Err(_) => Err(format!("{what} is not a number: {field:?}")),
        }
    }

    /// `Y` or `N` in its own field.
    pub(crate) fn flag(&mut self, what: &str) -> Result<bool, String> {
        match self.field()? {
            "Y" => Ok(true),
            "N" => Ok(false),
            other => Err(format!("{what} is not Y or N: {other:?}")),
        }
    }

    /// The end of a row: a line feed, or the end of the frame.
    pub(crate) fn end_row(&mut self) -> Result<(), String> {
        if self.at_end() {
            return Ok(());
        }
        if self.rest().starts_with('\n') {
            self.position += 1;
            return Ok(());
        }
        Err(format!("a row goes on after byte {}", self.position))
    }

    pub(crate) fn value(&mut self) -> Result<Value, String> {
        if self.peek() == Some(LENGTH_PREFIX) {
            return self.counted_value();
        }
        let field = self.field()?;
        if field == "?" {
            return Ok(Value::Unknown);
        }
        // DATETIME and DATETIME-TZ are quoted and have no length prefix.
        if let Some(inner) = quoted(field) {
            return Ok(Value::Text(unescape(inner)));
        }
        Ok(Value::Bare(field.to_owned()))
    }

    // `\x12<n>` and then n characters, the line feeds that the AVM puts in a long value not
    // counted. A line feed in the text itself is written `~n`, so a raw one is never text. D0
    // does not say where the AVM puts its line feeds. One can land after the last counted
    // character, so the reader skips it before the closing `;`. One right after the digits is an
    // error: the AVM may have cut the digits, and a length that may be short is not trusted.
    fn counted_value(&mut self) -> Result<Value, String> {
        self.position += LENGTH_PREFIX.len_utf8();
        let digits = self.rest().bytes().take_while(u8::is_ascii_digit).count();
        let length: u64 = match self.rest()[..digits].parse() {
            Ok(length) => length,
            Err(_) => return Err("a length prefix with no number".to_owned()),
        };
        self.position += digits;
        if self.rest().starts_with('\n') {
            return Err(format!(
                "a line feed follows the length digits at byte {}: the length cannot be trusted",
                self.position
            ));
        }
        let mut inner = String::new();
        let mut counted = 0u64;
        let mut chars = self.rest().char_indices();
        let mut consumed = 0usize;
        while counted < length {
            let Some((offset, character)) = chars.next() else {
                return Err(format!("a value is shorter than its length {length}"));
            };
            consumed = offset + character.len_utf8();
            if character == '\n' {
                continue;
            }
            inner.push(character);
            counted += 1;
        }
        self.position += consumed;
        self.skip_line_breaks();
        if !self.rest().starts_with(';') {
            return Err(format!("no `;` after a value of length {length}"));
        }
        self.position += 1;
        Ok(counted_value(inner))
    }
}

fn quoted(text: &str) -> Option<&str> {
    text.strip_prefix('"')?.strip_suffix('"')
}

fn counted_value(inner: String) -> Value {
    if let Some(text) = quoted(&inner) {
        return Value::Text(unescape(text));
    }
    if let Some((size, preview)) = long_text(&inner) {
        return Value::LongText { size, preview };
    }
    Value::Counted(inner)
}

// `(<size>) "<preview>"`.
fn long_text(inner: &str) -> Option<(u64, String)> {
    let rest = inner.strip_prefix('(')?;
    let (size, rest) = rest.split_once(") ")?;
    let preview = quoted(rest)?;
    Some((size.parse().ok()?, unescape(preview)))
}

fn unescape(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars().peekable();
    while let Some(character) = chars.next() {
        if character == '~' {
            match chars.peek() {
                Some('n') => {
                    out.push('\n');
                    chars.next();
                    continue;
                }
                Some('r') => {
                    out.push('\r');
                    chars.next();
                    continue;
                }
                _ => {}
            }
        }
        out.push(character);
    }
    out
}
