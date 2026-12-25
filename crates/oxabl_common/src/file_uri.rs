//! The `file:` URI of a path, as the language server and the hover of a doc
//! comment write it. `oxabl_lsp::uri` says which spelling each shape of path has.

use std::path::Path;

use crate::strip_verbatim_prefix_str;

/// The `file:` URI of an absolute path, every byte that a URI path cannot hold
/// percent-encoded. `None` for a path that is not UTF-8.
#[must_use]
pub fn file_uri(path: &Path) -> Option<String> {
    let text = path.to_str()?;
    if cfg!(windows)
        && let Some(uri) = format_file_uri_windows(text)
    {
        return Some(uri);
    }
    unix_file_uri(text)
}

/// The `file:` URI of a path with `/` or `\` separators, by the Unix rule.
#[must_use]
pub fn unix_file_uri(path: &str) -> Option<String> {
    let path = path.replace('\\', "/");
    let mut uri = String::with_capacity(path.len() + 8);
    uri.push_str("file://");
    if !path.starts_with('/') {
        uri.push('/');
    }
    for byte in path.bytes() {
        match byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' | b'/' | b':' => {
                uri.push(char::from(byte));
            }
            _ => push_escape(&mut uri, byte),
        }
    }
    Some(uri)
}

/// The `file:` URI of a Windows path, or `None` for a relative path.
///
/// - `C:\work\a.p` and `\\?\C:\work\a.p` → `file:///c%3A/work/a.p`: the spelling of
///   `vscode-uri`, with the drive letter in lower case and the colon escaped. A
///   client that spells it another way reads this one as the same file.
/// - `\\server\share\a.p` and `\\?\UNC\server\share\a.p` →
///   `file://server/share/a.p`.
/// - A rooted path with no drive, `\dir\a.p` → `file:///dir/a.p`.
///
/// `\` and `/` both separate components. Every byte of a component outside the
/// unreserved set is escaped, so a verbatim prefix (`\\?\`, which holds a `?` and
/// `\`) cannot reach the URI.
#[must_use]
pub fn format_file_uri_windows(path: &str) -> Option<String> {
    let simple = strip_verbatim_prefix_str(path);
    let text: &str = &simple;
    let mut uri = String::with_capacity(text.len() + 16);
    uri.push_str("file://");
    if text.starts_with(r"\\") || text.starts_with("//") {
        let rest = &text[2..];
        let (host, tail) = match rest.find(['\\', '/']) {
            Some(separator) => rest.split_at(separator),
            None => (rest, ""),
        };
        if host.is_empty() || host == "?" || host == "." {
            // A device path (`\\.\pipe\x`) is not a file.
            return None;
        }
        push_escaped(&mut uri, host);
        push_components(&mut uri, components(tail));
    } else if let Some(letter) = drive_letter(text) {
        uri.push('/');
        uri.push(letter.to_ascii_lowercase());
        uri.push_str("%3A");
        push_components(&mut uri, components(&text[2..]));
    } else if text.starts_with(['\\', '/']) {
        push_components(&mut uri, components(text));
    } else {
        return None;
    }
    if uri.ends_with("file://") {
        uri.push('/');
    }
    Some(uri)
}

/// The drive letter at the start of `text`, when a colon follows and then a
/// separator or the end.
#[must_use]
pub fn drive_letter(text: &str) -> Option<char> {
    let bytes = text.as_bytes();
    let letter = *bytes.first().filter(|byte| byte.is_ascii_alphabetic())?;
    let colon = bytes.get(1) == Some(&b':');
    let ends = matches!(bytes.get(2), None | Some(b'/' | b'\\'));
    (colon && ends).then(|| char::from(letter))
}

/// The components of a path that `\` and `/` separate.
pub fn components(text: &str) -> impl Iterator<Item = &str> {
    text.split(['\\', '/'])
        .filter(|part| !part.is_empty() && *part != ".")
}

/// Add each of `parts` to `uri`, escaped, after a `/`.
pub fn push_components<'a>(uri: &mut String, parts: impl Iterator<Item = &'a str>) {
    for part in parts {
        uri.push('/');
        push_escaped(uri, part);
    }
}

/// Escape each byte of `text` that is not unreserved. `/` and `:` are escaped too:
/// the callers split a path into components first.
fn push_escaped(out: &mut String, text: &str) {
    for byte in text.bytes() {
        match byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' => {
                out.push(char::from(byte));
            }
            _ => push_escape(out, byte),
        }
    }
}

fn push_escape(out: &mut String, byte: u8) {
    const HEX: &[u8; 16] = b"0123456789ABCDEF";
    out.push('%');
    out.push(char::from(HEX[usize::from(byte >> 4)]));
    out.push(char::from(HEX[usize::from(byte & 0x0F)]));
}
