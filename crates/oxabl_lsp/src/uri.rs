//! `file:` URIs and the paths they name, on Unix and on Windows, and the rewrite of
//! a path back to the spelling a client uses.
//!
//! **Unix** keeps the rule it always had: `file:///abs/path` is `/abs/path`, and a
//! path is percent-encoded byte by byte except the unreserved set, `/` and `:`.
//!
//! **Windows** has three shapes of path, and `vscode-uri` has a spelling for each:
//!
//! | Path | URI |
//! | --- | --- |
//! | `C:\work\a.p` | `file:///c%3A/work/a.p` (the drive letter in lower case, the colon escaped) |
//! | `\\server\share\a.p` | `file://server/share/a.p` (the host is the authority) |
//! | `\\?\C:\work\a.p`, `\\?\UNC\server\share\a.p` | as the two above: a verbatim prefix never reaches a URI |
//!
//! A URI that a client sends in another spelling (`file:///C:/work/a.p`, an escaped
//! or an unescaped colon) gives the same path: [`parse_file_uri_windows`] writes the
//! drive letter in upper case, which is how `canonical_path` spells it, so a path
//! from a URI compares equal to a path from the disk. The two Windows functions are
//! pure functions of text, so their tests run on every system.
//!
//! [`ClientUriMap`] is the way back for a workspace on a mapped or `subst` drive.
//! The daemon names a file by its canonical path (`\\server\share\app\a.p` for
//! `Z:\app\a.p`), and a client that opened `Z:\app` does not know that spelling.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, RwLock, RwLockReadGuard, RwLockWriteGuard};

use lsp_types::Uri;
use oxabl_common::{strip_prefix_windows_str, strip_verbatim_prefix_str, windows_path_key};

/// The path a `file:` URI names, or `None` for any other scheme.
///
/// The path component is percent-**decoded**: every real client escapes a space
/// as `%20`, and a path with a space in it is ordinary. Leaving it encoded made
/// such a document fail to convert, which cost the whole session its
/// configuration anchor (see `Server::ensure_config`) and made
/// `buffers_depending_on` unable to match a watched include under such a
/// directory.
///
/// On Windows the URI is read by [`parse_file_uri_windows`].
pub(crate) fn uri_to_path(uri: &Uri) -> Option<PathBuf> {
    if cfg!(windows) {
        return parse_file_uri_windows(uri.as_str()).map(PathBuf::from);
    }
    let rest = uri.as_str().strip_prefix("file://")?;
    // `file:///abs/path` → the authority is empty, leaving a leading `/abs`.
    Some(PathBuf::from(percent_decode(rest)?))
}

/// A `file:` URI for an absolute path, percent-encoding every byte a URI path
/// cannot hold. The inverse of [`uri_to_path`].
///
/// On Windows the URI is made by [`format_file_uri_windows`]; a path with no drive,
/// no share and no root keeps the Unix rule.
pub(crate) fn path_to_uri(path: &Path) -> Option<Uri> {
    let text = path.to_str()?;
    if cfg!(windows)
        && let Some(uri) = format_file_uri_windows(text)
    {
        return uri.parse().ok();
    }
    unix_file_uri(text)?.parse().ok()
}

fn unix_file_uri(path: &str) -> Option<String> {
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

/// The Windows path that a `file:` URI names, or `None` for another scheme or for
/// escapes that do not decode to UTF-8.
///
/// - `file:///c%3A/work/a.p` and `file:///C:/work/a.p` → `C:\work\a.p`. The drive
///   letter is upper case, as `canonical_path` writes it.
/// - `file://server/share/dir/a.p` → `\\server\share\dir\a.p`. The authority is the
///   host. An empty authority means this machine. `localhost` means this machine
///   only before a drive (`file://localhost/C:/a.p` → `C:\a.p`); before a share it
///   is a host, as `file://localhost/C$/a.p` → `\\localhost\C$\a.p` (the
///   administrative share of this machine).
/// - `file:///dir/a.p`, a path with no drive → `\dir\a.p`.
///
/// `%` escapes are decoded in the host and in the path, so `%20` is a space and
/// `%3A` a colon.
#[must_use]
pub fn parse_file_uri_windows(uri: &str) -> Option<String> {
    let rest = uri.strip_prefix("file://")?;
    let (authority, path) = match rest.find('/') {
        Some(slash) => rest.split_at(slash),
        None => (rest, ""),
    };
    let authority = percent_decode(authority)?;
    let path = percent_decode(path)?;
    let local_drive = authority.eq_ignore_ascii_case("localhost")
        && path.strip_prefix('/').and_then(drive_letter).is_some();
    if authority.is_empty() || local_drive {
        let body = path.strip_prefix('/')?;
        return Some(match drive_letter(body) {
            Some(letter) => {
                let below = body[2..].replace('/', "\\");
                let below = if below.is_empty() { "\\" } else { &below };
                format!("{}:{below}", letter.to_ascii_uppercase())
            }
            None => format!("\\{}", body.replace('/', "\\")),
        });
    }
    Some(format!(r"\\{authority}{}", path.replace('/', "\\")))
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
fn drive_letter(text: &str) -> Option<char> {
    let bytes = text.as_bytes();
    let letter = *bytes.first().filter(|byte| byte.is_ascii_alphabetic())?;
    let colon = bytes.get(1) == Some(&b':');
    let ends = matches!(bytes.get(2), None | Some(b'/' | b'\\'));
    (colon && ends).then(|| char::from(letter))
}

fn components(text: &str) -> impl Iterator<Item = &str> {
    text.split(['\\', '/'])
        .filter(|part| !part.is_empty() && *part != ".")
}

fn push_components<'a>(uri: &mut String, parts: impl Iterator<Item = &'a str>) {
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

/// Percent-decode a URI path component.
///
/// A `%` not followed by two hex digits is kept literally rather than rejected:
/// the caller wants a best-effort path, and a lone `%` is a legal character in a
/// filename. `None` only when the decoded bytes are not valid UTF-8 — there is no
/// path to hand back in that case, and the callers all treat an unconvertible URI
/// as "no workspace here".
pub(crate) fn percent_decode(s: &str) -> Option<String> {
    if !s.contains('%') {
        // The overwhelmingly common case: no allocation beyond the copy.
        return Some(s.to_string());
    }
    let bytes = s.as_bytes();
    let mut out: Vec<u8> = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%'
            && let (Some(hi), Some(lo)) = (
                bytes.get(i + 1).and_then(|b| char::from(*b).to_digit(16)),
                bytes.get(i + 2).and_then(|b| char::from(*b).to_digit(16)),
            )
        {
            out.push(u8::try_from(hi * 16 + lo).ok()?);
            i += 3;
            continue;
        }
        out.push(bytes[i]);
        i += 1;
    }
    String::from_utf8(out).ok()
}

/// How one client spells the paths of a session, so that a path from the daemon
/// goes back to the client in the client's own words.
///
/// The daemon names every file by its canonical path. On a mapped network drive or
/// a `subst` drive that is not the path the client opened: `Z:\app\foo.p` is
/// `\\server\share\app\foo.p`, or `C:\real\app\foo.p`. A client that gets
/// `file://server/share/app/foo.p` for a file under `file:///z%3A/app` shows a
/// second, unrelated document. This map keeps what the client said and uses it:
///
/// 1. A file that the client has open gets the exact URI the client sent for it.
/// 2. A file under the workspace root gets the root's URI spelling, then the rest
///    of the path.
/// 3. Any other path gets [`path_to_uri`].
///
/// On Unix the map does nothing and every path takes the third way: the rewrite is
/// for Windows paths, and a Unix client has no drive letter to disagree about.
///
/// A handle: a clone shares the state, so the worker thread that renders an answer
/// sees the documents that the main loop opened and closed. A lock is held for one
/// lookup or one update and never across a call out.
#[derive(Clone)]
pub struct ClientUriMap {
    windows: bool,
    state: Arc<RwLock<State>>,
}

#[derive(Default)]
struct State {
    root: Option<RootSpelling>,
    /// The URI the client sent for each open document, by the key of its
    /// canonical path.
    open: HashMap<String, Uri>,
}

/// The workspace root in the daemon's words and in the client's.
struct RootSpelling {
    canonical: String,
    /// The root URI as the client sent it, with no trailing `/`.
    client_uri: String,
}

impl Default for ClientUriMap {
    fn default() -> Self {
        Self::new()
    }
}

impl ClientUriMap {
    /// The map for this system's path rules.
    #[must_use]
    pub fn new() -> Self {
        Self::with_windows_rules(cfg!(windows))
    }

    /// The map of a session whose root is `canonical_root` and that the client
    /// declared as `client_root`, when it declared one.
    #[must_use]
    pub fn for_root(canonical_root: &Path, client_root: Option<&Uri>) -> Self {
        let map = Self::new();
        if let Some(client_root) = client_root {
            map.set_root(canonical_root, client_root);
        }
        map
    }

    /// The map for the path rules of `windows`, whatever system runs. The tests
    /// use it to run the Windows rules on Linux.
    pub fn with_windows_rules(windows: bool) -> Self {
        ClientUriMap {
            windows,
            state: Arc::default(),
        }
    }

    fn read(&self) -> RwLockReadGuard<'_, State> {
        // A panic while the lock was held leaves a map that is still whole: each
        // update is one insert, one removal or one assignment.
        self.state
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn write(&self) -> RwLockWriteGuard<'_, State> {
        self.state
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Record that the client calls `canonical_root` by `client_root`. The client
    /// URI is kept as it was sent, so the casing of the drive letter and the
    /// escapes of the colon stay the client's.
    pub fn set_root(&self, canonical_root: &Path, client_root: &Uri) {
        let Some(canonical) = canonical_root.to_str().filter(|_| self.windows) else {
            return;
        };
        let client_uri = client_root.as_str().trim_end_matches('/');
        if !client_uri.starts_with("file://") {
            return;
        }
        self.write().root = Some(RootSpelling {
            canonical: canonical.to_string(),
            client_uri: client_uri.to_string(),
        });
    }

    /// Record that the client opened `uri`, whose file is `canonical`.
    pub fn open(&self, uri: &Uri, canonical: &Path) {
        let Some(canonical) = canonical.to_str().filter(|_| self.windows) else {
            return;
        };
        self.write()
            .open
            .insert(windows_path_key(canonical), uri.clone());
    }

    /// Forget the document the client closed.
    pub fn close(&self, uri: &Uri) {
        self.write().open.retain(|_, open| open != uri);
    }

    /// The URI for `path`, a canonical path that the daemon gave.
    pub fn uri_for_path(&self, path: &Path) -> Option<Uri> {
        if self.windows
            && let Some(text) = path.to_str()
        {
            // The Windows rules for every path, also on a system that is not
            // Windows: the Unix rule would put a verbatim prefix in the URI.
            let spelled = self
                .client_spelling(text)
                .or_else(|| format_file_uri_windows(text)?.parse().ok());
            if spelled.is_some() {
                return spelled;
            }
        }
        path_to_uri(path)
    }

    fn client_spelling(&self, path: &str) -> Option<Uri> {
        let state = self.read();
        if let Some(uri) = state.open.get(&windows_path_key(path)) {
            return Some(uri.clone());
        }
        let root = state.root.as_ref()?;
        let below = strip_prefix_windows_str(path, &root.canonical)?;
        let mut uri = root.client_uri.clone();
        push_components(&mut uri, components(&below));
        uri.parse().ok()
    }
}

#[cfg(test)]
mod tests {
    use std::str::FromStr;

    use super::*;

    fn uri(text: &str) -> Uri {
        Uri::from_str(text).unwrap()
    }

    #[test]
    fn a_drive_uri_gives_a_windows_path_with_an_upper_case_drive() {
        for text in [
            "file:///c%3A/work/app.p",
            "file:///C:/work/app.p",
            "file:///c:/work/app.p",
            "file:///C%3a/work/app.p",
            "file://localhost/c%3A/work/app.p",
        ] {
            assert_eq!(
                parse_file_uri_windows(text).as_deref(),
                Some(r"C:\work\app.p"),
                "{text}"
            );
        }
        assert_eq!(
            parse_file_uri_windows("file:///c%3A").as_deref(),
            Some(r"C:\")
        );
        assert_eq!(
            parse_file_uri_windows("file:///c%3A/").as_deref(),
            Some(r"C:\")
        );
    }

    #[test]
    fn localhost_before_a_share_is_a_unc_host_and_before_a_drive_is_this_machine() {
        let cases = [
            ("file://localhost/C:/foo", r"C:\foo"),
            ("file://localhost/c%3A/foo", r"C:\foo"),
            ("file://LOCALHOST/C%3a/foo", r"C:\foo"),
            ("file://localhost/C$/foo", r"\\localhost\C$\foo"),
            ("file://localhost/C%24/foo", r"\\localhost\C$\foo"),
            ("file://localhost/share/a.p", r"\\localhost\share\a.p"),
            ("file:///share/a.p", r"\share\a.p"),
        ];
        for (text, path) in cases {
            assert_eq!(
                parse_file_uri_windows(text).as_deref(),
                Some(path),
                "{text}"
            );
        }
    }

    #[test]
    fn a_path_with_a_space_or_a_percent_round_trips_on_windows() {
        let text = "file:///c%3A/work/foo%20bar.p";
        let path = parse_file_uri_windows(text).unwrap();
        assert_eq!(path, r"C:\work\foo bar.p");
        assert_eq!(format_file_uri_windows(&path).as_deref(), Some(text));

        let text = "file:///c%3A/w/100%25.p";
        let path = parse_file_uri_windows(text).unwrap();
        assert_eq!(path, r"C:\w\100%.p");
        assert_eq!(format_file_uri_windows(&path).as_deref(), Some(text));

        let text = "file:///c%3A/w/%C3%A4%C3%B6.p";
        assert_eq!(
            parse_file_uri_windows(text).as_deref(),
            Some("C:\\w\\\u{e4}\u{f6}.p")
        );
        assert_eq!(
            format_file_uri_windows("C:\\w\\\u{e4}\u{f6}.p").as_deref(),
            Some(text)
        );
    }

    #[test]
    fn a_share_uri_names_a_unc_path_and_back() {
        let text = "file://fileserver/erp/src/a.p";
        let path = parse_file_uri_windows(text).unwrap();
        assert_eq!(path, r"\\fileserver\erp\src\a.p");
        assert_eq!(format_file_uri_windows(&path).as_deref(), Some(text));
        assert_eq!(
            parse_file_uri_windows("file://fileserver/erp").as_deref(),
            Some(r"\\fileserver\erp")
        );
        assert_eq!(
            format_file_uri_windows(r"\\fileserver\erp").as_deref(),
            Some("file://fileserver/erp")
        );
        assert_eq!(
            format_file_uri_windows("//fileserver/erp/a.p").as_deref(),
            Some(text.replace("/src", "").as_str())
        );
    }

    #[test]
    fn a_verbatim_path_never_leaks_its_prefix_into_a_uri() {
        for (path, expected) in [
            (r"\\?\C:\work\a.p", "file:///c%3A/work/a.p"),
            (r"\\?\c:\Work\a b.p", "file:///c%3A/Work/a%20b.p"),
            (r"\\?\UNC\fileserver\erp\a.p", "file://fileserver/erp/a.p"),
            (r"\\fileserver\erp\a.p", "file://fileserver/erp/a.p"),
        ] {
            let made = format_file_uri_windows(path).unwrap();
            assert_eq!(made, expected, "{path}");
            for leak in ["%5C", "%3F", "%5c", "?"] {
                assert!(!made.contains(leak), "{made} holds {leak}");
            }
        }
    }

    #[test]
    fn a_windows_path_without_a_place_gets_no_uri() {
        for path in ["work\\a.p", "a.p", "", r"\\", r"\\.\pipe\oxabl", r"\\?\"] {
            assert_eq!(format_file_uri_windows(path), None, "{path:?}");
        }
        assert_eq!(parse_file_uri_windows("untitled:Untitled-1"), None);
        assert_eq!(parse_file_uri_windows("git:/w/main.p?ref%3Dhead"), None);
        assert_eq!(parse_file_uri_windows("file:///w/%FF.p"), None);
        assert_eq!(
            format_file_uri_windows(r"\dir\a.p").as_deref(),
            Some("file:///dir/a.p")
        );
        assert_eq!(
            parse_file_uri_windows("file:///dir/a.p").as_deref(),
            Some(r"\dir\a.p")
        );
    }

    #[test]
    fn a_unix_uri_converts_as_it_always_did() {
        let one = uri("file:///home/dev/my%20project/main.p");
        let path = unix_file_uri("/home/dev/my project/main.p").unwrap();
        assert_eq!(path, one.as_str());
        assert_eq!(
            unix_file_uri("/w/100%.p").as_deref(),
            Some("file:///w/100%25.p")
        );
        assert_eq!(
            unix_file_uri("/w/c:/a.p").as_deref(),
            Some("file:///w/c:/a.p")
        );
        assert_eq!(unix_file_uri("rel/a.p").as_deref(), Some("file:///rel/a.p"));
    }

    #[cfg(not(windows))]
    #[test]
    fn uri_to_path_decodes_percent_escapes() {
        let uri = Uri::from_str("file:///home/dev/my%20project/main.p").unwrap();
        assert_eq!(
            uri_to_path(&uri),
            Some(PathBuf::from("/home/dev/my project/main.p"))
        );

        // A literal `%` in a filename round-trips through its own escape.
        let uri = Uri::from_str("file:///w/100%25.p").unwrap();
        assert_eq!(uri_to_path(&uri), Some(PathBuf::from("/w/100%.p")));

        // A `%` that is not an escape is kept, not rejected: best-effort, and a
        // bare `%` is a legal filename character. (Asserted on the decoder
        // directly — `Uri` will not parse an invalid octet in the first place.)
        assert_eq!(percent_decode("/w/a%zz.p").as_deref(), Some("/w/a%zz.p"));
        assert_eq!(
            percent_decode("/w/trailing%").as_deref(),
            Some("/w/trailing%")
        );

        // Unescaped paths are unaffected.
        let uri = Uri::from_str("file:///w/plain.p").unwrap();
        assert_eq!(uri_to_path(&uri), Some(PathBuf::from("/w/plain.p")));
    }

    /// A document with no filesystem path yields no anchor, which is what makes
    /// leaving `config_resolved` unset the right behavior for it.
    #[test]
    fn uri_to_path_rejects_non_file_schemes() {
        for s in ["untitled:Untitled-1", "git:/w/main.p?ref%3Dhead"] {
            let uri = Uri::from_str(s).unwrap();
            assert_eq!(uri_to_path(&uri), None, "{s} must not yield a path");
        }
    }

    #[cfg(not(windows))]
    #[test]
    fn a_unix_path_round_trips_through_a_uri() {
        let path = Path::new("/home/dev/my project/100%.p");
        let made = path_to_uri(path).unwrap();
        assert_eq!(made.as_str(), "file:///home/dev/my%20project/100%25.p");
        assert_eq!(uri_to_path(&made).as_deref(), Some(path));
    }

    #[cfg(windows)]
    #[test]
    fn a_windows_path_round_trips_through_a_uri() {
        let path = Path::new(r"C:\work\my project\100%.p");
        let made = path_to_uri(path).unwrap();
        assert_eq!(made.as_str(), "file:///c%3A/work/my%20project/100%25.p");
        assert_eq!(uri_to_path(&made).as_deref(), Some(path));
        let share = Path::new(r"\\fileserver\erp\a.p");
        let made = path_to_uri(share).unwrap();
        assert_eq!(made.as_str(), "file://fileserver/erp/a.p");
        assert_eq!(uri_to_path(&made).as_deref(), Some(share));
    }

    fn mapped() -> ClientUriMap {
        let map = ClientUriMap::with_windows_rules(true);
        map.set_root(Path::new(r"\\fileserver\erp"), &uri("file:///z%3A"));
        map
    }

    fn spelled(map: &ClientUriMap, path: &str) -> String {
        map.uri_for_path(Path::new(path))
            .unwrap()
            .as_str()
            .to_string()
    }

    #[test]
    fn a_file_under_a_mapped_drive_goes_back_under_the_drive() {
        let map = mapped();
        assert_eq!(
            spelled(&map, r"\\fileserver\erp\sub\b.p"),
            "file:///z%3A/sub/b.p"
        );
        assert_eq!(
            spelled(&map, r"\\?\UNC\FILESERVER\erp\sub\b b.p"),
            "file:///z%3A/sub/b%20b.p"
        );
        assert_eq!(spelled(&map, r"\\fileserver\erp"), "file:///z%3A");
    }

    #[test]
    fn a_file_outside_the_root_keeps_its_own_spelling() {
        let map = mapped();
        assert_eq!(
            spelled(&map, r"\\fileserver\other\b.p"),
            "file://fileserver/other/b.p"
        );
        assert_eq!(
            spelled(&map, r"\\fileserver\erp2\b.p"),
            "file://fileserver/erp2/b.p"
        );
        assert_eq!(spelled(&map, r"C:\tools\std.i"), "file:///c%3A/tools/std.i");
    }

    #[test]
    fn the_root_keeps_the_spelling_the_client_used() {
        let map = ClientUriMap::with_windows_rules(true);
        map.set_root(
            Path::new(r"\\?\C:\real\app"),
            &uri("file:///C:/Mapped/App/"),
        );
        assert_eq!(
            spelled(&map, r"C:\real\APP\sub\b.p"),
            "file:///C:/Mapped/App/sub/b.p"
        );
        let map = ClientUriMap::with_windows_rules(true);
        map.set_root(Path::new(r"C:\work"), &uri("file:///c%3A/work"));
        assert_eq!(spelled(&map, r"C:\Work\a.p"), "file:///c%3A/work/a.p");
    }

    #[test]
    fn an_open_document_keeps_the_exact_uri_the_client_sent() {
        let map = mapped();
        let sent = uri("file:///Z:/Sub/B.p");
        map.open(&sent, Path::new(r"\\?\UNC\fileserver\erp\sub\b.p"));
        assert_eq!(
            map.uri_for_path(Path::new(r"\\fileserver\erp\sub\b.p")),
            Some(sent.clone())
        );
        assert_eq!(
            map.uri_for_path(Path::new(r"\\FILESERVER\ERP\SUB\B.P")),
            Some(sent.clone())
        );
        // A neighbour that is not open still goes through the root.
        assert_eq!(
            spelled(&map, r"\\fileserver\erp\sub\c.p"),
            "file:///z%3A/sub/c.p"
        );

        map.close(&sent);
        assert_eq!(
            spelled(&map, r"\\fileserver\erp\sub\b.p"),
            "file:///z%3A/sub/b.p"
        );
    }

    #[test]
    fn a_map_with_no_root_uses_the_windows_rules_for_every_path() {
        let map = ClientUriMap::with_windows_rules(true);
        assert_eq!(spelled(&map, r"\\?\C:\work\a.p"), "file:///c%3A/work/a.p");
        assert_eq!(
            spelled(&map, r"\\?\UNC\fileserver\erp\a.p"),
            "file://fileserver/erp/a.p"
        );
    }

    #[test]
    fn a_non_file_root_is_not_recorded() {
        let map = ClientUriMap::with_windows_rules(true);
        map.set_root(Path::new(r"\\fileserver\erp"), &uri("untitled:Untitled-1"));
        assert_eq!(
            spelled(&map, r"\\fileserver\erp\a.p"),
            "file://fileserver/erp/a.p"
        );
    }

    #[test]
    fn the_unix_map_does_nothing() {
        let map = ClientUriMap::with_windows_rules(false);
        map.set_root(Path::new("/data/proj"), &uri("file:///home/dev/proj"));
        map.open(
            &uri("file:///home/dev/proj/a.p"),
            Path::new("/data/proj/a.p"),
        );
        assert_eq!(spelled(&map, "/data/proj/a.p"), "file:///data/proj/a.p");
        assert_eq!(spelled(&map, "/data/proj/b.p"), "file:///data/proj/b.p");
    }
}
