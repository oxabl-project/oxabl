//! The text of a path that an AVM or the debug adapter gives. A Windows AVM writes `\` (also in a
//! path that was given to it with `/`), and its file system ignores the case of ASCII letters, so
//! two texts name one file when they are equal but for the separators and that case. On Unix two
//! texts name one file only when they are equal byte for byte. The tests compare paths with these
//! rules and never with a fragment of the text.

/// Whether `text` starts as a Windows path: a drive letter and a colon, or a share (`\\`).
pub fn is_windows(text: &str) -> bool {
    let bytes = text.as_bytes();
    let drive = bytes.len() >= 2 && bytes[0].is_ascii_alphabetic() && bytes[1] == b':';
    drive || text.starts_with(r"\\")
}

/// Whether `a` and `b` name one file: by the rule of Windows when either is a Windows path, else
/// byte for byte.
pub fn same_file(a: &str, b: &str) -> bool {
    let rule = PathRule {
        windows: is_windows(a) || is_windows(b),
    };
    rule.same(a, b)
}

/// How an AVM names its files: by the rule of its system.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PathRule {
    windows: bool,
}

impl PathRule {
    /// The rule of the AVM that sees its files below `root`.
    pub fn of(root: &str) -> PathRule {
        PathRule {
            windows: is_windows(root),
        }
    }

    pub fn is_windows(self) -> bool {
        self.windows
    }

    /// The text by which two names of one file are equal: on Windows with `/` for `\` and in
    /// ASCII lower case, on Unix the text itself.
    pub fn key(self, path: &str) -> String {
        match self.windows {
            true => path.replace('\\', "/").to_ascii_lowercase(),
            false => path.to_string(),
        }
    }

    pub fn same(self, a: &str, b: &str) -> bool {
        self.key(a) == self.key(b)
    }

    /// The keys of `paths`, in order.
    pub fn keys<S: AsRef<str>>(self, paths: &[S]) -> Vec<String> {
        paths.iter().map(|path| self.key(path.as_ref())).collect()
    }

    /// The key of `path` relative to the directory `root`, or `None` when it is not below it.
    pub fn below(self, path: &str, root: &str) -> Option<String> {
        let root = self.key(root);
        let root = root.trim_end_matches('/');
        self.key(path)
            .strip_prefix(root)
            .and_then(|rest| rest.strip_prefix('/'))
            .map(String::from)
    }

    /// Whether `text` is an absolute path of this system.
    pub fn is_absolute(self, text: &str) -> bool {
        match self.windows {
            true => {
                let bytes = text.as_bytes();
                (is_windows(text) && bytes.get(2).is_some_and(|b| *b == b'\\' || *b == b'/'))
                    || text.starts_with(r"\\")
            }
            false => text.starts_with('/'),
        }
    }

    /// Whether `text` ends with a separator of this system.
    pub fn ends_with_separator(self, text: &str) -> bool {
        text.ends_with('/') || (self.windows && text.ends_with('\\'))
    }
}
