//! What differs between a session on Unix and one on Windows.
//!
//! The rules are plain functions of a [`Platform`], so the tests of the
//! Windows rules run on every system.

/// The kind of system that the session runs on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Platform {
    Unix,
    Windows,
}

impl Platform {
    /// The system that this binary runs on.
    pub const HOST: Platform = if cfg!(windows) {
        Platform::Windows
    } else {
        Platform::Unix
    };

    pub fn is_windows(self) -> bool {
        self == Platform::Windows
    }

    /// The separator of the entries of a PROPATH. The Windows AVM takes a
    /// comma, and reads a colon as part of a drive name.
    pub fn separator(self) -> &'static str {
        match self {
            Platform::Unix => ":",
            Platform::Windows => ",",
        }
    }

    /// The entries of the PROPATH `text`, with no empty entry.
    pub fn split_propath(self, text: &str) -> Vec<String> {
        text.split(self.separator())
            .filter(|entry| !entry.is_empty())
            .map(str::to_string)
            .collect()
    }

    /// Whether `program` names a file with a directory part.
    pub fn has_directory(self, program: &str) -> bool {
        match self {
            Platform::Unix => program.contains('/'),
            Platform::Windows => program.contains(['/', '\\']),
        }
    }
}

impl Default for Platform {
    fn default() -> Self {
        Platform::HOST
    }
}

/// The name of a program file without its directory and, on Windows, without
/// its `.exe`, in lower case: the word that tells which client a command
/// starts.
pub fn program_stem(program: &str) -> String {
    let name = program.rsplit(['/', '\\']).next().unwrap_or(program);
    let lower = name.to_ascii_lowercase();
    lower.strip_suffix(".exe").unwrap_or(&lower).to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn windows_separates_the_propath_with_a_comma_and_unix_with_a_colon() {
        assert_eq!(Platform::Windows.separator(), ",");
        assert_eq!(Platform::Unix.separator(), ":");
        assert_eq!(
            Platform::Windows.split_propath(r"C:\w\src,,C:\Progress\OpenEdge"),
            [r"C:\w\src", r"C:\Progress\OpenEdge"]
        );
        assert_eq!(
            Platform::Unix.split_propath("/w/src::/opt"),
            ["/w/src", "/opt"]
        );
    }

    #[test]
    fn a_drive_colon_is_no_separator_on_windows() {
        assert_eq!(Platform::Windows.split_propath(r"C:\w"), [r"C:\w"]);
    }

    #[test]
    fn the_stem_ignores_the_directory_the_case_and_the_exe() {
        assert_eq!(
            program_stem(r"C:\Progress\OpenEdge\bin\_Progres.EXE"),
            "_progres"
        );
        assert_eq!(program_stem("/opt/dlc/bin/_progres"), "_progres");
        assert_eq!(program_stem("prowin.exe"), "prowin");
        assert_eq!(program_stem("docker"), "docker");
    }

    #[test]
    fn a_directory_part_is_a_slash_and_on_windows_a_backslash() {
        assert!(Platform::Unix.has_directory("bin/x"));
        assert!(!Platform::Unix.has_directory(r"bin\x"));
        assert!(Platform::Windows.has_directory(r"bin\x"));
        assert!(!Platform::Windows.has_directory("x.exe"));
    }
}
