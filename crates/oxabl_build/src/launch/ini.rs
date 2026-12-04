//! The ini file that gives a Windows OpenEdge client its PROPATH.
//!
//! `_progres.exe` and `prowin.exe` on Windows read their PROPATH from the
//! registry and ignore the `PROPATH` variable. With `-basekey INI -ininame
//! <file>` they read the file instead. The graphical client reads the
//! `[Startup]` section and the character and batch client reads
//! `[WinChar Startup]`, so the file holds both.

use std::fs;
use std::path::{Path, PathBuf};

use super::platform::Platform;
use crate::error::BuildError;

/// The directory below the state directory that holds the files.
const DIRECTORY: &str = "run";

/// The ini file of one PROPATH.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Ini {
    path: PathBuf,
    /// The path as the word of the command.
    path_text: String,
    text: String,
}

/// The text of the file for the PROPATH `entries`. Lines end with CR LF, as
/// Windows ini files do.
pub fn text(entries: &[String]) -> String {
    let propath = entries.join(Platform::Windows.separator());
    format!("[Startup]\r\nPROPATH={propath}\r\n[WinChar Startup]\r\nPROPATH={propath}\r\n")
}

/// The file that a session on `platform` needs for `entries`, or `None` where
/// the `PROPATH` variable is enough (Unix) or there is no PROPATH to give.
/// Nothing is written.
pub fn planned(state_dir: &Path, entries: &[String], platform: Platform) -> Option<Ini> {
    if !platform.is_windows() || entries.is_empty() {
        return None;
    }
    let text = text(entries);
    let hash = blake3::hash(text.as_bytes()).to_hex();
    let path = state_dir
        .join(DIRECTORY)
        .join(format!("oxabl-run-{}.ini", &hash.as_str()[..16]));
    Some(Ini {
        path_text: path.to_string_lossy().into_owned(),
        path,
        text,
    })
}

impl Ini {
    pub fn path_text(&self) -> &str {
        &self.path_text
    }

    /// Writes the file unless it holds this text already. The name holds the
    /// hash of the text, so a file of that name that holds other text is a
    /// damaged one and is replaced. The text goes to a file of its own first
    /// and is renamed over the name, so a client that starts at the same time
    /// never reads half of it.
    pub fn write(&self) -> Result<(), BuildError> {
        if fs::read(&self.path).is_ok_and(|held| held == self.text.as_bytes()) {
            return Ok(());
        }
        let failed = |what: &str, error: std::io::Error| {
            BuildError::Infrastructure(format!("{what} {}: {error}", self.path.display()))
        };
        let directory = self.path.parent().unwrap_or(Path::new("."));
        fs::create_dir_all(directory)
            .map_err(|error| failed("cannot make the directory of", error))?;
        let staging = self
            .path
            .with_extension(format!("{}.tmp", std::process::id()));
        fs::write(&staging, self.text.as_bytes()).map_err(|error| failed("cannot write", error))?;
        match crate::files::rename_replacing(&staging, &self.path) {
            Ok(()) => Ok(()),
            // A second run that writes the same text may hold the file open.
            Err(_) if fs::read(&self.path).is_ok_and(|held| held == self.text.as_bytes()) => {
                drop(fs::remove_file(&staging));
                Ok(())
            }
            Err(error) => {
                drop(fs::remove_file(&staging));
                Err(failed("cannot write", error))
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entries() -> Vec<String> {
        vec![
            r"C:\w\src".to_string(),
            r"C:\Progress\OpenEdge\src".to_string(),
        ]
    }

    #[test]
    fn the_text_gives_both_sections_the_comma_separated_propath() {
        assert_eq!(
            text(&entries()),
            "[Startup]\r\nPROPATH=C:\\w\\src,C:\\Progress\\OpenEdge\\src\r\n[WinChar Startup]\r\nPROPATH=C:\\w\\src,C:\\Progress\\OpenEdge\\src\r\n"
        );
    }

    #[test]
    fn unix_needs_no_file_and_an_empty_propath_gives_none() {
        let state = Path::new("state");
        assert_eq!(planned(state, &entries(), Platform::Unix), None);
        assert_eq!(planned(state, &[], Platform::Windows), None);
    }

    #[test]
    fn the_name_follows_the_text() {
        let state = Path::new("state");
        let one = planned(state, &entries(), Platform::Windows).unwrap();
        let again = planned(state, &entries(), Platform::Windows).unwrap();
        let other = planned(state, &entries()[..1], Platform::Windows).unwrap();
        assert_eq!(one, again);
        assert_ne!(one.path_text(), other.path_text());
        assert!(one.path.starts_with(state.join("run")));
        assert!(one.path_text().ends_with(".ini"));
    }

    #[test]
    fn a_file_is_written_once_and_a_damaged_one_is_replaced() {
        let state = tempfile::tempdir().unwrap();
        let ini = planned(state.path(), &entries(), Platform::Windows).unwrap();
        ini.write().unwrap();
        assert_eq!(fs::read_to_string(&ini.path).unwrap(), ini.text);
        fs::write(&ini.path, "damaged").unwrap();
        ini.write().unwrap();
        assert_eq!(fs::read_to_string(&ini.path).unwrap(), ini.text);
        let names: Vec<_> = fs::read_dir(state.path().join("run"))
            .unwrap()
            .map(|entry| entry.unwrap().file_name())
            .collect();
        assert_eq!(names.len(), 1, "no staging file is left: {names:?}");
    }
}
