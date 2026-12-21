//! The file names of compiler messages in a cache set.
//!
//! The compiler names a file below the worker's `$DLC` or in one of its
//! libraries by the worker's own absolute path. A set that another machine
//! fetches must not name this machine's directories, so the set holds the
//! canonical form (`$DLC/...`, `$LIB:<name>...`, as the compile key spells
//! them) and the build that reads it gives back the paths of its own worker.

use std::borrow::Cow;
use std::collections::BTreeMap;

use crate::paths::windows;
use crate::worker::compile::CompilerMessage;

const DLC: &str = "$DLC";
const LIBRARY: &str = "$LIB:";

/// Where the worker's `$DLC` and its libraries are.
#[derive(Debug, Clone, Default)]
pub struct MessageNames {
    /// The worker's `$DLC`, without a trailing separator; empty when unknown.
    dlc: String,
    /// `(name, worker path)` of each `[build.libraries]` entry.
    libraries: Vec<(String, String)>,
}

impl MessageNames {
    pub fn new(worker_dlc: &str, libraries: &BTreeMap<String, String>) -> Self {
        MessageNames {
            dlc: windows::trim_separators(worker_dlc).to_string(),
            libraries: libraries
                .iter()
                .map(|(name, path)| (name.clone(), path.clone()))
                .collect(),
        }
    }

    /// `file` with a worker path below `$DLC` or a library made canonical.
    /// Every other name stays as it is.
    pub fn canonical<'a>(&self, file: &'a str) -> Cow<'a, str> {
        if !self.dlc.is_empty()
            && let Some(rest) = windows::below(file, &self.dlc)
        {
            return Cow::Owned(format!("{DLC}/{rest}"));
        }
        for (name, path) in &self.libraries {
            if let Some(rest) = file.strip_prefix(path.as_str())
                && (rest.is_empty() || rest.starts_with(['<', '/']))
            {
                return Cow::Owned(format!("{LIBRARY}{name}{rest}"));
            }
        }
        Cow::Borrowed(file)
    }

    /// The inverse of [`MessageNames::canonical`] for the worker of this
    /// build. A canonical name that this build does not know stays.
    pub fn local<'a>(&self, file: &'a str) -> Cow<'a, str> {
        if let Some(rest) = file.strip_prefix("$DLC/")
            && !self.dlc.is_empty()
        {
            let dlc = windows::worker_name(&self.dlc, windows::is_windows_path(&self.dlc));
            return Cow::Owned(format!("{dlc}/{rest}"));
        }
        if let Some(named) = file.strip_prefix(LIBRARY) {
            for (name, path) in &self.libraries {
                if let Some(rest) = named.strip_prefix(name.as_str())
                    && (rest.is_empty() || rest.starts_with(['<', '/']))
                {
                    return Cow::Owned(format!("{path}{rest}"));
                }
            }
        }
        Cow::Borrowed(file)
    }

    /// `messages` with each file made canonical.
    pub fn canonical_set(&self, messages: &[CompilerMessage]) -> Vec<CompilerMessage> {
        self.map(messages, Self::canonical)
    }

    /// `messages` with each canonical file turned into a worker path.
    pub fn local_set(&self, messages: Vec<CompilerMessage>) -> Vec<CompilerMessage> {
        self.map(&messages, Self::local)
    }

    fn map(
        &self,
        messages: &[CompilerMessage],
        rename: for<'a> fn(&Self, &'a str) -> Cow<'a, str>,
    ) -> Vec<CompilerMessage> {
        messages
            .iter()
            .map(|message| CompilerMessage {
                file: rename(self, &message.file).into_owned(),
                ..message.clone()
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn names(dlc: &str) -> MessageNames {
        let libraries = BTreeMap::from([("acme".to_string(), "/opt/acme/acme.pl".to_string())]);
        MessageNames::new(dlc, &libraries)
    }

    #[test]
    fn a_file_below_dlc_or_a_library_has_a_form_that_names_no_directory_of_the_machine() {
        let names = names("/psc/dlc/");
        for (worker, canonical) in [
            ("/psc/dlc/src/adm2/browser.i", "$DLC/src/adm2/browser.i"),
            ("/opt/acme/acme.pl<<a/b.p>>", "$LIB:acme<<a/b.p>>"),
            ("src/ar/post.p", "src/ar/post.p"),
            ("/psc/dlcx/a.i", "/psc/dlcx/a.i"),
            ("/opt/acme/acme.plx", "/opt/acme/acme.plx"),
        ] {
            assert_eq!(names.canonical(worker), canonical);
            assert_eq!(names.local(canonical), worker);
        }
    }

    #[test]
    fn another_machine_gives_the_set_the_paths_of_its_own_worker() {
        let there = names("/psc/dlc");
        let here = names("/opt/openedge");
        let kept = there.canonical("/psc/dlc/src/x.i");
        assert_eq!(here.local(&kept), "/opt/openedge/src/x.i");
    }

    #[test]
    fn a_windows_worker_is_compared_as_a_windows_path() {
        let names = names("C:/Progress/OpenEdge");
        assert_eq!(
            names.canonical("c:/progress/openedge/src/x.i"),
            "$DLC/src/x.i"
        );
        assert_eq!(names.local("$DLC/src/x.i"), "C:/Progress/OpenEdge/src/x.i");
    }

    #[test]
    fn an_unknown_dlc_changes_nothing() {
        let names = names("");
        assert_eq!(names.canonical("/psc/dlc/x.i"), "/psc/dlc/x.i");
        assert_eq!(names.local("$DLC/x.i"), "$DLC/x.i");
    }
}
