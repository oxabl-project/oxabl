//! `[workspace.lint.security]` in the form the rules read.

use std::path::{Component, Path, PathBuf};

use crate::lint_severity::{compile_patterns, selects_parts};

/// What the workspace allows the rules of the `security` group.
///
/// Every list of files is a list of globs relative to the directory that holds
/// `oxabl.toml`, with the syntax of `[[workspace.lint.overrides]]`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SecurityPolicy {
    root: PathBuf,
    disable_triggers: Vec<glob::Pattern>,
}

impl SecurityPolicy {
    /// A policy that allows nothing, with patterns anchored at `root`.
    pub fn new(root: &Path) -> Self {
        SecurityPolicy {
            root: root.to_path_buf(),
            disable_triggers: Vec::new(),
        }
    }

    /// Whether the policy allows nothing.
    pub fn is_empty(&self) -> bool {
        self.disable_triggers.is_empty()
    }

    /// Allow the files that `patterns` name to disable triggers. Returns the
    /// patterns that are not valid globs, each with the reason.
    pub fn allow_disable_triggers(&mut self, patterns: &[String]) -> Vec<(String, String)> {
        let (compiled, rejected) = compile_patterns(patterns);
        self.disable_triggers.extend(compiled);
        rejected
    }

    /// Whether `file` may disable triggers. A source with no file, and a file
    /// outside the workspace, may not.
    pub fn may_disable_triggers(&self, file: Option<&Path>) -> bool {
        file.is_some_and(|file| self.selects(&self.disable_triggers, file))
    }

    fn selects(&self, patterns: &[glob::Pattern], file: &Path) -> bool {
        let Ok(relative) = file.strip_prefix(&self.root) else {
            return false;
        };
        // An include path can hold `..`. Resolve it here, or `a/../b/x.i`
        // would be judged as a file of `a`.
        let mut parts = Vec::new();
        for component in relative.components() {
            match component {
                Component::Normal(name) => match name.to_str() {
                    Some(name) => parts.push(name),
                    None => return false,
                },
                Component::ParentDir if parts.pop().is_none() => return false,
                _ => {}
            }
        }
        selects_parts(patterns, &parts)
    }
}
