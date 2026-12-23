//! `[workspace.lint.security]` in the form the rules read.

use std::path::{Component, Path, PathBuf};

use crate::lint_severity::{MATCH_OPTIONS, compile_patterns, selects_parts};

/// What the workspace allows the rules of the `security` group.
///
/// Every list of files is a list of globs relative to the directory that holds
/// `oxabl.toml`, with the syntax of `[[workspace.lint.overrides]]`.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct SecurityPolicy {
    root: PathBuf,
    disable_triggers: Vec<glob::Pattern>,
    writers: Vec<Writers>,
}

/// One entry of `[workspace.lint.security.writers]`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Writers {
    /// The table name or table pattern as written.
    key: String,
    /// The key is `database.table`.
    qualified: bool,
    /// `None` when the key is a name.
    pattern: Option<glob::Pattern>,
    files: Vec<glob::Pattern>,
}

impl Writers {
    /// Whether the key names `table`, whose database `databases` names.
    fn matches(&self, table: &str, databases: &[&str]) -> bool {
        if !self.qualified {
            return self.matches_name(table);
        }
        databases
            .iter()
            .any(|database| self.matches_name(&format!("{database}.{table}")))
    }

    fn matches_name(&self, name: &str) -> bool {
        match &self.pattern {
            Some(pattern) => pattern.matches_with(name, MATCH_OPTIONS),
            None => self.key.eq_ignore_ascii_case(name),
        }
    }

    /// How closely the entry names the table: a pattern, a name, or a name
    /// with its database.
    fn precedence(&self) -> u8 {
        match (&self.pattern, self.qualified) {
            (Some(_), _) => 0,
            (None, false) => 1,
            (None, true) => 2,
        }
    }
}

/// Why a key `database.table` is reported where the schema has one database.
pub const QUALIFIED_WRITER_KEY: &str = "name the table without its database";

impl SecurityPolicy {
    /// A policy that allows nothing, with patterns anchored at `root`.
    pub fn new(root: &Path) -> Self {
        SecurityPolicy {
            root: root.to_path_buf(),
            disable_triggers: Vec::new(),
            writers: Vec::new(),
        }
    }

    /// Whether the policy allows nothing.
    pub fn is_empty(&self) -> bool {
        self.disable_triggers.is_empty() && self.writers.is_empty()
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

    /// Allow only the files that `files` name to write the tables that `key`
    /// names. An empty list allows no file. Returns the key when it cannot name
    /// a table, and the patterns of `files` that are not valid globs, each with
    /// the reason.
    ///
    /// A key `database.table` names a table only where the schema has two or
    /// more databases. It is kept, and also returned with
    /// [`QUALIFIED_WRITER_KEY`], a report that the caller drops there.
    pub fn allow_writers(&mut self, key: &str, files: &[String]) -> Vec<(String, String)> {
        let name = key.trim();
        let qualified = name.contains('.');
        let pattern = if name.is_empty() {
            return vec![(key.to_string(), "empty table name".to_string())];
        } else if name.contains(['*', '?', '[']) {
            match glob::Pattern::new(name) {
                Ok(pattern) => Some(pattern),
                Err(error) => return vec![(key.to_string(), error.to_string())],
            }
        } else {
            None
        };
        let (files, mut rejected) = compile_patterns(files);
        if qualified {
            rejected.insert(0, (key.to_string(), QUALIFIED_WRITER_KEY.to_string()));
        }
        self.writers.push(Writers {
            key: name.to_string(),
            qualified,
            pattern,
            files,
        });
        rejected
    }

    /// Whether `file` may write `table`, a name with no database. `databases`
    /// holds the names that may qualify it: the logical name of its database
    /// and each alias of it, and nothing where the schema has one database.
    /// `in_schema` says that the schema has the table: without that fact a
    /// pattern selects nothing, and only an entry that names the table applies.
    ///
    /// An entry that names the table replaces the patterns, and one that names
    /// it with its database replaces one that does not. The lists of the
    /// entries that remain are joined. A table with no entry may be written by
    /// every file.
    pub fn may_write(
        &self,
        table: &str,
        databases: &[&str],
        in_schema: bool,
        file: Option<&Path>,
    ) -> bool {
        let covering = || {
            self.writers
                .iter()
                .filter(|w| w.pattern.is_none() || in_schema)
                .filter(|w| w.matches(table, databases))
        };
        let Some(precedence) = covering().map(Writers::precedence).max() else {
            return true;
        };
        file.is_some_and(|file| {
            covering()
                .filter(|w| w.precedence() == precedence)
                .any(|w| self.selects(&w.files, file))
        })
    }

    /// The keys of `writers` that name none of `tables`, each a name with the
    /// names of its database, as [`may_write`](Self::may_write) takes them.
    /// A key with a database is listed only where a table has one.
    pub fn unmatched_writer_keys(&self, tables: &[(&str, &[&str])]) -> Vec<&str> {
        let joined = tables.iter().any(|(_, databases)| !databases.is_empty());
        self.writers
            .iter()
            .filter(|w| joined || !w.qualified)
            .filter(|w| {
                !tables
                    .iter()
                    .any(|(table, databases)| w.matches(table, databases))
            })
            .map(|w| w.key.as_str())
            .collect()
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
