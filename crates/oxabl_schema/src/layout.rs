//! What a load of two or more databases is given, and what of it a schema cache
//! keys an entry by (`docs/design/multi-database.md`, "The model").

use std::path::PathBuf;

use oxabl_common::FileId;

use crate::database::DatabaseId;
use crate::schema::Multi;

/// The declared aliases in the order of their names, the one sort of them.
#[inline(never)]
pub(crate) fn sort_aliases(aliases: &mut [(String, DatabaseId)]) {
    aliases.sort_by(|a, b| a.0.cmp(&b.0));
}

/// One schema file of a database.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct DatabaseFile {
    /// The position of the file in the list of all the schema files of the
    /// workspace, plus one. A file of two databases has one id.
    pub id: FileId,
    pub path: PathBuf,
}

/// One database and its schema files, in load order. A database with no file is
/// connected and its content is not known.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct DatabaseFiles {
    /// The logical name, as the configuration writes it.
    pub name: String,
    pub files: Vec<DatabaseFile>,
}

/// The declared aliases: each a name and its database, `DICTDB` among them when
/// it is declared.
pub type DeclaredAliases = [(String, DatabaseId)];

/// What of a layout decides the schema of its files. The default is the layout
/// of one database.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SchemaLayoutKey {
    /// Each database in connection order, and the ids of its files.
    databases: Vec<(String, Vec<FileId>)>,
    /// Sorted by name.
    aliases: Vec<(String, DatabaseId)>,
}

impl SchemaLayoutKey {
    pub fn new(databases: &[DatabaseFiles], aliases: &DeclaredAliases) -> Self {
        let mut aliases = aliases.to_vec();
        sort_aliases(&mut aliases);
        SchemaLayoutKey {
            databases: databases
                .iter()
                .map(|database| {
                    let files = database.files.iter().map(|file| file.id).collect();
                    (database.name.clone(), files)
                })
                .collect(),
            aliases,
        }
    }

    /// The bytes that a cache adds to its key. None for one database, so that
    /// the key of one database is that of its files alone.
    pub fn bytes(&self) -> Vec<u8> {
        let mut out = Vec::new();
        if self.databases.is_empty() {
            return out;
        }
        let number = |out: &mut Vec<u8>, n: usize| out.extend_from_slice(&(n as u64).to_le_bytes());
        let text = |out: &mut Vec<u8>, s: &str| {
            number(out, s.len());
            out.extend_from_slice(s.as_bytes());
        };
        number(&mut out, self.databases.len());
        for (name, files) in &self.databases {
            text(&mut out, name);
            number(&mut out, files.len());
            for file in files {
                number(&mut out, file.raw() as usize);
            }
        }
        number(&mut out, self.aliases.len());
        for (alias, database) in &self.aliases {
            text(&mut out, alias);
            number(&mut out, database.index());
        }
        out
    }

    /// Whether `multi` holds the databases and aliases of this layout. A
    /// database with a file that could not be read does not match.
    pub(crate) fn matches(&self, multi: Option<&Multi>) -> bool {
        let Some(multi) = multi else {
            return self.databases.is_empty();
        };
        self.databases.len() == multi.databases.len()
            && self
                .databases
                .iter()
                .zip(&multi.databases)
                .all(|((name, files), database)| {
                    *name == database.display_name && *files == database.files
                })
            && self.aliases == multi.aliases
    }
}
