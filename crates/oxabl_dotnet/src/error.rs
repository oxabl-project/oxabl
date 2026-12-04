//! The errors of the assembly reader and the catalog builder.

use std::fmt;
use std::path::PathBuf;

/// Why a byte buffer is not an assembly this crate can read.
///
/// Every variant is a fact about the input. The reader never panics on bad
/// bytes: it returns one of these, and a caller treats the assembly as absent.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MetadataError {
    /// The buffer ends before a structure it names. The text says which one.
    Truncated(&'static str),
    /// The DOS header does not start with `MZ`, or `e_lfanew` is out of range.
    BadDosHeader,
    /// The PE signature is not `PE\0\0`.
    BadPeSignature,
    /// The optional header has a magic number that is not PE32 or PE32+.
    BadOptionalHeader,
    /// The file has no CLR runtime header: it is a native image.
    NotManaged,
    /// An RVA points outside every section.
    BadRva(&'static str),
    /// The metadata root does not start with `BSJB`.
    BadMetadataSignature,
    /// A required stream is absent. The text names it.
    MissingStream(&'static str),
    /// The stream directory is malformed. The text says how.
    BadStreams(&'static str),
    /// The tables stream is malformed. The text says how.
    BadTables(&'static str),
    /// A count in the file is larger than the limit of this reader.
    LimitExceeded(&'static str),
    /// The tables stream uses a table this reader does not know, so it cannot
    /// find the size of a row and cannot place the tables that follow.
    UnsupportedTable(u8),
}

impl fmt::Display for MetadataError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Truncated(what) => write!(f, "file ends inside the {what}"),
            Self::BadDosHeader => f.write_str("not a PE file: bad DOS header"),
            Self::BadPeSignature => f.write_str("not a PE file: bad PE signature"),
            Self::BadOptionalHeader => f.write_str("not a PE32 or PE32+ image"),
            Self::NotManaged => f.write_str("not a .NET assembly: no CLR runtime header"),
            Self::BadRva(what) => write!(f, "the RVA of the {what} is outside every section"),
            Self::BadMetadataSignature => f.write_str("bad metadata root signature"),
            Self::MissingStream(name) => write!(f, "metadata has no {name} stream"),
            Self::BadStreams(why) => write!(f, "bad metadata streams: {why}"),
            Self::BadTables(why) => write!(f, "bad metadata tables: {why}"),
            Self::LimitExceeded(what) => write!(f, "limit exceeded: {what}"),
            Self::UnsupportedTable(id) => write!(f, "unsupported metadata table 0x{id:02x}"),
        }
    }
}

impl std::error::Error for MetadataError {}

/// Why a catalog could not be read, written or built.
#[derive(Debug)]
pub enum CatalogError {
    /// A file could not be read.
    Io {
        path: PathBuf,
        source: std::io::Error,
    },
    /// A catalog file is not valid JSON of the catalog schema.
    Json(String),
    /// A catalog file has a schema version this build does not know.
    Version { found: u32 },
    /// A file is larger than the limit of this reader.
    TooLarge { path: PathBuf, limit_bytes: u64 },
    /// An `assemblies.xml` file is malformed.
    Xml(String),
    /// A catalog holds more types or members than the limit.
    Limit(&'static str),
}

impl fmt::Display for CatalogError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io { path, source } => write!(f, "{}: {source}", path.display()),
            Self::Json(why) => write!(f, "bad catalog: {why}"),
            Self::Version { found } => {
                write!(f, "catalog version {found} is not supported (expected 1)")
            }
            Self::TooLarge { path, limit_bytes } => {
                write!(f, "{} is larger than {limit_bytes} bytes", path.display())
            }
            Self::Xml(why) => write!(f, "bad assemblies.xml: {why}"),
            Self::Limit(what) => write!(f, "limit exceeded: {what}"),
        }
    }
}

impl std::error::Error for CatalogError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io { source, .. } => Some(source),
            _ => None,
        }
    }
}
