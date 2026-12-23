//! A catalog of .NET types, read from ECMA-335 assemblies in safe Rust.
//!
//! ABL code for the .NET GUI uses .NET classes (`System.Windows.Forms.Form`,
//! `System.Text.StringBuilder`, vendor controls). This crate answers what those
//! classes and their members are, with no .NET runtime and no OpenEdge
//! installation:
//!
//! - [`read_assembly`] reads the PE32 or PE32+ file and its CLI metadata and
//!   gives the public types and public members of one assembly.
//! - [`parse_assemblies_xml`] reads the `assemblies.xml` file of an OpenEdge
//!   project.
//! - [`generate_catalog`] reads the assemblies it names, or every `.dll` of
//!   some directories, into a [`DotnetCatalog`].
//! - [`DotnetCatalog`] is the sorted, serializable table, with the lookups that
//!   resolution, completion and hover use.
//!
//! The reader never panics on bad input and holds no `unsafe`. Every count in a
//! file is bounded by a constant of this crate and by the bytes that exist, so
//! a damaged or hostile assembly costs an error, not memory or time.

mod assemblies_xml;
mod assembly;
mod bytes;
mod catalog;
mod error;
mod generate;
mod metadata;
mod pe;
mod schema;
mod signature;
#[cfg(any(test, feature = "test-support"))]
pub mod synth;

pub use assemblies_xml::{
    AssemblyReference, MAX_REFERENCES, MAX_XML_BYTES, parse_assemblies_xml, read_assemblies_xml,
    windows_framework_dirs, windows_gac_dirs,
};
pub use assembly::{Assembly, MAX_NESTING_DEPTH, read_assembly};
pub use catalog::{
    CATALOG_VERSION, DotnetCatalog, DotnetMember, DotnetMemberKind, DotnetParam, DotnetType,
    DotnetTypeId, DotnetTypeKind, Hierarchy, HierarchyMember, MAX_CATALOG_FILE_BYTES,
    MAX_CATALOG_TYPES, MAX_HIERARCHY_DEPTH, MAX_HIERARCHY_TYPES, MAX_MEMBERS_PER_TYPE, ParamMode,
};
pub use error::{CatalogError, MetadataError};
pub use generate::{
    CatalogReport, MAX_ASSEMBLY_BYTES, MAX_ASSEMBLY_FILES, SkippedFile, generate_catalog,
    generate_catalog_with_report,
};
pub use metadata::{MAX_STREAMS, MAX_STRING_BYTES, MAX_TABLE_ROWS};
pub use pe::MAX_SECTIONS;

use std::path::Path;

impl DotnetCatalog {
    /// Read a catalog from a JSON file, refusing one larger than
    /// [`MAX_CATALOG_FILE_BYTES`].
    pub fn from_path(path: &Path) -> Result<Self, CatalogError> {
        Self::from_json(&Self::read_text(path)?)
    }

    /// The text of the file at `path`, with the limit of [`from_path`](Self::from_path),
    /// for a caller that also needs the bytes that it parsed.
    pub fn read_text(path: &Path) -> Result<String, CatalogError> {
        let io = |source| CatalogError::Io {
            path: path.to_path_buf(),
            source,
        };
        let len = std::fs::metadata(path).map_err(io)?.len();
        if len > MAX_CATALOG_FILE_BYTES {
            return Err(CatalogError::TooLarge {
                path: path.to_path_buf(),
                limit_bytes: MAX_CATALOG_FILE_BYTES,
            });
        }
        std::fs::read_to_string(path).map_err(io)
    }
}

#[cfg(test)]
mod tests;
