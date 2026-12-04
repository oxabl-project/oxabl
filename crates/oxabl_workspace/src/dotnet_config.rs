//! The `[dotnet]` table of `oxabl.toml`: where the catalog of .NET types comes
//! from.
//!
//! ABL code for the .NET GUI uses classes that live in assemblies, not in
//! source files. oxabl reads a catalog of those types, as JSON, from
//! `catalog`; `oxabl dotnet-catalog` writes that file from the assemblies that
//! `assemblies` (an OpenEdge `assemblies.xml`) and `assembly_dirs` name. With
//! no catalog, `.NET` type names are not judged.

use std::path::PathBuf;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// The `[dotnet]` table. Every path is relative to the directory of
/// `oxabl.toml`.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct DotnetConfig {
    /// A prebuilt catalog of .NET types (JSON, from `oxabl dotnet-catalog`).
    /// When it is set and the file reads, resolution, completion, hover and
    /// the unknown-member check use it. Unset: no `.NET` type is known.
    pub catalog: Option<PathBuf>,

    /// An OpenEdge `assemblies.xml`. `oxabl dotnet-catalog` reads the
    /// assemblies it lists; nothing else reads it.
    pub assemblies: Option<PathBuf>,

    /// Directories that hold the assembly (`.dll`) files that `assemblies`
    /// names, or, with no `assemblies`, every `.dll` below them.
    pub assembly_dirs: Vec<PathBuf>,
}
