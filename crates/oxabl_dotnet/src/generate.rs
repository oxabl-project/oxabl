//! Build a [`DotnetCatalog`] from assembly files: the references of an
//! `assemblies.xml`, the `.dll` files of some directories, or both.

use std::collections::HashMap;
use std::fs::File;
use std::io::Read;
use std::path::{Path, PathBuf};

use crate::assemblies_xml::{
    AssemblyReference, read_assemblies_xml, windows_framework_dirs, windows_gac_dirs,
};
use crate::assembly::{leave_out_hidden_interfaces, read_assembly};
use crate::catalog::{DotnetCatalog, DotnetType};
use crate::error::CatalogError;

/// The largest assembly file that is read.
pub const MAX_ASSEMBLY_BYTES: u64 = 256 * 1024 * 1024;
/// The most `.dll` files one build reads.
pub const MAX_ASSEMBLY_FILES: usize = 8192;
/// The deepest directory the walk of an assembly directory enters.
pub const MAX_WALK_DEPTH: usize = 8;
/// The most directory entries the walk reads in all.
pub const MAX_WALK_ENTRIES: usize = 1 << 20;

const _: () = assert!(MAX_ASSEMBLY_BYTES <= 1 << 31);

/// A file that was found and not read, and why.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SkippedFile {
    pub path: PathBuf,
    pub reason: String,
}

/// What a build produced, and what it could not use.
#[derive(Debug)]
pub struct CatalogReport {
    pub catalog: DotnetCatalog,
    /// References that no search directory supplies a file for.
    pub missing: Vec<String>,
    /// Files that are not managed assemblies or could not be read.
    pub skipped: Vec<SkippedFile>,
}

/// Build the catalog of the assemblies `assemblies_xml` lists, found in
/// `assembly_dirs`. With no `assemblies.xml`, every `.dll` below
/// `assembly_dirs` is read. See [`generate_catalog_with_report`].
pub fn generate_catalog(
    assemblies_xml: Option<&Path>,
    assembly_dirs: &[PathBuf],
) -> Result<DotnetCatalog, CatalogError> {
    generate_catalog_with_report(assemblies_xml, assembly_dirs).map(|report| report.catalog)
}

/// [`generate_catalog`], with the references and files it could not use.
///
/// With an `assemblies.xml`, only the assemblies it names are read. A name is
/// looked for as `<name>.dll` (ignoring case) in the directory of the XML
/// file, then in `assembly_dirs` in order, then, on Windows, in the framework
/// and global assembly cache directories. With no `assemblies.xml`, every
/// `.dll` below `assembly_dirs` is read, in path order.
///
/// The result is the same for the same files whatever order the directories
/// list them in: types are sorted, and a type that two assemblies declare comes
/// from the assembly with the smaller name.
pub fn generate_catalog_with_report(
    assemblies_xml: Option<&Path>,
    assembly_dirs: &[PathBuf],
) -> Result<CatalogReport, CatalogError> {
    let mut missing = Vec::new();
    let files = match assemblies_xml {
        Some(xml) => {
            let references = read_assemblies_xml(xml)?;
            let mut dirs: Vec<PathBuf> = Vec::new();
            if let Some(parent) = xml.parent() {
                dirs.push(parent.to_path_buf());
            }
            dirs.extend(assembly_dirs.iter().cloned());
            dirs.extend(system_dirs());
            resolve_references(&references, &dirs, &mut missing)
        }
        None => walk_assembly_files(assembly_dirs),
    };
    let mut skipped = Vec::new();
    let mut assemblies = Vec::new();
    for path in files.into_iter().take(MAX_ASSEMBLY_FILES) {
        match read_file(&path)
            .and_then(|bytes| read_assembly(&bytes).map_err(|error| error.to_string()))
        {
            Ok(assembly) => assemblies.push(assembly),
            Err(reason) => skipped.push(SkippedFile { path, reason }),
        }
    }
    leave_out_hidden_interfaces(&mut assemblies);
    let mut names = Vec::new();
    let mut types: Vec<DotnetType> = Vec::new();
    for assembly in assemblies {
        names.push(assembly.name);
        types.extend(assembly.types);
    }
    missing.sort();
    missing.dedup();
    Ok(CatalogReport {
        catalog: DotnetCatalog::new(names, types)?,
        missing,
        skipped,
    })
}

/// The framework directories of this machine; none off Windows.
fn system_dirs() -> Vec<PathBuf> {
    if !cfg!(windows) {
        return Vec::new();
    }
    let root =
        std::env::var_os("SystemRoot").map_or_else(|| PathBuf::from("C:\\Windows"), PathBuf::from);
    let files = std::env::var_os("ProgramFiles(x86)")
        .map_or_else(|| PathBuf::from("C:\\Program Files (x86)"), PathBuf::from);
    windows_framework_dirs(&root, &files)
}

fn read_file(path: &Path) -> Result<Vec<u8>, String> {
    let file = File::open(path).map_err(|error| error.to_string())?;
    let mut bytes = Vec::new();
    // One byte past the limit tells a file at the limit from one over it.
    file.take(MAX_ASSEMBLY_BYTES + 1)
        .read_to_end(&mut bytes)
        .map_err(|error| error.to_string())?;
    if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > MAX_ASSEMBLY_BYTES {
        return Err(format!("larger than {MAX_ASSEMBLY_BYTES} bytes"));
    }
    Ok(bytes)
}

/// The file for each reference, in the order of the references; the names of
/// those with no file go to `missing`.
fn resolve_references(
    references: &[AssemblyReference],
    dirs: &[PathBuf],
    missing: &mut Vec<String>,
) -> Vec<PathBuf> {
    let mut listings: HashMap<PathBuf, HashMap<String, PathBuf>> = HashMap::new();
    let mut files = Vec::new();
    for reference in references {
        let wanted = format!("{}.dll", reference.name).to_ascii_lowercase();
        let found = dirs
            .iter()
            .find_map(|dir| {
                listings
                    .entry(dir.clone())
                    .or_insert_with(|| list_dlls(dir))
                    .get(&wanted)
                    .cloned()
            })
            .or_else(|| gac_file(&reference.name, &wanted));
        match found {
            Some(path) if !files.contains(&path) => files.push(path),
            Some(_) => {}
            None => missing.push(reference.name.clone()),
        }
    }
    files
}

/// The `.dll` files directly in `dir`, by lower-case file name.
fn list_dlls(dir: &Path) -> HashMap<String, PathBuf> {
    let mut found = HashMap::new();
    let Ok(entries) = std::fs::read_dir(dir) else {
        return found;
    };
    for entry in entries.filter_map(Result::ok).take(MAX_WALK_ENTRIES) {
        let name = entry.file_name().to_string_lossy().to_ascii_lowercase();
        if name.ends_with(".dll") && entry.path().is_file() {
            found.entry(name).or_insert_with(|| entry.path());
        }
    }
    found
}

fn gac_file(name: &str, wanted: &str) -> Option<PathBuf> {
    if !cfg!(windows) {
        return None;
    }
    let root =
        std::env::var_os("SystemRoot").map_or_else(|| PathBuf::from("C:\\Windows"), PathBuf::from);
    windows_gac_dirs(&root, name)
        .into_iter()
        .find_map(|dir| list_dlls(&dir).get(wanted).cloned())
}

/// Every `.dll` below `dirs`, in path order, each once. A symbolic link to a
/// directory is not entered, so a link cycle cannot hold the walk.
fn walk_assembly_files(dirs: &[PathBuf]) -> Vec<PathBuf> {
    let mut found = Vec::new();
    let mut budget = MAX_WALK_ENTRIES;
    for dir in dirs {
        walk(dir, 0, &mut budget, &mut found);
    }
    found.sort();
    found.dedup();
    found
}

fn walk(dir: &Path, depth: usize, budget: &mut usize, found: &mut Vec<PathBuf>) {
    assert!(depth <= MAX_WALK_DEPTH);
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    let mut paths: Vec<(PathBuf, std::fs::FileType)> = Vec::new();
    for entry in entries.filter_map(Result::ok) {
        if *budget == 0 {
            return;
        }
        *budget -= 1;
        if let Ok(kind) = entry.file_type() {
            paths.push((entry.path(), kind));
        }
    }
    paths.sort_by(|a, b| a.0.cmp(&b.0));
    for (path, kind) in paths {
        let is_dll = path
            .extension()
            .is_some_and(|ext| ext.eq_ignore_ascii_case("dll"));
        if kind.is_dir() && depth < MAX_WALK_DEPTH {
            walk(&path, depth + 1, budget, found);
        } else if is_dll && (kind.is_file() || path.is_file()) {
            found.push(path);
        }
    }
}
