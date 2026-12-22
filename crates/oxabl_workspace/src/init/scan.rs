//! Bounded breadth-first project directory scan used when no foreign project
//! file is imported (and for `.df` discovery when a project file omits schemas).

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::path::{Path, PathBuf};

use crate::config::is_logical_name;
use crate::discovery::{is_include_fragment, is_root_file};

use super::host::{Host, ListedKind};
use super::paths::is_usable_scan_path;
use super::{
    Entry, Line, LineKind, Plan, SCAN_DEPTH_MAX, SCAN_DIRECTORIES_MAX, SCAN_DUMP_BYTES_MAX,
    SCAN_ENTRIES_MAX, SCAN_SCHEMA_FILES_KEPT_MAX, SCAN_SCHEMA_FILES_MAX,
    SCAN_SOURCE_DIRECTORIES_MAX,
};

const SCAN_IGNORED: [&str; 5] = ["node_modules", "target", "build", "dist", "out"];

/// Aggregated layout facts from scanning a project directory.
#[derive(Debug, Default)]
pub(crate) struct Scan {
    pub(crate) root_has_sources: bool,
    pub(crate) top_dirs: BTreeMap<String, TopDirFacts>,
    pub(crate) schema_files: Vec<String>,
    pub(crate) truncated: bool,
    pub(crate) depth_cut: bool,
    pub(crate) entries_seen: u32,
    pub(crate) unreadable_dirs: u32,
    pub(crate) skipped_links: u32,
    pub(crate) unusable_names: u32,
}

impl Scan {
    fn is_incomplete(&self) -> bool {
        self.truncated
            || self.depth_cut
            || self.skipped_links > 0
            || self.unreadable_dirs > 0
            || self.unusable_names > 0
    }
}

#[derive(Debug, Default)]
pub(crate) struct TopDirFacts {
    pub(crate) has_roots: bool,
    pub(crate) has_includes: bool,
}

/// Walk `root` breadth-first within the `SCAN_*` bounds.
pub(crate) fn scan(host: &dyn Host, root: &Path) -> Scan {
    let mut result = Scan::default();
    let mut queue: VecDeque<(PathBuf, String, u32)> = VecDeque::new();
    queue.push_back((root.to_path_buf(), String::new(), 0));
    let mut dirs_queued: u32 = 1;

    while let Some((dir_path, rel_prefix, depth)) = queue.pop_front() {
        assert!(depth <= SCAN_DEPTH_MAX);
        if result.entries_seen >= SCAN_ENTRIES_MAX {
            result.truncated = true;
            break;
        }
        let budget = SCAN_ENTRIES_MAX - result.entries_seen;
        let listing = match host.list(&dir_path, budget) {
            Ok(listing) => listing,
            Err(_) => {
                result.unreadable_dirs = result.unreadable_dirs.saturating_add(1);
                continue;
            }
        };
        if listing.truncated {
            result.truncated = true;
        }
        let listed_count = u32::try_from(listing.entries.len()).unwrap_or(u32::MAX);
        result.entries_seen = result.entries_seen.saturating_add(listed_count);
        assert!(result.entries_seen <= SCAN_ENTRIES_MAX);

        let dir_ctx = DirContext {
            dir_path: &dir_path,
            rel_prefix: &rel_prefix,
            depth,
        };
        process_entries(
            &mut result,
            &mut queue,
            &mut dirs_queued,
            &dir_ctx,
            listing.entries,
        );
    }
    result.schema_files.sort();
    result
}

struct DirContext<'a> {
    dir_path: &'a Path,
    rel_prefix: &'a str,
    depth: u32,
}

fn process_entries(
    scan: &mut Scan,
    queue: &mut VecDeque<(PathBuf, String, u32)>,
    dirs_queued: &mut u32,
    dir_ctx: &DirContext<'_>,
    entries: Vec<super::host::Listed>,
) {
    let schema_cap = usize::try_from(SCAN_SCHEMA_FILES_KEPT_MAX).unwrap_or(64);
    for entry in entries {
        match entry.kind {
            ListedKind::Link => {
                scan.skipped_links = scan.skipped_links.saturating_add(1);
            }
            ListedKind::Directory => {
                if should_ignore_dir(&entry.name) {
                    continue;
                }
                if dir_ctx.depth == 0 && !is_usable_scan_path(&entry.name) {
                    scan.unusable_names = scan.unusable_names.saturating_add(1);
                    continue;
                }
                if dir_ctx.depth >= SCAN_DEPTH_MAX {
                    scan.depth_cut = true;
                    continue;
                }
                if *dirs_queued >= SCAN_DIRECTORIES_MAX {
                    scan.truncated = true;
                    continue;
                }
                *dirs_queued = dirs_queued.saturating_add(1);
                let next_rel = join_rel(dir_ctx.rel_prefix, &entry.name);
                queue.push_back((
                    dir_ctx.dir_path.join(&entry.name),
                    next_rel,
                    dir_ctx.depth + 1,
                ));
            }
            ListedKind::File => {
                record_file(scan, dir_ctx.rel_prefix, &entry.name, schema_cap);
            }
            ListedKind::Other => {}
        }
    }
}

fn record_file(scan: &mut Scan, rel_prefix: &str, name: &str, schema_cap: usize) {
    let rel_path = join_rel(rel_prefix, name);
    let path = Path::new(&rel_path);
    if is_schema_file(name) {
        if !is_usable_scan_path(&rel_path) {
            scan.unusable_names = scan.unusable_names.saturating_add(1);
            return;
        }
        if scan.schema_files.len() < schema_cap {
            scan.schema_files.push(rel_path);
        } else {
            scan.truncated = true;
        }
        return;
    }
    let root_file = is_root_file(path);
    let include_file = is_include_fragment(path);
    if !root_file && !include_file {
        return;
    }
    match top_level_component(rel_prefix) {
        None => {
            if root_file {
                scan.root_has_sources = true;
            }
        }
        Some(top) => {
            let facts = scan.top_dirs.entry(top.to_string()).or_default();
            if root_file {
                facts.has_roots = true;
            }
            if include_file {
                facts.has_includes = true;
            }
        }
    }
}

/// Apply the full scan results (sources, include paths, and schema files) to `plan`.
pub(crate) fn apply_full_scan(host: &dyn Host, plan: &mut Plan, dir: &Path, result: &Scan) {
    emit_scan_walk_notes(plan, result);

    let root_dirs: Vec<String> = result
        .top_dirs
        .iter()
        .filter(|(_, facts)| facts.has_roots)
        .map(|(name, _)| name.clone())
        .collect();
    let inc_dirs: Vec<String> = result
        .top_dirs
        .iter()
        .filter(|(_, facts)| facts.has_roots || facts.has_includes)
        .map(|(name, _)| name.clone())
        .collect();

    apply_scanned_directories(plan, result, &root_dirs);
    apply_scanned_include_paths(plan, &inc_dirs);
    apply_schema_scan(host, plan, dir, result, false);

    if !result.root_has_sources && inc_dirs.is_empty() && result.schema_files.is_empty() {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!("no ABL source found below {}", dir.display()),
        });
    }
}

fn apply_scanned_directories(plan: &mut Plan, result: &Scan, root_dirs: &[String]) {
    let max_dirs = usize::try_from(SCAN_SOURCE_DIRECTORIES_MAX).unwrap_or(32);
    if result.root_has_sources || root_dirs.is_empty() {
        return;
    }
    if result.is_incomplete() {
        let reason = incomplete_reason(result);
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "the scan did not read every directory ({reason}); directories is not set"
            ),
        });
        return;
    }
    if root_dirs.len() <= max_dirs {
        for name in root_dirs {
            plan.directories.push(Entry::active(name.clone()));
        }
    } else {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "found {} top-level source directories (limit {}); directories is not set",
                root_dirs.len(),
                SCAN_SOURCE_DIRECTORIES_MAX
            ),
        });
    }
}

fn apply_scanned_include_paths(plan: &mut Plan, inc_dirs: &[String]) {
    let max_dirs = usize::try_from(SCAN_SOURCE_DIRECTORIES_MAX).unwrap_or(32);
    plan.include_paths.push(Entry::active(".".to_string()));
    for name in inc_dirs.iter().take(max_dirs) {
        plan.include_paths.push(Entry::active(name.clone()));
    }
    if inc_dirs.len() > max_dirs {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "found {} top-level directories with ABL files (limit {}); \
                 include_paths keeps the first {}",
                inc_dirs.len(),
                SCAN_SOURCE_DIRECTORIES_MAX,
                SCAN_SOURCE_DIRECTORIES_MAX
            ),
        });
    }
    plan.report.push(Line {
        kind: LineKind::Warning,
        text: "include_paths is a guess from the directory layout; check it".to_string(),
    });
}

fn incomplete_reason(result: &Scan) -> String {
    let mut parts = Vec::new();
    if result.truncated {
        parts.push("entry or directory limit");
    }
    if result.depth_cut {
        parts.push("depth limit");
    }
    if result.skipped_links > 0 {
        parts.push("symbolic links");
    }
    if result.unreadable_dirs > 0 {
        parts.push("unreadable directories");
    }
    if result.unusable_names > 0 {
        parts.push("unusable directory names");
    }
    parts.join(", ")
}

/// Apply only the `.df` schema discovery portion of `result` to `plan`.
pub(crate) fn apply_schema_scan(
    host: &dyn Host,
    plan: &mut Plan,
    dir: &Path,
    result: &Scan,
    emit_walk_notes: bool,
) {
    if emit_walk_notes {
        emit_scan_walk_notes(plan, result);
    }
    if result.schema_files.is_empty() {
        return;
    }
    let max_active = usize::try_from(SCAN_SCHEMA_FILES_MAX).unwrap_or(8);
    let unique_stems = has_unique_stems(&result.schema_files);
    let active = result.schema_files.len() <= max_active && unique_stems;
    for path in &result.schema_files {
        plan.schema_files.push(Entry {
            value: path.clone(),
            active,
            remark: None,
        });
    }
    if active {
        plan.preprocessor.databases_hint = databases_hint(host, dir, &result.schema_files);
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: "schema files were found by name; each must be a full dump of one database"
                .to_string(),
        });
    } else {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "{} .df files found; choose one for each database and remove the '#'",
                result.schema_files.len()
            ),
        });
    }
}

fn emit_scan_walk_notes(plan: &mut Plan, result: &Scan) {
    if result.truncated {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "the scan stopped at {} entries; the result may be incomplete",
                result.entries_seen
            ),
        });
    }
    if result.depth_cut {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!("directories deeper than {SCAN_DEPTH_MAX} levels were not scanned"),
        });
    }
    if result.unreadable_dirs > 0 {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "{} directories could not be read during the scan",
                result.unreadable_dirs
            ),
        });
    }
    if result.unusable_names > 0 {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "{} entries with unusable names were skipped during the scan",
                result.unusable_names
            ),
        });
    }
    if result.skipped_links > 0 {
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "{} symbolic links were not followed during the scan",
                result.skipped_links
            ),
        });
    }
}

fn should_ignore_dir(name: &str) -> bool {
    if name.starts_with('.') {
        return true;
    }
    SCAN_IGNORED
        .iter()
        .any(|ignored| name.eq_ignore_ascii_case(ignored))
}

/// Whether `name` ends with `.df` (ASCII case-insensitive), safe on non-ASCII text.
fn is_schema_file(name: &str) -> bool {
    let bytes = name.as_bytes();
    bytes.len() >= 3 && bytes[bytes.len() - 3..].eq_ignore_ascii_case(b".df")
}

fn join_rel(prefix: &str, name: &str) -> String {
    if prefix.is_empty() {
        name.to_string()
    } else {
        format!("{prefix}/{name}")
    }
}

fn top_level_component(rel_prefix: &str) -> Option<&str> {
    if rel_prefix.is_empty() {
        return None;
    }
    rel_prefix.split('/').next()
}

/// The logical names that two or more dumps give, sorted. `None` when a dump
/// is a delta, which is no database of its own, or cannot be read.
fn databases_hint(host: &dyn Host, dir: &Path, files: &[String]) -> Option<Vec<String>> {
    if files.len() < 2 {
        return None;
    }
    let mut names = Vec::with_capacity(files.len());
    for file in files {
        let stem = Path::new(file).file_stem()?.to_str()?;
        if !is_logical_name(stem) {
            return None;
        }
        names.push(stem.to_string());
    }
    for file in files {
        let bytes = host.read(&dir.join(file), SCAN_DUMP_BYTES_MAX).ok()?;
        if may_be_delta(&bytes) {
            return None;
        }
    }
    names.sort_by_key(|name| name.to_ascii_lowercase());
    Some(names)
}

/// Whether a line of the dump starts an `UPDATE` or `RENAME` statement, or the
/// bytes are of an encoding in which that cannot be seen.
fn may_be_delta(bytes: &[u8]) -> bool {
    if bytes.contains(&0) {
        return true;
    }
    let text = bytes.strip_prefix(b"\xEF\xBB\xBF").unwrap_or(bytes);
    text.split(|&byte| byte == b'\n' || byte == b'\r')
        .any(|line| {
            let word = line
                .trim_ascii_start()
                .split(u8::is_ascii_whitespace)
                .next();
            word.is_some_and(|word| {
                word.eq_ignore_ascii_case(b"UPDATE") || word.eq_ignore_ascii_case(b"RENAME")
            })
        })
}

fn has_unique_stems(files: &[String]) -> bool {
    let mut stems = BTreeSet::new();
    for file in files {
        let Some(stem) = Path::new(file).file_stem().and_then(|value| value.to_str()) else {
            return false;
        };
        if !stems.insert(stem.to_ascii_lowercase()) {
            return false;
        }
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::init::host::test_host::MemoryHost;
    use crate::init::{BuildSuggestion, Environment, Origin, render, verify};

    fn empty_plan() -> Plan {
        Plan {
            origin: Origin::Scan,
            name: "proj".to_string(),
            directories: Vec::new(),
            include_paths: Vec::new(),
            exclude: Vec::new(),
            root_extensions: None,
            encoding: None,
            schema_files: Vec::new(),
            schema_databases: Vec::new(),
            preprocessor: Environment::default(),
            build: BuildSuggestion::default(),
            report: Vec::new(),
        }
    }

    #[test]
    fn scan_layouts_and_non_ascii_names_work_safely() {
        let mut host = MemoryHost::new();
        host.add_file("/p/src/menü.w", b"");
        host.add_file("/p/src/café.p", b"");
        host.add_file("/p/src/文.p", b"");
        host.add_file("/p/src/🦀", b"");
        host.add_file("/p/inc/b.i", b"");
        host.add_file("/p/schema/shop.df", b"");
        host.add_file("/p/.git/x.p", b"");
        host.add_file("/p/node_modules/y.p", b"");
        host.add_file("/p/Build/z.p", b"");
        let res = scan(&host, Path::new("/p"));
        let mut plan = empty_plan();
        apply_full_scan(&host, &mut plan, Path::new("/p"), &res);
        assert_eq!(plan.directories.len(), 1);
        assert_eq!(plan.directories[0].value, "src");
        let incs: Vec<&str> = plan
            .include_paths
            .iter()
            .map(|e| e.value.as_str())
            .collect();
        assert_eq!(incs, [".", "inc", "src"]);
        assert_eq!(plan.schema_files.len(), 1);
        assert!(plan.schema_files[0].active);
        verify(&render(&plan), &plan).unwrap();

        // Duplicate stems and >8 schema files comment out schema entries.
        let mut dup_host = MemoryHost::new();
        dup_host.add_file("/p/a/shop.df", b"");
        dup_host.add_file("/p/b/SHOP.df", b"");
        let res = scan(&dup_host, Path::new("/p"));
        let mut plan = empty_plan();
        apply_full_scan(&dup_host, &mut plan, Path::new("/p"), &res);
        assert!(plan.schema_files.iter().all(|e| !e.active));
        verify(&render(&plan), &plan).unwrap();
    }

    #[test]
    fn incomplete_scans_omit_directories_and_skip_unusable_names() {
        // Depth cut omits `directories` so deep class trees are never hidden.
        let mut depth_host = MemoryHost::new();
        depth_host.add_file("/p/src/a/b/c/d/e/f/Foo.cls", b"");
        depth_host.add_file("/p/tests/t.p", b"");
        let res = scan(&depth_host, Path::new("/p"));
        assert!(res.depth_cut);
        let mut plan = empty_plan();
        apply_full_scan(&depth_host, &mut plan, Path::new("/p"), &res);
        assert!(plan.directories.is_empty());
        verify(&render(&plan), &plan).unwrap();

        // Symlinked directory omits `directories`.
        let mut link_host = MemoryHost::new();
        link_host.add_link("/p/src", "/other/src");
        link_host.add_file("/p/tests/t.p", b"");
        let res = scan(&link_host, Path::new("/p"));
        let mut plan = empty_plan();
        apply_full_scan(&link_host, &mut plan, Path::new("/p"), &res);
        assert_eq!(res.skipped_links, 1);
        assert!(plan.directories.is_empty());

        // Unreadable dir and unusable top-level names ($DLC, $LIB:x, control char, and
        // drive-like names on Unix) never panic or fail verify.
        let mut hostile = MemoryHost::new();
        hostile.add_file("/p/$DLC/a.p", b"");
        hostile.add_file("/p/$LIB:x/a.p", b"");
        hostile.add_file("/p/bad\ndir/a.p", b"");
        hostile.add_file("/p/bad\nschema.df", b"");
        #[cfg(unix)]
        hostile.add_file("/p/c:x/a.p", b"");
        hostile.add_file("/p/ok/a.p", b"");
        hostile.fail_dir("/p/locked");
        let res = scan(&hostile, Path::new("/p"));
        let expected_unusable = if cfg!(unix) { 5 } else { 4 };
        assert_eq!(res.unusable_names, expected_unusable);
        assert_eq!(res.unreadable_dirs, 1);
        let mut plan = empty_plan();
        apply_full_scan(&hostile, &mut plan, Path::new("/p"), &res);
        assert!(plan.directories.is_empty());
        verify(&render(&plan), &plan).unwrap();
    }
}
