//! Comment stripper, profile resolver, and translator for Riverside Software's
//! `openedge-project.json` format.

use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

use serde::Deserialize;

use crate::config::{is_logical_name, normalize_root_extensions};
use crate::encoding::SourceEncoding;

use super::host::{Host, Kind, ReadError};
use super::paths::{
    BasePlacement, Dialect, PathClass, classify, is_dlc_path, is_procedure_library,
    push_entry_unique,
};
use super::propath_xml::apply_excludes;
use super::render::toml_string;
use super::runtime::is_proversion;
use super::{
    ALIASES_MAX, BUILD_PATH_ENTRIES_MAX, DB_CONNECTIONS_MAX, Entry, InitError, Line, LineKind,
    PROFILE_DEPTH_MAX, PROFILE_FILE_BYTES_MAX, PROFILES_MAX, Plan, ROOT_EXTENSIONS_MAX,
    apply_build_output_suggestions, format_bounded_list, register_external_library, sanitize_name,
};

const KNOWN_UNMAPPED_TOP_KEYS: [&str; 6] = [
    "groupId",
    "version",
    "defaultProfileDisplayName",
    "commentStyle",
    "noExtensionBehavior",
    "includeFileExtensions",
];

const IGNORED_BUILD_PATH_KEYS: [&str; 3] = ["documentation", "deployment", "gen"];

/// Error returned when a block comment in `openedge-project.json` is unclosed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct CommentError {
    pub(crate) line: u32,
}

impl std::fmt::Display for CommentError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "a comment that starts at line {} does not end",
            self.line
        )
    }
}

/// Replace `//` and `/* ... */` comments outside JSON strings with spaces,
/// preserving exact byte length and `\n` positions so `serde_json` reports
/// accurate line and column numbers.
pub(crate) fn strip_json_comments(input: &str) -> Result<String, CommentError> {
    let bytes = input.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut index: usize = 0;
    let mut line: u32 = 1;
    let mut state = CommentState::Code;

    while index < bytes.len() {
        let before = index;
        index = step_comment_stripper(bytes, index, &mut line, &mut state, &mut out);
        assert!(index > before);
    }

    if let CommentState::BlockComment { start_line } = state {
        return Err(CommentError { line: start_line });
    }
    assert_eq!(out.len(), bytes.len());
    let text = String::from_utf8(out).map_err(|_| CommentError { line })?;
    Ok(text)
}

fn step_comment_stripper(
    bytes: &[u8],
    index: usize,
    line: &mut u32,
    state: &mut CommentState,
    out: &mut Vec<u8>,
) -> usize {
    let byte = bytes[index];
    match *state {
        CommentState::Code => {
            if byte == b'"' {
                out.push(byte);
                *state = CommentState::InString;
                index + 1
            } else if byte == b'/' && bytes.get(index + 1) == Some(&b'/') {
                out.extend_from_slice(b"  ");
                *state = CommentState::LineComment;
                index + 2
            } else if byte == b'/' && bytes.get(index + 1) == Some(&b'*') {
                out.extend_from_slice(b"  ");
                *state = CommentState::BlockComment { start_line: *line };
                index + 2
            } else {
                if byte == b'\n' {
                    *line = line.saturating_add(1);
                }
                out.push(byte);
                index + 1
            }
        }
        CommentState::InString => {
            if byte == b'\\' {
                *state = CommentState::StringEscape;
            } else if byte == b'"' {
                *state = CommentState::Code;
            } else if byte == b'\n' {
                *line = line.saturating_add(1);
            }
            out.push(byte);
            index + 1
        }
        CommentState::StringEscape => {
            if byte == b'\n' {
                *line = line.saturating_add(1);
            }
            out.push(byte);
            *state = CommentState::InString;
            index + 1
        }
        CommentState::LineComment => {
            if byte == b'\n' {
                out.push(b'\n');
                *line = line.saturating_add(1);
                *state = CommentState::Code;
            } else {
                out.push(b' ');
            }
            index + 1
        }
        CommentState::BlockComment { .. } => {
            if byte == b'*' && bytes.get(index + 1) == Some(&b'/') {
                out.extend_from_slice(b"  ");
                *state = CommentState::Code;
                index + 2
            } else if byte == b'\n' {
                out.push(b'\n');
                *line = line.saturating_add(1);
                index + 1
            } else {
                out.push(b' ');
                index + 1
            }
        }
    }
}

#[derive(Clone, Copy)]
enum CommentState {
    Code,
    InString,
    StringEscape,
    LineComment,
    BlockComment { start_line: u32 },
}

#[derive(Deserialize)]
pub(crate) struct ProjectFile {
    #[serde(rename = "artifactId")]
    artifact_id: Option<String>,
    name: Option<String>,
    charset: Option<String>,
    #[serde(rename = "mainFileExtensions")]
    main_file_extensions: Option<Vec<String>>,
    profiles: Option<Vec<Profile>>,
    #[serde(flatten)]
    settings: Settings,
}

#[derive(Deserialize)]
struct Profile {
    name: String,
    inherits: Option<String>,
    value: Settings,
}

#[derive(Deserialize, Default, Clone)]
struct Settings {
    oeversion: Option<String>,
    #[serde(rename = "graphicalMode")]
    graphical_mode: Option<bool>,
    #[serde(rename = "buildDirectory")]
    build_directory: Option<String>,
    preprocessor: Option<Preprocessor>,
    #[serde(rename = "buildPath")]
    build_path: Option<Vec<BuildPathEntry>>,
    /// Kept as raw JSON so a wrongly typed value never leaks secrets in a
    /// `serde_json` error message.
    #[serde(rename = "dbConnections")]
    db_connections: Option<serde_json::Value>,
    #[serde(rename = "numThreads")]
    num_threads: Option<u32>,
    #[serde(rename = "extraParameters")]
    extra_parameters: Option<serde_json::Value>,
    procedures: Option<serde_json::Value>,
    #[serde(flatten)]
    other: BTreeMap<String, serde_json::Value>,
}

#[derive(Deserialize, Clone)]
struct BuildPathEntry {
    #[serde(rename = "type")]
    kind: String,
    path: String,
    build: Option<String>,
    xref: Option<String>,
    includes: Option<String>,
    excludes: Option<String>,
    #[serde(flatten)]
    other: BTreeMap<String, serde_json::Value>,
}

#[derive(Clone)]
struct DbConnection {
    name: Option<String>,
    schema_file: Option<String>,
    aliases: Option<Vec<String>>,
    connect: Option<serde_json::Value>,
}

#[derive(Deserialize, Clone)]
struct Preprocessor {
    opsys: Option<String>,
    #[serde(rename = "windowSystem")]
    window_system: Option<String>,
    proversion: Option<String>,
    #[serde(rename = "batchMode")]
    batch_mode: Option<bool>,
    #[serde(rename = "processArchitecture")]
    process_architecture: Option<u32>,
    #[serde(flatten)]
    other: BTreeMap<String, serde_json::Value>,
}

/// Inputs for translating an `openedge-project.json`.
pub(crate) struct JsonContext<'a> {
    pub(crate) host: &'a dyn Host,
    pub(crate) dir: &'a Path,
    pub(crate) source_path: &'a Path,
    pub(crate) base_dir: &'a Path,
    pub(crate) placement: &'a BasePlacement,
    pub(crate) requested_profile: Option<&'a str>,
}

/// Parse `text` into a [`ProjectFile`], checking collection limits.
pub(crate) fn parse(source_path: &Path, text: &str) -> Result<ProjectFile, InitError> {
    let stripped = text.strip_prefix('\u{FEFF}').unwrap_or(text);
    let clean = strip_json_comments(stripped).map_err(|err| InitError::SourceMalformed {
        path: source_path.to_path_buf(),
        message: err.to_string(),
    })?;
    let file: ProjectFile =
        serde_json::from_str(&clean).map_err(|err| InitError::SourceMalformed {
            path: source_path.to_path_buf(),
            message: err.to_string(),
        })?;
    check_limits(source_path, &file)?;
    Ok(file)
}

fn check_limits(path: &Path, file: &ProjectFile) -> Result<(), InitError> {
    if let Some(exts) = &file.main_file_extensions {
        check_len(path, "mainFileExtensions", exts.len(), ROOT_EXTENSIONS_MAX)?;
    }
    if let Some(profiles) = &file.profiles {
        check_len(path, "profiles", profiles.len(), PROFILES_MAX)?;
        for profile in profiles {
            check_settings_limits(path, &profile.value)?;
        }
    }
    check_settings_limits(path, &file.settings)
}

fn check_settings_limits(path: &Path, settings: &Settings) -> Result<(), InitError> {
    if let Some(entries) = &settings.build_path {
        check_len(path, "buildPath", entries.len(), BUILD_PATH_ENTRIES_MAX)?;
    }
    if let Some(raw_conns) = &settings.db_connections {
        if raw_conns.is_null() {
            return Ok(());
        }
        let Some(items) = raw_conns.as_array() else {
            return Err(InitError::SourceMalformed {
                path: path.to_path_buf(),
                message: "dbConnections must be an array of objects".to_string(),
            });
        };
        check_len(path, "dbConnections", items.len(), DB_CONNECTIONS_MAX)?;
        for (idx, item) in items.iter().enumerate() {
            validate_db_connection_object(path, idx, item)?;
        }
    }
    Ok(())
}

fn validate_db_connection_object(
    path: &Path,
    idx: usize,
    item: &serde_json::Value,
) -> Result<(), InitError> {
    let Some(obj) = item.as_object() else {
        return Err(InitError::SourceMalformed {
            path: path.to_path_buf(),
            message: format!("dbConnections[{idx}] must be an object"),
        });
    };
    for field in ["name", "schemaFile"] {
        if let Some(val) = obj.get(field)
            && !val.is_null()
            && !val.is_string()
        {
            return Err(InitError::SourceMalformed {
                path: path.to_path_buf(),
                message: format!("dbConnections[{idx}].{field} must be a string"),
            });
        }
    }
    if let Some(raw_aliases) = obj.get("aliases")
        && !raw_aliases.is_null()
    {
        let Some(aliases) = raw_aliases.as_array() else {
            return Err(InitError::SourceMalformed {
                path: path.to_path_buf(),
                message: format!("dbConnections[{idx}].aliases must be an array of strings"),
            });
        };
        check_len(path, "aliases", aliases.len(), ALIASES_MAX)?;
        if aliases.iter().any(|entry| !entry.is_string()) {
            return Err(InitError::SourceMalformed {
                path: path.to_path_buf(),
                message: format!("dbConnections[{idx}].aliases must be an array of strings"),
            });
        }
    }
    Ok(())
}

fn check_len(path: &Path, what: &str, len: usize, max: u32) -> Result<(), InitError> {
    let count = u32::try_from(len).unwrap_or(u32::MAX);
    if count > max {
        return Err(InitError::Limit {
            path: path.to_path_buf(),
            what: what.to_string(),
            count,
            max,
        });
    }
    Ok(())
}

/// Result of translating a [`ProjectFile`]: the selected profile name and
/// whether the effective settings omitted `dbConnections` (so schema scanning
/// should run).
#[derive(Debug)]
pub(crate) struct JsonResult {
    pub(crate) profile: String,
    pub(crate) run_schema_scan: bool,
}

/// Translate `file` into `plan`, resolving profiles and recording every
/// imported/skipped/suggested item in `plan.report`.
pub(crate) fn translate(
    ctx: &JsonContext<'_>,
    file: &ProjectFile,
    plan: &mut Plan,
) -> Result<JsonResult, InitError> {
    let profiles = file.profiles.as_deref().unwrap_or(&[]);
    validate_profile_names(profiles)?;
    let selected = select_profile(ctx, profiles, plan)?;
    let chain = resolve_chain(profiles, &selected, plan)?;
    let effective = merge_chain(&file.settings, profiles, &chain);

    apply_top_level(file, plan);
    apply_preprocessor(&effective, plan);
    apply_build_paths(ctx, &effective, plan)?;
    let run_schema_scan = matches!(
        effective.db_connections,
        None | Some(serde_json::Value::Null)
    );
    if let Some(serde_json::Value::Array(items)) = &effective.db_connections {
        let conns = decode_db_connections(items);
        apply_db_connections(ctx, &conns, plan);
    }
    apply_misc_settings(&effective, plan);

    Ok(JsonResult {
        profile: selected,
        run_schema_scan,
    })
}

fn validate_profile_names(profiles: &[Profile]) -> Result<(), InitError> {
    let mut seen = BTreeSet::new();
    for profile in profiles {
        if profile.name.is_empty() {
            return Err(InitError::ProfileNamed {
                name: String::new(),
                problem: "a profile cannot have an empty name".to_string(),
            });
        }
        if profile.name == "default" {
            return Err(InitError::ProfileNamed {
                name: profile.name.clone(),
                problem: "a profile cannot be named \"default\"".to_string(),
            });
        }
        if !seen.insert(profile.name.as_str()) {
            return Err(InitError::ProfileNamed {
                name: profile.name.clone(),
                problem: format!("profile \"{}\" is defined twice", profile.name),
            });
        }
    }
    Ok(())
}

fn available_profiles(profiles: &[Profile]) -> Vec<String> {
    let mut names = Vec::with_capacity(profiles.len() + 1);
    names.push("default".to_string());
    for profile in profiles {
        names.push(profile.name.clone());
    }
    names
}

fn select_profile(
    ctx: &JsonContext<'_>,
    profiles: &[Profile],
    plan: &mut Plan,
) -> Result<String, InitError> {
    if let Some(requested) = ctx.requested_profile {
        if requested == "default" || profiles.iter().any(|p| p.name == requested) {
            return Ok(requested.to_string());
        }
        return Err(InitError::ProfileUnknown {
            name: requested.to_string(),
            available: available_profiles(profiles),
        });
    }
    let vscode_profile = ctx.base_dir.join(".vscode").join("profile.json");
    if ctx.host.kind(&vscode_profile) != Kind::File {
        return Ok("default".to_string());
    }
    if let Some(name) = read_vscode_profile(ctx.host, &vscode_profile) {
        if name == "default" || profiles.iter().any(|p| p.name == name) {
            return Ok(name);
        }
    }
    plan.report.push(Line {
        kind: LineKind::Warning,
        text: ".vscode/profile.json names no profile of the project; using \"default\"".to_string(),
    });
    Ok("default".to_string())
}

fn read_vscode_profile(host: &dyn Host, path: &Path) -> Option<String> {
    let bytes = match host.read(path, PROFILE_FILE_BYTES_MAX) {
        Ok(bytes) => bytes,
        Err(ReadError::Missing | ReadError::TooLarge { .. } | ReadError::Failed(_)) => {
            return None;
        }
    };
    let value: serde_json::Value = serde_json::from_slice(&bytes).ok()?;
    value
        .get("profile")
        .and_then(serde_json::Value::as_str)
        .map(ToOwned::to_owned)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ChainStep {
    Default,
    Profile(usize),
}

fn resolve_chain(
    profiles: &[Profile],
    selected: &str,
    plan: &mut Plan,
) -> Result<Vec<ChainStep>, InitError> {
    if selected == "default" {
        return Ok(vec![ChainStep::Default]);
    }
    let Some(start) = profiles.iter().position(|p| p.name == selected) else {
        return Err(InitError::ProfileUnknown {
            name: selected.to_string(),
            available: available_profiles(profiles),
        });
    };
    let mut chain: Vec<ChainStep> =
        Vec::with_capacity(usize::try_from(PROFILE_DEPTH_MAX).unwrap_or(8) + 1);
    let mut current = start;
    for _ in 0..PROFILE_DEPTH_MAX {
        chain.push(ChainStep::Profile(current));
        let Some(parent_name) = profiles[current]
            .inherits
            .as_deref()
            .filter(|name| !name.is_empty())
        else {
            assert_chain_invariants(&chain);
            return Ok(chain);
        };
        if parent_name == "default" {
            chain.push(ChainStep::Default);
            assert_chain_invariants(&chain);
            return Ok(chain);
        }
        let Some(parent_idx) = profiles.iter().position(|p| p.name == parent_name) else {
            return Err(InitError::ProfileParent {
                profile: profiles[current].name.clone(),
                parent: parent_name.to_string(),
                available: available_profiles(profiles),
            });
        };
        if chain.contains(&ChainStep::Profile(parent_idx)) {
            return Err(InitError::ProfileCycle(build_cycle_names(
                profiles, &chain, parent_idx,
            )));
        }
        if parent_idx > current {
            plan.report.push(Line {
                kind: LineKind::Note,
                text: format!(
                    "profile \"{}\" inherits \"{}\", which is defined after it; \
                     the VS Code extension ignores that link",
                    profiles[current].name, parent_name
                ),
            });
        }
        current = parent_idx;
    }
    Err(InitError::ProfileDepth {
        name: selected.to_string(),
    })
}

fn build_cycle_names(profiles: &[Profile], chain: &[ChainStep], repeated: usize) -> Vec<String> {
    let mut names = Vec::new();
    let mut started = false;
    for step in chain {
        if let ChainStep::Profile(idx) = *step {
            if idx == repeated {
                started = true;
            }
            if started {
                names.push(profiles[idx].name.clone());
            }
        }
    }
    names.push(profiles[repeated].name.clone());
    names
}

fn assert_chain_invariants(chain: &[ChainStep]) {
    assert!(!chain.is_empty());
    let max_len = usize::try_from(PROFILE_DEPTH_MAX).unwrap_or(8) + 1;
    assert!(chain.len() <= max_len);
    for (i, item) in chain.iter().enumerate() {
        assert!(!chain[i + 1..].contains(item));
    }
}

fn merge_chain(top: &Settings, profiles: &[Profile], chain: &[ChainStep]) -> Settings {
    let mut merged = Settings::default();
    for step in chain {
        let src = match *step {
            ChainStep::Default => top,
            ChainStep::Profile(idx) => &profiles[idx].value,
        };
        if merged.oeversion.is_none() {
            merged.oeversion.clone_from(&src.oeversion);
        }
        if merged.graphical_mode.is_none() {
            merged.graphical_mode = src.graphical_mode;
        }
        if merged.build_directory.is_none() {
            merged.build_directory.clone_from(&src.build_directory);
        }
        if merged.preprocessor.is_none() {
            merged.preprocessor.clone_from(&src.preprocessor);
        }
        if merged.build_path.is_none() {
            merged.build_path.clone_from(&src.build_path);
        }
        if merged.db_connections.is_none() {
            merged.db_connections.clone_from(&src.db_connections);
        }
        if merged.num_threads.is_none() {
            merged.num_threads = src.num_threads;
        }
        if merged.extra_parameters.is_none() {
            merged.extra_parameters.clone_from(&src.extra_parameters);
        }
        if merged.procedures.is_none() {
            merged.procedures.clone_from(&src.procedures);
        }
        for (key, val) in &src.other {
            merged
                .other
                .entry(key.clone())
                .or_insert_with(|| val.clone());
        }
    }
    merged
}

fn apply_top_level(file: &ProjectFile, plan: &mut Plan) {
    let raw_name = file
        .artifact_id
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .or_else(|| {
            file.name
                .as_deref()
                .map(str::trim)
                .filter(|s| !s.is_empty())
        });
    if let Some(name) = raw_name {
        plan.name = sanitize_name(name);
    }
    if let Some(charset) = &file.charset {
        apply_charset(charset, plan);
    }
    if let Some(exts) = &file.main_file_extensions {
        let mut clean_exts = Vec::with_capacity(exts.len());
        for ext in exts {
            if ext.chars().any(char::is_control) {
                plan.report.push(Line {
                    kind: LineKind::Skipped,
                    text: format!("mainFileExtensions \"{ext}\": contains a control character"),
                });
            } else {
                clean_exts.push(ext.clone());
            }
        }
        let normalized = normalize_root_extensions(&clean_exts);
        for bad in normalized.rejected {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("mainFileExtensions \"{bad}\": not a valid root extension"),
            });
        }
        if !normalized.extensions.is_empty() {
            plan.root_extensions = Some(normalized.extensions);
        }
    }
}

fn apply_charset(charset: &str, plan: &mut Plan) {
    if charset.trim().is_empty() {
        return;
    }
    match SourceEncoding::from_code_page(charset) {
        Some(SourceEncoding::Utf8) => {}
        Some(encoding) => plan.encoding = Some(encoding),
        None => {
            plan.report.push(Line {
                kind: LineKind::Warning,
                text: format!(
                    "charset \"{charset}\" has no oxabl encoding \
                     (`oxabl schema` lists them); the file keeps utf-8"
                ),
            });
        }
    }
}

fn apply_preprocessor(settings: &Settings, plan: &mut Plan) {
    let oe_ver = parse_valid_oeversion(settings.oeversion.as_deref(), "oeversion", plan);
    let mut preproc_ver = None;
    if let Some(pre) = &settings.preprocessor {
        preproc_ver =
            parse_valid_oeversion(pre.proversion.as_deref(), "preprocessor.proversion", plan);
        apply_preprocessor_fields(pre, plan);
    }
    match (preproc_ver, oe_ver) {
        (Some(pre_v), Some(oe_v)) => {
            if pre_v != oe_v {
                plan.report.push(Line {
                    kind: LineKind::Warning,
                    text: format!(
                        "preprocessor.proversion is \"{pre_v}\" and oeversion is \"{oe_v}\"; \
                         using \"{pre_v}\""
                    ),
                });
            }
            plan.preprocessor.proversion = Some(pre_v);
        }
        (Some(pre_v), None) => plan.preprocessor.proversion = Some(pre_v),
        (None, Some(oe_v)) => plan.preprocessor.proversion = Some(oe_v),
        (None, None) => {}
    }
    if settings.graphical_mode == Some(true) {
        if plan.preprocessor.opsys.is_none() {
            plan.preprocessor.opsys = Some("WIN32");
            plan.preprocessor.opsys_from_graphical = true;
        }
        if plan.preprocessor.window_system.is_none() {
            plan.preprocessor.window_system = Some("MS-WINDOWS".to_string());
            plan.preprocessor.window_system_from_graphical = true;
        }
        plan.report.push(Line {
            kind: LineKind::Note,
            text: "oxabl run and oxabl build have no graphical client".to_string(),
        });
    }
}

fn parse_valid_oeversion(raw: Option<&str>, key: &str, plan: &mut Plan) -> Option<String> {
    let value = raw?.trim();
    if value.is_empty() {
        return None;
    }
    if is_proversion(value) {
        Some(value.to_string())
    } else {
        plan.report.push(Line {
            kind: LineKind::Skipped,
            text: format!("{key} \"{value}\": not an OpenEdge version"),
        });
        None
    }
}

fn apply_preprocessor_fields(pre: &Preprocessor, plan: &mut Plan) {
    if let Some(opsys) = pre
        .opsys
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty())
    {
        if opsys.eq_ignore_ascii_case("windows") || opsys.eq_ignore_ascii_case("win32") {
            plan.preprocessor.opsys = Some("WIN32");
        } else if opsys.eq_ignore_ascii_case("unix") {
            plan.preprocessor.opsys = Some("UNIX");
        } else {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("preprocessor.opsys \"{opsys}\": expected windows or unix"),
            });
        }
    }
    if let Some(ws) = pre
        .window_system
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty())
    {
        if ws.len() <= 64 && !ws.chars().any(char::is_control) {
            plan.preprocessor.window_system = Some(ws.to_string());
        } else {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: "preprocessor.windowSystem: invalid value".to_string(),
            });
        }
    }
    if let Some(batch) = pre.batch_mode {
        plan.preprocessor.batch_mode = Some(batch);
    }
    if let Some(arch) = pre.process_architecture {
        if arch == 32 || arch == 64 {
            plan.preprocessor.process_architecture = Some(arch);
        } else {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("preprocessor.processArchitecture {arch}: expected 32 or 64"),
            });
        }
    }
    if !pre.other.is_empty() {
        let keys: Vec<&str> = pre.other.keys().map(String::as_str).collect();
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "preprocessor keys not imported: {}",
                format_bounded_list(&keys)
            ),
        });
    }
}

#[derive(Default)]
struct BuildPathState {
    whole_root: bool,
    active_sources: u32,
    build_outputs: Vec<Option<PathClass>>,
    xref_outputs: Vec<PathClass>,
    unknown_keys: BTreeSet<String>,
}

fn apply_build_paths(
    ctx: &JsonContext<'_>,
    settings: &Settings,
    plan: &mut Plan,
) -> Result<(), InitError> {
    let entries = settings.build_path.as_deref().unwrap_or(&[]);
    let mut state = BuildPathState::default();
    let default_build = settings.build_directory.as_deref();
    for (idx, entry) in entries.iter().enumerate() {
        let item = BuildPathInput {
            idx,
            entry,
            default_build,
        };
        translate_build_path_entry(ctx, &item, plan, &mut state)?;
    }
    finish_build_paths(plan, &state);
    Ok(())
}

struct BuildPathInput<'a> {
    idx: usize,
    entry: &'a BuildPathEntry,
    default_build: Option<&'a str>,
}

fn translate_build_path_entry(
    ctx: &JsonContext<'_>,
    input: &BuildPathInput<'_>,
    plan: &mut Plan,
    state: &mut BuildPathState,
) -> Result<(), InitError> {
    for key in input.entry.other.keys() {
        if key == "includesFile" || key == "excludesFile" {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("buildPath[{}].{key}: pattern files are not read", input.idx),
            });
        } else if !IGNORED_BUILD_PATH_KEYS.contains(&key.as_str()) {
            state.unknown_keys.insert(key.clone());
        }
    }
    let classified = classify(&input.entry.path, Dialect::Json, ctx.placement);
    match input.entry.kind.as_str() {
        "source" => {
            let item = JsonSourceItem {
                idx: input.idx,
                entry: input.entry,
                default_build: input.default_build,
                classified,
            };
            apply_json_source(ctx, &item, plan, state)
        }
        "propath" => {
            handle_json_propath(input.idx, &input.entry.path, classified, plan);
            Ok(())
        }
        "speedscript" => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "buildPath[{}] \"{}\": oxabl does not read SpeedScript sources",
                    input.idx, input.entry.path
                ),
            });
            Ok(())
        }
        other => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("buildPath[{}]: unknown type \"{other}\"", input.idx),
            });
            Ok(())
        }
    }
}

struct JsonSourceItem<'a> {
    idx: usize,
    entry: &'a BuildPathEntry,
    default_build: Option<&'a str>,
    classified: PathClass,
}

fn apply_json_source(
    ctx: &JsonContext<'_>,
    item: &JsonSourceItem<'_>,
    plan: &mut Plan,
    state: &mut BuildPathState,
) -> Result<(), InitError> {
    match &item.classified {
        PathClass::Portable(portable) => {
            if is_dlc_path(portable) {
                push_entry_unique(&mut plan.include_paths, Entry::active(portable.clone()));
                plan.report.push(Line {
                    kind: LineKind::Skipped,
                    text: format!(
                        "buildPath[{}]: a source entry below $DLC cannot hold compile units",
                        item.idx
                    ),
                });
                return Ok(());
            }
            record_portable_json_source(ctx, item, portable.clone(), plan, state)
        }
        PathClass::Outside(outside) => {
            push_entry_unique(
                &mut plan.include_paths,
                Entry::commented(outside.clone(), "a path outside the project"),
            );
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "buildPath[{}] \"{outside}\": a path outside the project; \
                     it is a comment in the file",
                    item.idx
                ),
            });
            Ok(())
        }
        PathClass::Rejected(reason) => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("buildPath[{}] \"{}\": {reason}", item.idx, item.entry.path),
            });
            Ok(())
        }
    }
}

fn record_portable_json_source(
    ctx: &JsonContext<'_>,
    item: &JsonSourceItem<'_>,
    portable: String,
    plan: &mut Plan,
    state: &mut BuildPathState,
) -> Result<(), InitError> {
    state.active_sources = state.active_sources.saturating_add(1);
    push_entry_unique(&mut plan.include_paths, Entry::active(portable.clone()));
    if portable == "." {
        state.whole_root = true;
        plan.directories.clear();
    } else if !state.whole_root {
        let exists = ctx.host.kind(&ctx.dir.join(&portable)) == Kind::Directory;
        if exists {
            push_entry_unique(&mut plan.directories, Entry::active(portable.clone()));
        } else {
            push_entry_unique(
                &mut plan.directories,
                Entry::commented(portable.clone(), "not a directory"),
            );
            plan.report.push(Line {
                kind: LineKind::Warning,
                text: format!("buildPath[{}] \"{portable}\" is not a directory", item.idx),
            });
        }
    }
    let build_raw = item
        .entry
        .build
        .as_deref()
        .filter(|s| !s.trim().is_empty())
        .or_else(|| item.default_build.filter(|s| !s.trim().is_empty()));
    state
        .build_outputs
        .push(build_raw.map(|v| classify(v, Dialect::Json, ctx.placement)));
    if let Some(xref) = item.entry.xref.as_deref().filter(|s| !s.trim().is_empty()) {
        state
            .xref_outputs
            .push(classify(xref, Dialect::Json, ctx.placement));
    }
    if item
        .entry
        .includes
        .as_deref()
        .is_some_and(|s| !s.trim().is_empty())
    {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "buildPath[{}].includes is not imported; oxabl takes every file with \
                 a root extension, so it may see more files than this project compiled",
                item.idx
            ),
        });
    }
    if let Some(excl) = item.entry.excludes.as_deref() {
        apply_excludes(ctx.source_path, &portable, excl, ',', plan)?;
    }
    Ok(())
}

fn handle_json_propath(idx: usize, raw: &str, classified: PathClass, plan: &mut Plan) {
    match classified {
        PathClass::Portable(portable) => {
            push_entry_unique(&mut plan.include_paths, Entry::active(portable.clone()));
            if is_procedure_library(&portable) {
                plan.report.push(Line {
                    kind: LineKind::Note,
                    text: format!(
                        "buildPath[{idx}] \"{portable}\" is a procedure library; \
                         the analysis does not search r-code"
                    ),
                });
            }
        }
        PathClass::Outside(outside) => {
            if is_procedure_library(&outside) {
                let lib_name = register_external_library(plan, &outside);
                push_entry_unique(
                    &mut plan.include_paths,
                    Entry::commented(format!("$LIB:{lib_name}"), "a library outside the project"),
                );
                plan.report.push(Line {
                    kind: LineKind::Suggested,
                    text: format!("build.libraries.{lib_name}"),
                });
            } else {
                push_entry_unique(
                    &mut plan.include_paths,
                    Entry::commented(outside.clone(), "a path outside the project"),
                );
                plan.report.push(Line {
                    kind: LineKind::Skipped,
                    text: format!(
                        "buildPath[{idx}] \"{outside}\": a path outside the project; \
                         it is a comment in the file"
                    ),
                });
            }
        }
        PathClass::Rejected(reason) => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("buildPath[{idx}] \"{raw}\": {reason}"),
            });
        }
    }
}

fn finish_build_paths(plan: &mut Plan, state: &BuildPathState) {
    if !state.unknown_keys.is_empty() {
        let keys: Vec<&str> = state.unknown_keys.iter().map(String::as_str).collect();
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "buildPath keys not imported: {}",
                format_bounded_list(&keys)
            ),
        });
    }
    if state.active_sources == 0 {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: "the project has no source entry below the project; \
                   directories is not set, so oxabl takes the whole directory"
                .to_string(),
        });
    } else {
        apply_build_output_suggestions(plan, &state.build_outputs);
        apply_xref_suggestion(plan, &state.xref_outputs);
    }
}

fn apply_xref_suggestion(plan: &mut Plan, xrefs: &[PathClass]) {
    let mut distinct: BTreeSet<&str> = BTreeSet::new();
    for item in xrefs {
        match item {
            PathClass::Portable(val) if !is_dlc_path(val) && val != "." => {
                distinct.insert(val.as_str());
            }
            _ => return,
        }
    }
    if distinct.len() == 1 {
        if let Some(&only) = distinct.iter().next() {
            plan.build.xref = Some(only.to_string());
            plan.report.push(Line {
                kind: LineKind::Suggested,
                text: format!("build.outputs.xref = \"{only}\" (a comment in the file)"),
            });
        }
    }
}

fn apply_db_connections(ctx: &JsonContext<'_>, conns: &[DbConnection], plan: &mut Plan) {
    let mut db_names: Vec<String> = Vec::new();
    let mut names_valid = !conns.is_empty();
    let mut schemas = ConnectionSchemas::default();

    for (idx, conn) in conns.iter().enumerate() {
        let mut schema_file = None;
        if let Some(schema) = conn.schema_file.as_deref().filter(|s| !s.trim().is_empty()) {
            schema_file = apply_db_schema(ctx, idx, schema, plan);
            schemas.stated += 1;
        }
        match conn.name.as_deref().map(str::trim) {
            Some(name)
                if !name.is_empty() && name.len() <= 128 && !name.chars().any(char::is_control) =>
            {
                if is_logical_name(name) {
                    db_names.push(name.to_string());
                    schemas.add(idx, name, schema_file, conn.aliases.as_deref());
                } else {
                    plan.report.push(Line {
                        kind: LineKind::Warning,
                        text: format!(
                            "dbConnections[{idx}].name {} is not a logical database name; \
                             databases does not list it",
                            toml_string(name)
                        ),
                    });
                }
            }
            _ => {
                names_valid = false;
                plan.report.push(Line {
                    kind: LineKind::Warning,
                    text: format!("dbConnections[{idx}] has no name; databases is not set"),
                });
            }
        }
        if let Some(connect) = &conn.connect {
            let non_empty = connect.as_str().is_none_or(|s| !s.trim().is_empty());
            if non_empty {
                plan.report.push(Line {
                    kind: LineKind::Skipped,
                    text: format!(
                        "dbConnections[{idx}].connect: \
                         connections belong to the .pf of the worker command"
                    ),
                });
            }
        }
        if let Some(aliases) = conn.aliases.as_deref().filter(|a| !a.is_empty()) {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "dbConnections[{idx}].aliases ({}): \
                     make them in a [build.workers].startup program (CREATE ALIAS)",
                    aliases.join(", ")
                ),
            });
        }
    }
    if names_valid && !db_names.is_empty() {
        // One schema file is one database, so it needs no more keys.
        if schemas.stated >= 2 {
            schemas.apply(&db_names, plan);
        }
        plan.preprocessor.databases = Some(db_names);
    }
}

/// What the connections say about two or more databases.
#[derive(Default)]
struct ConnectionSchemas {
    /// The connections that name a schema file.
    stated: u32,
    /// Each schema file of `files` and its names, in the order of connection.
    files: Vec<(String, Vec<String>)>,
    /// Each alias, the database it names and the place of its connection.
    aliases: Vec<(String, String, usize)>,
}

impl ConnectionSchemas {
    fn add(&mut self, idx: usize, name: &str, file: Option<String>, aliases: Option<&[String]>) {
        for alias in aliases.unwrap_or_default() {
            self.aliases.push((alias.clone(), name.to_string(), idx));
        }
        let Some(file) = file else {
            return;
        };
        match self.files.iter_mut().find(|(earlier, _)| *earlier == file) {
            Some((_, names)) => {
                if !names
                    .iter()
                    .any(|earlier| earlier.eq_ignore_ascii_case(name))
                {
                    names.push(name.to_string());
                }
            }
            None => self.files.push((file, vec![name.to_string()])),
        }
    }

    /// Set the database of each file whose stem does not give it, and the
    /// aliases that the configuration accepts.
    fn apply(self, db_names: &[String], plan: &mut Plan) {
        for (file, names) in self.files {
            let stem = Path::new(&file).file_stem().and_then(|stem| stem.to_str());
            let by_stem = matches!(
                names.as_slice(),
                [name] if stem.is_some_and(|stem| stem.eq_ignore_ascii_case(name))
            );
            if !by_stem {
                plan.schema_databases.push((file, names));
            }
        }
        for (alias, database, idx) in self.aliases {
            let taken = db_names
                .iter()
                .any(|name| name.eq_ignore_ascii_case(&alias))
                || (plan.preprocessor.aliases.iter())
                    .any(|(earlier, _)| earlier.eq_ignore_ascii_case(&alias));
            if is_logical_name(&alias) && !taken {
                plan.preprocessor.aliases.push((alias, database));
            } else {
                plan.report.push(Line {
                    kind: LineKind::Warning,
                    text: format!(
                        "dbConnections[{idx}].aliases {} is not written: it is not a logical \
                         name, or a database or an earlier alias has it",
                        toml_string(&alias)
                    ),
                });
            }
        }
    }
}

/// Add the schema file of a connection. The result is its entry of `files`, when
/// that entry is not a comment.
fn apply_db_schema(
    ctx: &JsonContext<'_>,
    idx: usize,
    raw: &str,
    plan: &mut Plan,
) -> Option<String> {
    match classify(raw, Dialect::Json, ctx.placement) {
        PathClass::Portable(portable) => {
            if !is_dlc_path(&portable) && ctx.host.kind(&ctx.dir.join(&portable)) != Kind::File {
                plan.report.push(Line {
                    kind: LineKind::Warning,
                    text: format!("dbConnections[{idx}].schemaFile \"{portable}\" does not exist"),
                });
            }
            push_entry_unique(&mut plan.schema_files, Entry::active(portable.clone()));
            return Some(portable);
        }
        PathClass::Outside(outside) => {
            push_entry_unique(
                &mut plan.schema_files,
                Entry::commented(outside.clone(), "a path outside the project"),
            );
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "dbConnections[{idx}].schemaFile \"{outside}\": \
                     a path outside the project; it is a comment in the file"
                ),
            });
        }
        PathClass::Rejected(reason) => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("dbConnections[{idx}].schemaFile \"{raw}\": {reason}"),
            });
        }
    }
    None
}

fn apply_misc_settings(settings: &Settings, plan: &mut Plan) {
    if let Some(threads) = settings.num_threads {
        if (1..=64).contains(&threads) {
            plan.build.worker_count = Some(threads);
            plan.report.push(Line {
                kind: LineKind::Suggested,
                text: format!("build.workers.count = {threads} (a comment in the file)"),
            });
        }
    }
    if let Some(extra) = &settings.extra_parameters {
        let non_empty = extra.as_str().is_none_or(|s| !s.trim().is_empty());
        if non_empty {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: "extraParameters: startup parameters belong to the worker command or its .pf"
                    .to_string(),
            });
        }
    }
    if let Some(procs) = &settings.procedures {
        let non_empty = procs.as_array().is_none_or(|a| !a.is_empty());
        if non_empty {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: "procedures: a session setup belongs in [build.workers].startup".to_string(),
            });
        }
    }
    report_other_keys(&settings.other, plan);
}

fn decode_db_connections(items: &[serde_json::Value]) -> Vec<DbConnection> {
    let mut out = Vec::with_capacity(items.len());
    for item in items {
        let Some(obj) = item.as_object() else {
            continue;
        };
        let name = obj
            .get("name")
            .and_then(serde_json::Value::as_str)
            .map(ToOwned::to_owned);
        let schema_file = obj
            .get("schemaFile")
            .and_then(serde_json::Value::as_str)
            .map(ToOwned::to_owned);
        let aliases = obj
            .get("aliases")
            .and_then(serde_json::Value::as_array)
            .map(|list| {
                list.iter()
                    .filter_map(serde_json::Value::as_str)
                    .map(ToOwned::to_owned)
                    .collect()
            });
        let connect = obj.get("connect").filter(|v| !v.is_null()).cloned();
        out.push(DbConnection {
            name,
            schema_file,
            aliases,
            connect,
        });
    }
    out
}

fn report_other_keys(other: &BTreeMap<String, serde_json::Value>, plan: &mut Plan) {
    let mut known_unmapped = Vec::new();
    let mut unknown = Vec::new();
    for key in other.keys() {
        if KNOWN_UNMAPPED_TOP_KEYS.contains(&key.as_str()) {
            known_unmapped.push(key.as_str());
        } else {
            unknown.push(key.as_str());
        }
    }
    if !known_unmapped.is_empty() {
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "no oxabl equivalent: {}",
                format_bounded_list(&known_unmapped)
            ),
        });
    }
    if !unknown.is_empty() {
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "unknown keys, not imported: {}",
                format_bounded_list(&unknown)
            ),
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::init::host::test_host::MemoryHost;
    use crate::init::{BuildSuggestion, Environment, Origin, render, verify};

    fn test_plan() -> Plan {
        Plan {
            origin: Origin::ProjectJson {
                file: "openedge-project.json".to_string(),
                profile: "default".to_string(),
            },
            name: "fallback".to_string(),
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
    fn strip_json_comments_preserves_length_newlines_and_strings() {
        let input = "{\n  // line comment\n  \"url\": \"http://x/*y*/\",\n  \
                     \"esc\": \"\\\\\\\"//\",\n  /* block\n     comment é */\n  \"k\": 1\n}";
        let stripped = strip_json_comments(input).unwrap();
        assert_eq!(stripped.len(), input.len());
        assert_eq!(
            stripped.bytes().filter(|&b| b == b'\n').count(),
            input.bytes().filter(|&b| b == b'\n').count()
        );
        let parsed: serde_json::Value = serde_json::from_str(&stripped).unwrap();
        assert_eq!(parsed["url"], "http://x/*y*/");
        assert_eq!(parsed["esc"], "\\\"//");

        let unclosed = "{\n\n/* nope";
        let err = strip_json_comments(unclosed).unwrap_err();
        assert_eq!(err.line, 3);
    }

    #[test]
    fn full_project_json_translates_and_redacts_secrets() {
        let json = r#"{
            // comment
            "artifactId": "sports-app",
            "name": "legacy-name",
            "version": "1.0",
            "charset": "iso8859-1",
            "mainFileExtensions": ["p", "cls", "i"],
            "oeversion": "12.8",
            "graphicalMode": true,
            "buildDirectory": "build/r",
            "numThreads": 4,
            "extraParameters": "-U admin -P hunter2",
            "procedures": 5,
            "buildPath": [
                { "type": "source", "path": "src", "excludes": "gen/**,tmp/", "xref": "build/xref" },
                { "type": "source", "path": "missing_src" },
                { "type": "propath", "path": "${DLC}/tty/netlib/OpenEdge.Net.pl" },
                { "type": "propath", "path": "/opt/shared/inc" },
                { "type": "propath", "path": "/opt/libs/acme.pl" }
            ],
            "dbConnections": [
                {
                    "name": "sp2k",
                    "schemaFile": "dump/sp2k.df",
                    "connect": "-db sp2k -U admin -P hunter2",
                    "aliases": ["sports"]
                }
            ]
        }"#;
        let mut host = MemoryHost::new();
        host.add_dir("/p/src");
        host.add_file("/p/dump/sp2k.df", b"");
        let parsed = parse(Path::new("/p/openedge-project.json"), json).unwrap();
        let mut plan = test_plan();
        let ctx = JsonContext {
            host: &host,
            dir: Path::new("/p"),
            source_path: Path::new("/p/openedge-project.json"),
            base_dir: Path::new("/p"),
            placement: &BasePlacement::Prefix(String::new()),
            requested_profile: None,
        };
        let res = translate(&ctx, &parsed, &mut plan).unwrap();
        assert_eq!(res.profile, "default");
        assert!(!res.run_schema_scan);
        assert_eq!(plan.name, "sports-app");
        assert_eq!(plan.encoding, Some(SourceEncoding::Iso8859_1));
        assert_eq!(
            plan.root_extensions,
            Some(vec!["p".to_string(), "cls".to_string()])
        );
        assert_eq!(plan.preprocessor.proversion.as_deref(), Some("12.8"));
        assert_eq!(plan.preprocessor.opsys, Some("WIN32"));
        assert_eq!(
            plan.preprocessor.window_system.as_deref(),
            Some("MS-WINDOWS")
        );
        assert_eq!(plan.preprocessor.databases, Some(vec!["sp2k".to_string()]));
        assert_eq!(plan.build.output.as_deref(), Some("build/r"));
        assert_eq!(plan.build.xref.as_deref(), Some("build/xref"));
        assert_eq!(plan.build.worker_count, Some(4));

        let rendered = render(&plan);
        verify(&rendered, &plan).unwrap();
        assert!(!rendered.contains("hunter2"));
        assert!(!rendered.contains("admin"));
        for line in &plan.report {
            assert!(!line.text.contains("hunter2"));
            assert!(!line.text.contains("admin"));
        }
    }

    #[test]
    fn profile_selection_and_inheritance_rules() {
        let json = r#"{
            "name": "p",
            "oeversion": "12.8",
            "graphicalMode": true,
            "buildPath": [{ "type": "source", "path": "src" }],
            "profiles": [
                {
                    "name": "child",
                    "inherits": "later",
                    "value": { "graphicalMode": false }
                },
                {
                    "name": "later",
                    "inherits": "default",
                    "value": { "oeversion": "11.7" }
                }
            ]
        }"#;
        let mut host = MemoryHost::new();
        host.add_dir("/p/src");
        host.add_file("/p/.vscode/profile.json", br#"{"profile":"child"}"#);
        let parsed = parse(Path::new("/p/openedge-project.json"), json).unwrap();
        let mut plan = test_plan();
        let ctx = JsonContext {
            host: &host,
            dir: Path::new("/p"),
            source_path: Path::new("/p/openedge-project.json"),
            base_dir: Path::new("/p"),
            placement: &BasePlacement::Prefix(String::new()),
            requested_profile: None,
        };
        let res = translate(&ctx, &parsed, &mut plan).unwrap();
        assert_eq!(res.profile, "child");
        assert_eq!(plan.preprocessor.proversion.as_deref(), Some("11.7"));
        assert_eq!(plan.preprocessor.opsys, None);
        assert!(
            plan.report
                .iter()
                .any(|l| l.text.contains("defined after it"))
        );

        let mut plan2 = test_plan();
        let ctx2 = JsonContext {
            requested_profile: Some("nope"),
            ..ctx
        };
        let err = translate(&ctx2, &parsed, &mut plan2).unwrap_err();
        assert!(matches!(err, InitError::ProfileUnknown { .. }));
        assert!(err.to_string().contains("default, child, later"));
    }

    #[test]
    fn profile_cycles_and_depth_limit() {
        let host = MemoryHost::new();
        let ctx = JsonContext {
            host: &host,
            dir: Path::new("/p"),
            source_path: Path::new("/p/openedge-project.json"),
            base_dir: Path::new("/p"),
            placement: &BasePlacement::Prefix(String::new()),
            requested_profile: Some("a"),
        };
        let cycle_json = r#"{
            "name": "p",
            "profiles": [
                { "name": "a", "inherits": "b", "value": {} },
                { "name": "b", "inherits": "a", "value": {} }
            ]
        }"#;
        let cycle_parsed = parse(Path::new("/p/openedge-project.json"), cycle_json).unwrap();
        let mut plan_cycle = test_plan();
        assert!(matches!(
            translate(&ctx, &cycle_parsed, &mut plan_cycle),
            Err(InitError::ProfileCycle(_))
        ));

        let mut chain_profiles = Vec::new();
        for i in 0..9 {
            let parent = if i + 1 < 9 {
                format!("\"inherits\": \"p{}\",", i + 1)
            } else {
                String::new()
            };
            chain_profiles.push(format!(
                "{{ \"name\": \"p{i}\", {parent} \"value\": {{}} }}"
            ));
        }
        let deep_json = format!(
            "{{ \"name\": \"p\", \"profiles\": [{}] }}",
            chain_profiles.join(",")
        );
        let deep_parsed = parse(Path::new("/p/openedge-project.json"), &deep_json).unwrap();
        let mut plan_ok = test_plan();
        let ctx_ok = JsonContext {
            requested_profile: Some("p1"),
            ..ctx
        };
        assert!(translate(&ctx_ok, &deep_parsed, &mut plan_ok).is_ok());

        let mut plan_deep = test_plan();
        let ctx_deep = JsonContext {
            requested_profile: Some("p0"),
            ..ctx
        };
        assert!(matches!(
            translate(&ctx_deep, &deep_parsed, &mut plan_deep),
            Err(InitError::ProfileDepth { .. })
        ));
    }

    #[test]
    fn limits_and_whole_root_clearing() {
        let ok_bp: String = (0..BUILD_PATH_ENTRIES_MAX)
            .map(|i| format!("{{\"type\":\"propath\",\"path\":\"d{i}\"}}"))
            .collect::<Vec<_>>()
            .join(",");
        assert!(
            parse(
                Path::new("/p/j.json"),
                &format!("{{\"buildPath\":[{ok_bp}]}}")
            )
            .is_ok()
        );
        let bad_bp: String = (0..=BUILD_PATH_ENTRIES_MAX)
            .map(|i| format!("{{\"type\":\"propath\",\"path\":\"d{i}\"}}"))
            .collect::<Vec<_>>()
            .join(",");
        assert!(matches!(
            parse(
                Path::new("/p/j.json"),
                &format!("{{\"buildPath\":[{bad_bp}]}}")
            ),
            Err(InitError::Limit { .. })
        ));

        // A later `.` source entry clears earlier `directories` entries.
        let mut host = MemoryHost::new();
        host.add_dir("/p/src");
        let whole_json = r#"{"name":"p","buildPath":[
            {"type":"source","path":"src"},
            {"type":"source","path":"."}
        ]}"#;
        let parsed = parse(Path::new("/p/openedge-project.json"), whole_json).unwrap();
        let mut plan = test_plan();
        let ctx = JsonContext {
            host: &host,
            dir: Path::new("/p"),
            source_path: Path::new("/p/openedge-project.json"),
            base_dir: Path::new("/p"),
            placement: &BasePlacement::Prefix(String::new()),
            requested_profile: None,
        };
        translate(&ctx, &parsed, &mut plan).unwrap();
        assert!(plan.directories.is_empty());
        let incs: Vec<&str> = plan
            .include_paths
            .iter()
            .map(|e| e.value.as_str())
            .collect();
        assert_eq!(incs, ["src", "."]);
    }

    #[test]
    fn malformed_db_connection_fields_fail_without_leaking_values() {
        let cases = [
            r#"{"dbConnections":[{"name":123,"connect":"-P hunter2"}]}"#,
            r#"{"dbConnections":[{"schemaFile":["a.df"],"connect":"-P hunter2"}]}"#,
            r#"{"dbConnections":[{"aliases":"hunter2"}]}"#,
            r#"{"dbConnections":[{"aliases":[42]}]}"#,
            r#"{"dbConnections":[{"name":"db","connect":"-P hunter2"},"bad"]}"#,
        ];
        for raw in cases {
            let Err(err) = parse(Path::new("/p/openedge-project.json"), raw) else {
                panic!("malformed dbConnections field must fail: {raw}");
            };
            assert!(matches!(err, InitError::SourceMalformed { .. }), "{err}");
            assert!(!err.to_string().contains("hunter2"), "{err}");
        }
    }

    #[test]
    fn an_openedge_charset_becomes_its_encoding() {
        for (charset, expected) in [
            ("1251", Some(SourceEncoding::Windows1251)),
            ("IBM866", Some(SourceEncoding::Ibm866)),
            ("KOI8-R", Some(SourceEncoding::Koi8R)),
            ("ISO8859-15", Some(SourceEncoding::Iso8859_15)),
            ("ROMAN-8", Some(SourceEncoding::Roman8)),
            ("620-2533", Some(SourceEncoding::Tis620)),
            ("874", Some(SourceEncoding::Windows874)),
            ("IBM857", Some(SourceEncoding::Ibm857)),
            ("UTF-8", None),
            ("", None),
        ] {
            let mut plan = test_plan();
            apply_charset(charset, &mut plan);
            assert_eq!(plan.encoding, expected, "{charset}");
            assert!(plan.report.is_empty(), "{charset}");
        }
        let mut plan = test_plan();
        apply_charset("BIG-5", &mut plan);
        assert_eq!(plan.encoding, None);
        assert!(plan.report[0].text.contains("BIG-5"));
    }
}
