//! The logic of `oxabl init`. No other client reads a foreign project file.
//!
//! Turns a project directory (optionally containing `openedge-project.json` or
//! `.propath`) and a passive local OpenEdge runtime snapshot into a deterministic
//! [`Plan`] and verified `oxabl.toml` text.

pub mod host;
mod paths;
mod project_json;
mod propath_xml;
pub mod render;
pub mod runtime;
mod scan;

use std::collections::BTreeSet;
use std::fmt;
use std::path::{Path, PathBuf};

use crate::encoding::SourceEncoding;

use host::{Host, Kind, ReadError};
use paths::{BasePlacement, PathClass, is_dlc_path};
use runtime::RuntimeEnvironment;

pub use render::{render, verify};

/// Maximum size of an imported project file (`openedge-project.json` or `.propath`).
pub const SOURCE_BYTES_MAX: u64 = 1024 * 1024;
/// Maximum size of the rendered `oxabl.toml` checked by [`verify`].
/// Larger than the worst-case output of `BUILD_PATH_ENTRIES_MAX` +
/// `EXCLUDES_MAX` + `DB_CONNECTIONS_MAX` entries at `TEXT_BYTES_MAX`.
pub const GENERATED_BYTES_MAX: u64 = 4 * 1024 * 1024;
/// Maximum size of `.vscode/profile.json`.
pub const PROFILE_FILE_BYTES_MAX: u64 = 64 * 1024;
/// Maximum size of `<dlc>/version`.
pub const VERSION_FILE_BYTES_MAX: u64 = 4_096;
/// Maximum byte length of a single path or XML attribute value.
pub const TEXT_BYTES_MAX: u64 = 1_024;
/// Maximum byte length of `[workspace].name`.
pub const NAME_BYTES_MAX: usize = 128;
/// Maximum profiles in `openedge-project.json`.
pub const PROFILES_MAX: u32 = 64;
/// Maximum `inherits` hops in `openedge-project.json`.
pub const PROFILE_DEPTH_MAX: u32 = 8;
/// Maximum entries in `buildPath`.
pub const BUILD_PATH_ENTRIES_MAX: u32 = 512;
/// Maximum entries in `dbConnections`.
pub const DB_CONNECTIONS_MAX: u32 = 64;
/// Maximum aliases per database connection.
pub const ALIASES_MAX: u32 = 64;
/// Maximum entries in `mainFileExtensions`.
pub const ROOT_EXTENSIONS_MAX: u32 = 32;
/// Maximum exclude patterns in one source entry.
pub const PATTERNS_PER_ENTRY_MAX: u32 = 64;
/// Maximum total exclude globs across the project.
pub const EXCLUDES_MAX: u32 = 512;
/// Maximum tags in a `.propath` XML file.
pub const XML_TAGS_MAX: u32 = 2_048;
/// Maximum attributes on one XML tag.
pub const XML_ATTRIBUTES_MAX: u32 = 16;
/// Maximum `<propathentry>` elements in a `.propath` file.
pub const PROPATH_ENTRIES_MAX: u32 = 512;
/// Maximum directory depth entered by the plain scan.
pub const SCAN_DEPTH_MAX: u32 = 6;
/// Maximum directories listed by the plain scan.
pub const SCAN_DIRECTORIES_MAX: u32 = 2_048;
/// Maximum directory entries inspected by the plain scan.
pub const SCAN_ENTRIES_MAX: u32 = 20_000;
/// Maximum top-level source directories emitted by the plain scan.
pub const SCAN_SOURCE_DIRECTORIES_MAX: u32 = 32;
/// Maximum `.df` files emitted as active by the plain scan.
pub const SCAN_SCHEMA_FILES_MAX: u32 = 8;
/// Maximum `.df` files retained during the plain scan.
pub const SCAN_SCHEMA_FILES_KEPT_MAX: u32 = 64;
/// The largest dump that is read to see whether it is a delta.
pub const SCAN_DUMP_BYTES_MAX: u64 = 64 * 1024 * 1024;
/// Maximum `PATH` entries checked for `_progres` / `prowin`.
pub const PATH_ENTRIES_MAX: u32 = 256;
/// Maximum child entries inspected under an `InstallRoot::Children` directory.
pub const INSTALL_ROOT_CHILDREN_MAX: u32 = 256;
/// Maximum local OpenEdge installations collected.
pub const INSTALLATIONS_MAX: u32 = 16;
/// Maximum report lines printed on stderr.
pub const REPORT_LINES_MAX: usize = 256;

const _: () = assert!(PROFILE_DEPTH_MAX < PROFILES_MAX);
const _: () = assert!(SCAN_DIRECTORIES_MAX <= SCAN_ENTRIES_MAX);
const _: () = assert!(VERSION_FILE_BYTES_MAX <= SOURCE_BYTES_MAX);
const _: () = assert!(PROFILE_FILE_BYTES_MAX <= SOURCE_BYTES_MAX);
const _: () = assert!(SCAN_SCHEMA_FILES_MAX <= SCAN_SCHEMA_FILES_KEPT_MAX);
const _: () = assert!(
    (BUILD_PATH_ENTRIES_MAX as u64 * 2 + EXCLUDES_MAX as u64 + DB_CONNECTIONS_MAX as u64)
        * TEXT_BYTES_MAX
        < GENERATED_BYTES_MAX
);

/// Inputs to [`plan`].
pub struct Request<'a> {
    /// Target project directory, as given on the command line.
    pub dir: &'a Path,
    /// Which configuration source to inspect.
    pub source: SourceChoice<'a>,
    /// Explicit `--profile` selection (only valid with `openedge-project.json`).
    pub profile: Option<&'a str>,
    /// Local OpenEdge runtime environment, or `None` with `--no-runtime-scan`.
    pub runtime: Option<&'a RuntimeEnvironment>,
}

/// How [`plan`] chooses its configuration source.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceChoice<'a> {
    /// Detect `openedge-project.json`, else `.propath`, else scan `dir`.
    Detect,
    /// Import this explicit file (`--from`).
    File(&'a Path),
    /// Skip foreign project files and scan `dir` (`--no-import`).
    ScanOnly,
}

/// Everything the generated `oxabl.toml` will say, plus its stderr report.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Plan {
    pub origin: Origin,
    pub name: String,
    pub directories: Vec<Entry>,
    pub include_paths: Vec<Entry>,
    pub exclude: Vec<String>,
    pub root_extensions: Option<Vec<String>>,
    pub encoding: Option<SourceEncoding>,
    pub schema_files: Vec<Entry>,
    /// `[workspace.schema.database]`: a file of `schema_files` and the names of
    /// its databases.
    pub schema_databases: Vec<(String, Vec<String>)>,
    pub preprocessor: Environment,
    pub build: BuildSuggestion,
    pub report: Vec<Line>,
}

impl Plan {
    /// The plan of a directory that no source says anything about yet.
    fn empty(name: String) -> Self {
        Self {
            origin: Origin::Scan,
            name,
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
}

/// Which source produced the [`Plan`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Origin {
    ProjectJson { file: String, profile: String },
    PropathXml { file: String },
    Scan,
}

/// One list entry in `oxabl.toml`. `active: false` is rendered as a comment.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Entry {
    pub value: String,
    pub active: bool,
    pub remark: Option<String>,
}

impl Entry {
    pub(crate) fn active(value: String) -> Self {
        Self {
            value,
            active: true,
            remark: None,
        }
    }

    pub(crate) fn commented(value: String, remark: &str) -> Self {
        Self {
            value,
            active: false,
            remark: Some(remark.to_string()),
        }
    }
}

/// Preprocessor environment settings to emit under `[workspace.preprocessor]`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Environment {
    pub proversion: Option<String>,
    pub proversion_remark: Option<String>,
    pub proversion_hint: Option<String>,
    pub opsys: Option<&'static str>,
    pub opsys_from_graphical: bool,
    pub window_system: Option<String>,
    pub window_system_from_graphical: bool,
    pub batch_mode: Option<bool>,
    pub process_architecture: Option<u32>,
    pub databases: Option<Vec<String>>,
    /// `databases` as a comment, because the order of connection is not known.
    pub databases_hint: Option<Vec<String>>,
    /// Each alias and the database it names.
    pub aliases: Vec<(String, String)>,
}

/// Commented suggestions for the `[build]` template.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BuildSuggestion {
    pub output: Option<String>,
    pub beside_source: bool,
    pub xref: Option<String>,
    pub worker_count: Option<u32>,
    pub libraries: Vec<(String, String)>,
}

/// One line of the stderr report.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Line {
    pub kind: LineKind,
    pub text: String,
}

/// Severity/category prefix for a report [`Line`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LineKind {
    Source,
    Imported,
    Skipped,
    Suggested,
    Warning,
    Note,
}

impl LineKind {
    /// Text prefix written on stderr.
    pub fn prefix(self) -> &'static str {
        match self {
            LineKind::Source => "source",
            LineKind::Imported => "imported",
            LineKind::Skipped => "skipped",
            LineKind::Suggested => "suggested",
            LineKind::Warning => "warning",
            LineKind::Note => "note",
        }
    }
}

/// Errors returned by [`plan`]; every variant maps to exit code 2.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InitError {
    NotADirectory(PathBuf),
    SourceMissing(PathBuf),
    SourceUnreadable {
        path: PathBuf,
        reason: String,
    },
    SourceKind(PathBuf),
    SourceMalformed {
        path: PathBuf,
        message: String,
    },
    Limit {
        path: PathBuf,
        what: String,
        count: u32,
        max: u32,
    },
    ProfileUnknown {
        name: String,
        available: Vec<String>,
    },
    ProfileNamed {
        name: String,
        problem: String,
    },
    ProfileParent {
        profile: String,
        parent: String,
        available: Vec<String>,
    },
    ProfileCycle(Vec<String>),
    ProfileDepth {
        name: String,
    },
    ProfileWithoutProject(PathBuf),
}

impl fmt::Display for InitError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        const FALLBACK_HINT: &str = "; fix the file, or pass --no-import to scan the directory";
        match self {
            InitError::NotADirectory(dir) => write!(f, "{} is not a directory", dir.display()),
            InitError::SourceMissing(path) => write!(f, "{} does not exist", path.display()),
            InitError::SourceUnreadable { path, reason } => {
                write!(f, "cannot read {}: {reason}{FALLBACK_HINT}", path.display())
            }
            InitError::SourceKind(path) => write!(
                f,
                "{} is neither an openedge-project.json nor a .propath",
                path.display()
            ),
            InitError::SourceMalformed { path, message } => {
                write!(f, "{}: {message}{FALLBACK_HINT}", path.display())
            }
            InitError::Limit {
                path,
                what,
                count,
                max,
            } => write!(
                f,
                "{}: {what} has {count} entries; the limit is {max}{FALLBACK_HINT}",
                path.display()
            ),
            InitError::ProfileUnknown { name, available } => write!(
                f,
                "the project has no profile \"{name}\"; its profiles are: {}",
                available.join(", ")
            ),
            InitError::ProfileNamed { problem, .. } => write!(f, "{problem}"),
            InitError::ProfileParent {
                profile,
                parent,
                available,
            } => write!(
                f,
                "profile \"{profile}\" inherits \"{parent}\", which the project does not define; \
                 its profiles are: {}",
                available.join(", ")
            ),
            InitError::ProfileCycle(names) => {
                write!(f, "the profiles inherit in a cycle: {}", names.join(" -> "))
            }
            InitError::ProfileDepth { name } => write!(
                f,
                "the inherits chain of profile \"{name}\" has more than {PROFILE_DEPTH_MAX} profiles"
            ),
            InitError::ProfileWithoutProject(dir) => write!(
                f,
                "--profile needs an openedge-project.json; {} has none",
                dir.display()
            ),
        }
    }
}

impl std::error::Error for InitError {}

/// Compute the [`Plan`] for `request` using read-only calls on `host`.
pub fn plan(host: &dyn Host, request: &Request<'_>) -> Result<Plan, InitError> {
    if host.kind(request.dir) != Kind::Directory {
        return Err(InitError::NotADirectory(request.dir.to_path_buf()));
    }
    let resolved = pick_source(host, request)?;
    let default_name = directory_name(host, request.dir);
    let mut plan = Plan::empty(default_name);

    let (source_line, imported_from_project) = match resolved {
        ResolvedSource::ProjectJson {
            path,
            display_label,
            also_propath,
            preloaded,
        } => {
            let input = SourceInput {
                path: &path,
                display_label: &display_label,
                preloaded,
            };
            let line = run_project_json_input(host, request, input, &mut plan)?;
            if also_propath {
                plan.report.push(Line {
                    kind: LineKind::Note,
                    text: ".propath also found and not read; use --from .propath to import it"
                        .to_string(),
                });
            }
            (line, true)
        }
        ResolvedSource::PropathXml {
            path,
            display_label,
            preloaded,
        } => {
            if request.profile.is_some() {
                return Err(InitError::ProfileWithoutProject(request.dir.to_path_buf()));
            }
            let input = SourceInput {
                path: &path,
                display_label: &display_label,
                preloaded,
            };
            let line = run_propath_xml_input(host, request, input, &mut plan)?;
            (line, true)
        }
        ResolvedSource::Scan => {
            if request.profile.is_some() {
                return Err(InitError::ProfileWithoutProject(request.dir.to_path_buf()));
            }
            let scan_result = scan::scan(host, request.dir);
            scan::apply_full_scan(host, &mut plan, request.dir, &scan_result);
            (format!("scan of {}", request.dir.display()), false)
        }
    };

    note_ancestor_config(host, request.dir, &mut plan);
    let proversion_from_runtime = apply_runtime(host, request.runtime, &mut plan);
    prepend_summary_lines(&mut plan, source_line, proversion_from_runtime);
    assert_plan_invariants(&plan, imported_from_project);
    Ok(plan)
}

enum ResolvedSource {
    ProjectJson {
        path: PathBuf,
        display_label: String,
        also_propath: bool,
        preloaded: Option<String>,
    },
    PropathXml {
        path: PathBuf,
        display_label: String,
        preloaded: Option<String>,
    },
    Scan,
}

fn pick_source(host: &dyn Host, request: &Request<'_>) -> Result<ResolvedSource, InitError> {
    match request.source {
        SourceChoice::ScanOnly => Ok(ResolvedSource::Scan),
        SourceChoice::File(file) => classify_explicit_file(host, file),
        SourceChoice::Detect => {
            let json_path = request.dir.join("openedge-project.json");
            let propath_path = request.dir.join(".propath");
            let has_json = host.kind(&json_path) == Kind::File;
            let has_propath = host.kind(&propath_path) == Kind::File;
            if has_json {
                Ok(ResolvedSource::ProjectJson {
                    path: json_path,
                    display_label: "openedge-project.json".to_string(),
                    also_propath: has_propath,
                    preloaded: None,
                })
            } else if has_propath {
                Ok(ResolvedSource::PropathXml {
                    path: propath_path,
                    display_label: ".propath".to_string(),
                    preloaded: None,
                })
            } else {
                Ok(ResolvedSource::Scan)
            }
        }
    }
}

fn classify_explicit_file(host: &dyn Host, file: &Path) -> Result<ResolvedSource, InitError> {
    match host.kind(file) {
        Kind::File => {}
        Kind::Missing => return Err(InitError::SourceMissing(file.to_path_buf())),
        Kind::Directory | Kind::Other => {
            return Err(InitError::SourceUnreadable {
                path: file.to_path_buf(),
                reason: "is not a file".to_string(),
            });
        }
    }
    let display_label = file.display().to_string();
    let file_name = file.file_name().and_then(|n| n.to_str()).unwrap_or("");
    let ext = file.extension().and_then(|e| e.to_str()).unwrap_or("");
    if file_name.eq_ignore_ascii_case("openedge-project.json") || ext.eq_ignore_ascii_case("json") {
        return Ok(ResolvedSource::ProjectJson {
            path: file.to_path_buf(),
            display_label,
            also_propath: false,
            preloaded: None,
        });
    }
    if file_name.eq_ignore_ascii_case(".propath") {
        return Ok(ResolvedSource::PropathXml {
            path: file.to_path_buf(),
            display_label,
            preloaded: None,
        });
    }
    let text = read_utf8_source(host, file)?;
    let trimmed = text.strip_prefix('\u{FEFF}').unwrap_or(&text).trim_start();
    if trimmed.starts_with('{') {
        Ok(ResolvedSource::ProjectJson {
            path: file.to_path_buf(),
            display_label,
            also_propath: false,
            preloaded: Some(text),
        })
    } else if trimmed.starts_with('<') {
        Ok(ResolvedSource::PropathXml {
            path: file.to_path_buf(),
            display_label,
            preloaded: Some(text),
        })
    } else {
        Err(InitError::SourceKind(file.to_path_buf()))
    }
}

struct SourceInput<'a> {
    path: &'a Path,
    display_label: &'a str,
    preloaded: Option<String>,
}

fn run_project_json_input(
    host: &dyn Host,
    request: &Request<'_>,
    input: SourceInput<'_>,
    plan: &mut Plan,
) -> Result<String, InitError> {
    let text = match input.preloaded {
        Some(text) => text,
        None => read_utf8_source(host, input.path)?,
    };
    let parsed = project_json::parse(input.path, &text)?;
    let (base_dir, placement) = resolve_base_placement(host, request.dir, input.path, plan);
    let ctx = project_json::JsonContext {
        host,
        dir: request.dir,
        source_path: input.path,
        base_dir: &base_dir,
        placement: &placement,
        requested_profile: request.profile,
    };
    let result = project_json::translate(&ctx, &parsed, plan)?;
    let file_name = input
        .path
        .file_name()
        .and_then(|n| n.to_str())
        .unwrap_or("openedge-project.json")
        .to_string();
    plan.origin = Origin::ProjectJson {
        file: file_name,
        profile: result.profile.clone(),
    };
    if result.run_schema_scan {
        let scan_result = scan::scan(host, request.dir);
        scan::apply_schema_scan(host, plan, request.dir, &scan_result, true);
    }
    Ok(format!(
        "{} (profile \"{}\")",
        input.display_label, result.profile
    ))
}

fn run_propath_xml_input(
    host: &dyn Host,
    request: &Request<'_>,
    input: SourceInput<'_>,
    plan: &mut Plan,
) -> Result<String, InitError> {
    let text = match input.preloaded {
        Some(text) => text,
        None => read_utf8_source(host, input.path)?,
    };
    let doc = propath_xml::parse(&text).map_err(|err| InitError::SourceMalformed {
        path: input.path.to_path_buf(),
        message: err.to_string(),
    })?;
    let (_base_dir, placement) = resolve_base_placement(host, request.dir, input.path, plan);
    let ctx = propath_xml::TranslateContext {
        host,
        dir: request.dir,
        source_path: input.path,
        placement: &placement,
    };
    propath_xml::translate(&ctx, &doc, plan)?;
    let file_name = input
        .path
        .file_name()
        .and_then(|n| n.to_str())
        .unwrap_or(".propath")
        .to_string();
    plan.origin = Origin::PropathXml { file: file_name };
    let scan_result = scan::scan(host, request.dir);
    scan::apply_schema_scan(host, plan, request.dir, &scan_result, true);
    Ok(input.display_label.to_string())
}

fn read_utf8_source(host: &dyn Host, path: &Path) -> Result<String, InitError> {
    let bytes = host.read(path, SOURCE_BYTES_MAX).map_err(|err| match err {
        ReadError::Missing => InitError::SourceMissing(path.to_path_buf()),
        ReadError::TooLarge { .. } => InitError::SourceUnreadable {
            path: path.to_path_buf(),
            reason: "larger than 1 MiB".to_string(),
        },
        ReadError::Failed(reason) => InitError::SourceUnreadable {
            path: path.to_path_buf(),
            reason,
        },
    })?;
    String::from_utf8(bytes).map_err(|err| InitError::SourceUnreadable {
        path: path.to_path_buf(),
        reason: format!("not valid UTF-8 at byte {}", err.utf8_error().valid_up_to()),
    })
}

fn resolve_base_placement(
    host: &dyn Host,
    dir: &Path,
    file: &Path,
    plan: &mut Plan,
) -> (PathBuf, BasePlacement) {
    let file_parent = file
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."));
    let canon_root = host.canonical(dir);
    let canon_base = host.canonical(file_parent);
    if let (Some(root), Some(base)) = (&canon_root, &canon_base) {
        if let Ok(rel) = base.strip_prefix(root) {
            let mut parts = Vec::new();
            let mut usable = true;
            for component in rel.components() {
                match component.as_os_str().to_str() {
                    Some(part) if !part.chars().any(char::is_control) && !part.contains('\\') => {
                        parts.push(part);
                    }
                    _ => {
                        usable = false;
                        break;
                    }
                }
            }
            if usable {
                return (base.clone(), BasePlacement::Prefix(parts.join("/")));
            }
        }
    }
    plan.report.push(Line {
        kind: LineKind::Warning,
        text: format!(
            "{} is not below {}; its relative paths are outside the project",
            file.display(),
            dir.display()
        ),
    });
    let base_out = canon_base.unwrap_or_else(|| file_parent.to_path_buf());
    (base_out, BasePlacement::OutsideRoot)
}

fn note_ancestor_config(host: &dyn Host, dir: &Path, plan: &mut Plan) {
    let Some(canon) = host.canonical(dir) else {
        return;
    };
    let mut current = canon.parent();
    for _ in 0..256 {
        let Some(ancestor) = current else {
            break;
        };
        if host.kind(&ancestor.join("oxabl.toml")) == Kind::File {
            plan.report.push(Line {
                kind: LineKind::Note,
                text: format!(
                    "{}/oxabl.toml exists; commands below {} will use the new file",
                    ancestor.display(),
                    dir.display()
                ),
            });
            return;
        }
        current = ancestor.parent();
    }
}

fn apply_runtime(
    host: &dyn Host,
    runtime_env: Option<&RuntimeEnvironment>,
    plan: &mut Plan,
) -> bool {
    let Some(env) = runtime_env else {
        return false;
    };
    let found = runtime::find(host, env);
    if let Some(dlc_env) = &env.dlc {
        if let Some((_, reason)) = found.rejected.iter().find(|(path, _)| path == dlc_env) {
            plan.report.push(Line {
                kind: LineKind::Warning,
                text: format!(
                    "DLC={} is not an OpenEdge installation ({reason}); it was not used",
                    dlc_env.display()
                ),
            });
        }
    }
    if found.installations.is_empty() {
        if plan.preprocessor.proversion.is_none() {
            plan.report.push(Line {
                kind: LineKind::Note,
                text: "no local OpenEdge installation found; set proversion in the file"
                    .to_string(),
            });
        }
        return false;
    }
    for inst in &found.installations {
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "OpenEdge {} found at {} ({})",
                inst.release,
                inst.dlc.display(),
                inst.found_by.label()
            ),
        });
    }
    apply_first_installation(&found.installations[0], plan)
}

fn apply_first_installation(inst: &runtime::Installation, plan: &mut Plan) -> bool {
    let mut from_runtime = false;
    match &plan.preprocessor.proversion {
        None => {
            plan.preprocessor.proversion = Some(inst.proversion.clone());
            plan.preprocessor.proversion_remark =
                Some("read from the version file of the local OpenEdge installation".to_string());
            from_runtime = true;
        }
        Some(existing) if existing != &inst.proversion => {
            plan.report.push(Line {
                kind: LineKind::Warning,
                text: format!(
                    "the project says OpenEdge {existing}; the local installation is {}",
                    inst.proversion
                ),
            });
        }
        Some(_) => {}
    }
    if inst.has_sources {
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "set OXABL_DLC_SOURCES={} on this machine to resolve \"$DLC/...\" include paths",
                inst.dlc.display()
            ),
        });
    } else {
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "{} has no src directory; \"$DLC/src\" includes do not resolve from it",
                inst.dlc.display()
            ),
        });
    }
    if let Some(exe) = &inst.executable {
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "a worker command for this machine, for a --config-overlay file: \
                 [{}, \"-b\", \"-q\", \"-p\", \"{{program}}\"]",
                render::toml_string(&exe.display().to_string())
            ),
        });
    }
    from_runtime
}

fn prepend_summary_lines(plan: &mut Plan, source_line: String, proversion_from_runtime: bool) {
    let mut head = Vec::new();
    head.push(Line {
        kind: LineKind::Source,
        text: source_line,
    });
    let name_suffix = match plan.origin {
        Origin::Scan | Origin::PropathXml { .. } => " (the directory name)",
        Origin::ProjectJson { .. } => "",
    };
    head.push(Line {
        kind: LineKind::Imported,
        text: format!(
            "workspace.name = {}{name_suffix}",
            render::toml_string(&plan.name)
        ),
    });
    push_count_line(
        &mut head,
        "workspace.sources.directories",
        &plan.directories,
    );
    push_count_line(
        &mut head,
        "workspace.sources.include_paths",
        &plan.include_paths,
    );
    if let Some(exts) = &plan.root_extensions {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.sources.root_extensions = {}",
                format_count(exts.len())
            ),
        });
    }
    if !plan.exclude.is_empty() {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.sources.exclude = {}",
                format_count(plan.exclude.len())
            ),
        });
    }
    if let Some(enc) = plan.encoding {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.sources.encoding = {}",
                render::toml_string(enc.name())
            ),
        });
    }
    push_count_line(&mut head, "workspace.schema.files", &plan.schema_files);
    if !plan.schema_databases.is_empty() {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.schema.database = {}",
                format_count(plan.schema_databases.len())
            ),
        });
    }
    push_preprocessor_summary(&mut head, plan, proversion_from_runtime);
    head.append(&mut plan.report);
    plan.report = head;
}

fn push_preprocessor_summary(head: &mut Vec<Line>, plan: &Plan, proversion_from_runtime: bool) {
    let env = &plan.preprocessor;
    if let Some(ver) = &env.proversion {
        let suffix = if proversion_from_runtime {
            " (local installation)"
        } else {
            ""
        };
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.preprocessor.proversion = {}{suffix}",
                render::toml_string(ver)
            ),
        });
    }
    if let Some(opsys) = env.opsys {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.preprocessor.opsys = {}",
                render::toml_string(opsys)
            ),
        });
    }
    if let Some(ws) = &env.window_system {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.preprocessor.window-system = {}",
                render::toml_string(ws)
            ),
        });
    }
    if let Some(batch) = env.batch_mode {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!("workspace.preprocessor.batch-mode = {batch}"),
        });
    }
    if let Some(arch) = env.process_architecture {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!("workspace.preprocessor.process-architecture = {arch}"),
        });
    }
    if let Some(dbs) = &env.databases {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.preprocessor.databases = {}",
                format_count(dbs.len())
            ),
        });
    }
    if !env.aliases.is_empty() {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!(
                "workspace.preprocessor.aliases = {}",
                format_count(env.aliases.len())
            ),
        });
    }
}

fn push_count_line(head: &mut Vec<Line>, key: &str, entries: &[Entry]) {
    let active = entries.iter().filter(|e| e.active).count();
    if active > 0 {
        head.push(Line {
            kind: LineKind::Imported,
            text: format!("{key} = {}", format_count(active)),
        });
    }
}

fn format_count(count: usize) -> String {
    if count == 1 {
        "1 entry".to_string()
    } else {
        format!("{count} entries")
    }
}

fn assert_plan_invariants(plan: &Plan, imported_from_project: bool) {
    assert!(!plan.report.is_empty());
    assert_eq!(plan.report[0].kind, LineKind::Source);
    let source_lines = plan
        .report
        .iter()
        .filter(|line| line.kind == LineKind::Source)
        .count();
    assert_eq!(source_lines, 1);
    if imported_from_project {
        for dir in plan.directories.iter().filter(|e| e.active) {
            assert!(
                plan.include_paths
                    .iter()
                    .any(|inc| inc.active && inc.value == dir.value)
            );
        }
    }
}

pub(crate) fn directory_name(host: &dyn Host, dir: &Path) -> String {
    let candidate = host
        .canonical(dir)
        .and_then(|p| {
            p.file_name()
                .and_then(|n| n.to_str())
                .map(ToOwned::to_owned)
        })
        .or_else(|| {
            dir.file_name()
                .and_then(|n| n.to_str())
                .map(ToOwned::to_owned)
        });
    match candidate {
        Some(name) => sanitize_name(&name),
        None => "workspace".to_string(),
    }
}

pub(crate) fn format_bounded_list(items: &[&str]) -> String {
    let joined = items.join(", ");
    if joined.len() <= 200 {
        joined
    } else {
        format!("{}...", render::comment_text(&joined))
    }
}

pub(crate) fn sanitize_name(raw: &str) -> String {
    let mut out = String::new();
    for ch in raw.trim().chars() {
        if ch.is_control() {
            continue;
        }
        if out.len() + ch.len_utf8() > NAME_BYTES_MAX {
            break;
        }
        out.push(ch);
    }
    if out.is_empty() {
        "workspace".to_string()
    } else {
        out
    }
}

pub(crate) fn register_external_library(plan: &mut Plan, path: &str) -> String {
    let stem = Path::new(path)
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("library");
    let mut base: String = stem
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '_' || c == '-' {
                c
            } else {
                '-'
            }
        })
        .collect();
    if base.is_empty() {
        base.push_str("library");
    }
    let mut candidate = base.clone();
    if plan
        .build
        .libraries
        .iter()
        .any(|(name, _)| name == &candidate)
    {
        for suffix in 2..=BUILD_PATH_ENTRIES_MAX + 2 {
            let next = format!("{base}-{suffix}");
            if !plan.build.libraries.iter().any(|(name, _)| name == &next) {
                candidate = next;
                break;
            }
        }
    }
    plan.build
        .libraries
        .push((candidate.clone(), path.to_string()));
    candidate
}

pub(crate) fn apply_build_output_suggestions(plan: &mut Plan, outputs: &[Option<PathClass>]) {
    if outputs.is_empty() {
        return;
    }
    if outputs.iter().all(Option::is_none) {
        plan.build.beside_source = true;
        plan.report.push(Line {
            kind: LineKind::Suggested,
            text: "build.rcode = \"beside-source\" (no build directory in the project)".to_string(),
        });
        return;
    }
    let mut distinct: BTreeSet<&str> = BTreeSet::new();
    for item in outputs {
        match item {
            Some(PathClass::Portable(val) | PathClass::Outside(val)) => {
                distinct.insert(val.as_str());
            }
            Some(PathClass::Rejected(_)) | None => {
                distinct.insert("");
            }
        }
    }
    if distinct.len() == 1 {
        if let Some(Some(PathClass::Portable(only))) = outputs.first() {
            if !is_dlc_path(only) && only != "." {
                plan.build.output = Some(only.clone());
                plan.report.push(Line {
                    kind: LineKind::Suggested,
                    text: format!("build.output = \"{only}\" (a comment in the file)"),
                });
                return;
            }
        }
    }
    if distinct.len() > 1 {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: format!(
                "the source entries use {} build directories; oxabl has one [build].output",
                distinct.len()
            ),
        });
    } else {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: "the project's build directory is not a portable directory below the project"
                .to_string(),
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::init::host::test_host::MemoryHost;

    #[test]
    fn plan_sniffs_from_file_notes_ancestor_and_dedups_libraries() {
        let mut host = MemoryHost::new();
        host.add_file("/root/oxabl.toml", b"[workspace]\nname = \"parent\"\n");
        host.add_dir("/root/app/src");
        host.add_file(
            "/root/app/custom.cfg",
            br#"{"name":"app","buildPath":[
                {"type":"source","path":"src"},
                {"type":"propath","path":"/opt/a/util.pl"},
                {"type":"propath","path":"/opt/b/util.pl"}
            ]}"#,
        );
        let req = Request {
            dir: Path::new("/root/app"),
            source: SourceChoice::File(Path::new("/root/app/custom.cfg")),
            profile: None,
            runtime: None,
        };
        let built = plan(&host, &req).unwrap();
        assert_eq!(built.build.libraries.len(), 2);
        assert_eq!(built.build.libraries[0].0, "util");
        assert_eq!(built.build.libraries[1].0, "util-2");
        assert!(
            built
                .report
                .iter()
                .any(|l| l.text.contains("oxabl.toml exists"))
        );
        verify(&render(&built), &built).unwrap();

        // --from pointing to a directory reports "is not a file".
        let dir_req = Request {
            dir: Path::new("/root/app"),
            source: SourceChoice::File(Path::new("/root/app/src")),
            profile: None,
            runtime: None,
        };
        let err = plan(&host, &dir_req).unwrap_err();
        assert!(err.to_string().contains("is not a file"), "{err}");
    }

    #[test]
    fn hostile_inputs_never_panic_and_every_ok_plan_passes_verify() {
        let json_cases = [
            r#"{"name":"x","dbConnections":[],"buildPath":[{"type":"source","path":"src","excludes":"a\tb"}]}"#,
            r#"{"name":"x","dbConnections":[],"mainFileExtensions":["p\u0001","cls"]}"#,
            r#"{"name":"x","dbConnections":[],"buildPath":[{"type":"propath","path":"./c:x"}]}"#,
            r#"{"name":"x","dbConnections":[],"buildPath":[{"type":"propath","path":"./$DLC/x"}]}"#,
            r#"{"name":"x","dbConnections":[],"buildPath":[{"type":"propath","path":"$LIB:foo"}]}"#,
            r#"{"name":"x","dbConnections":[],"buildPath":[{"type":"propath","path":"src/données"}]}"#,
            r#"{"name":"x","dbConnections":["-db x -P hunter2"]}"#,
            r#"{"name":"x","dbConnections":"-db x -P hunter2"}"#,
        ];
        for sample in json_cases {
            let mut host = MemoryHost::new();
            host.add_dir("/p/src");
            host.add_file("/p/openedge-project.json", sample.as_bytes());
            let req = Request {
                dir: Path::new("/p"),
                source: SourceChoice::Detect,
                profile: None,
                runtime: None,
            };
            match plan(&host, &req) {
                Ok(built) => {
                    let rendered = render(&built);
                    verify(&rendered, &built).unwrap();
                    assert!(!rendered.contains("hunter2"));
                }
                Err(err) => {
                    assert!(!err.to_string().contains("hunter2"), "{err}");
                }
            }
        }

        // Max-size 512 source entries of 1024 bytes still passes verify() cleanly.
        let mut big_host = MemoryHost::new();
        big_host.add_dir("/big");
        let entries: String = (0..BUILD_PATH_ENTRIES_MAX)
            .map(|i| {
                let pad = "a".repeat(900);
                format!("{{\"type\":\"source\",\"path\":\"d{i:03}_{pad}\"}}")
            })
            .collect::<Vec<_>>()
            .join(",");
        big_host.add_file(
            "/big/openedge-project.json",
            format!("{{\"name\":\"big\",\"dbConnections\":[],\"buildPath\":[{entries}]}}"),
        );
        let big_req = Request {
            dir: Path::new("/big"),
            source: SourceChoice::Detect,
            profile: None,
            runtime: None,
        };
        let big_plan = plan(&big_host, &big_req).unwrap();
        verify(&render(&big_plan), &big_plan).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn from_subdir_with_control_or_backslash_falls_back_without_panicking() {
        for sub in ["a\nb", "a\\b"] {
            let mut host = MemoryHost::new();
            let sub_dir = format!("/p/{sub}");
            let from_file = format!("{sub_dir}/openedge-project.json");
            host.add_dir("/p");
            host.add_dir(&sub_dir);
            host.add_file(
                &from_file,
                br#"{"name":"p","dbConnections":[],"buildPath":[{"type":"source","path":"src"}]}"#,
            );
            let req = Request {
                dir: Path::new("/p"),
                source: SourceChoice::File(Path::new(&from_file)),
                profile: None,
                runtime: None,
            };
            let built = plan(&host, &req).unwrap();
            let rendered = render(&built);
            verify(&rendered, &built).unwrap();
            assert!(built.directories.is_empty());
            assert!(built.report.iter().any(|l| {
                l.kind == LineKind::Warning && l.text.contains("outside the project")
            }));
        }
    }
}
