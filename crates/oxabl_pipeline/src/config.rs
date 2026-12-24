//! One resolution of `oxabl.toml` into everything a pipeline run needs (R6),
//! with non-fatal problems handed back as data rather than printed or dropped
//! (R7).
//!
//! # Why this replaces three helpers (KTD3)
//!
//! `oxabl_workspace` grew one `resolved_*` helper per configuration surface —
//! `resolved_include_paths`, `resolved_lint_config`, `resolved_style` — and each
//! one independently absolutizes its anchor, walks up for `oxabl.toml`, and
//! parses the file again. A client that wants two surfaces parses twice; today
//! `analyze --preprocess` does exactly that. Worse, each helper reports a
//! malformed config through its own `Option<String>`, so the *same* parse error
//! is surfaced once per helper the client happens to call — and the LSP, which
//! calls them and ignores the error slot, surfaces it zero times while the CLI
//! prints it as `warning:`.
//!
//! [`PipelineConfig::resolve`] finds the root once, reads the file once, and
//! derives every surface from that single parsed value. Whether a warning is
//! printed to stderr, published as an LSP diagnostic, or logged to the browser
//! console then becomes a client's decision, not an accident of which helper it
//! reached for.
//!
//! # The parse/derive split
//!
//! [`PipelineConfig::resolve`] does the I/O — root discovery, file read, TOML
//! parse — and then delegates every derivation to [`resolve_from_config`], which
//! takes an already-parsed [`WorkspaceConfig`]. Re-parsing is therefore
//! impossible *by construction* rather than by discipline, and the derivation
//! rules are testable without a config file at all.
//!
//! The split also sidesteps a dependency this unit has no business widening:
//! `find_workspace_root` and `WorkspaceConfig::from_path` are bound to the real
//! filesystem and are called by both the CLI and the LSP, so threading a
//! `FileSystem` through them is a change with its own blast radius. Keeping the
//! I/O in the thin outer layer leaves that for another day.

use std::borrow::Cow;
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::sync::{Arc, OnceLock};

use oxabl_common::{
    Diagnostic, FieldClass, FieldClasses, FieldPattern, LintSeverityMap, QUALIFIED_WRITER_KEY,
};
use oxabl_dotnet::DotnetCatalog;
use oxabl_index::search::normalize_lexically;
use oxabl_semantic::ClassFile;

use crate::dotnet::DotnetTypes;
use crate::layout::{LayoutInput, SchemaLayout, declared_databases};
use oxabl_schema::{
    DatabaseId, DatabaseScope, Lookup, MULTI_DATABASE_BUILD, Schema, SchemaCache, SchemaLoader,
    Table, TableId,
};
use oxabl_semantic::builtin::Catalog;
use oxabl_style::StyleGuide;
use oxabl_workspace::{
    BaselineConfig, ClassPatterns, ClassesConfig, EncodedFileSystem, Excludes, FeaturesConfig,
    IncludeEntry, LintConfig, PreprocessorConfig, RejectedLintPattern, RoutesConfig,
    SourceDecoding, UnusedConfig, WorkspaceConfig, default_root_extensions, default_run_extensions,
    dlc_sources, dlc_sources_from_environment, find_workspace_root, include_entry,
    normalize_root_extensions, normalize_run_extensions,
};

/// A non-fatal problem hit while resolving configuration.
///
/// Returned as data (R7) so each client decides how — and whether — to surface
/// it. None of these stops a run: every one degrades to a documented default.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum ConfigWarning {
    /// An `oxabl.toml` was found but could not be read or parsed (including an
    /// unknown key in `[workspace.style]` or `[workspace.preprocessor]`, which
    /// use `deny_unknown_fields`, or a `[workspace.lint]` value that is not a
    /// severity). Every configured surface degrades to its
    /// default; caller overrides still apply. The one exception is
    /// [`PipelineConfig::features`], which counts as off: a project that turned
    /// a feature off must not get it back from a typo.
    ///
    /// Exactly one of these is produced per resolution, however many surfaces
    /// the bad file would have fed.
    Config(String),

    /// A `.df` schema file produced a load diagnostic. The schema is still used:
    /// a partially-loaded schema drives resolution better than none.
    Schema(Diagnostic),

    /// A schema *directory* yielded nothing to load — it holds no `.df` file, or
    /// it could not be read at all.
    ///
    /// Unlike [`Schema`](Self::Schema) this one comes with `schema_loaded =
    /// false`, because there is no schema: the overwhelmingly likely cause is a
    /// typo in `--schema`, and treating the miss as an empty-but-present schema
    /// makes every table reference in the tree an `undefined-symbol` error and
    /// every field an `unknown-table-or-field` — a flood of findings about
    /// correct code with nothing naming the real cause.
    ///
    /// An explicitly *named* `.df` file that happens to declare no tables is a
    /// different thing and stays loaded: that is stated user intent, and it is the
    /// distinction `schema_loaded` exists to keep.
    SchemaPath(String),

    /// A `[workspace.sources].run_extensions` entry that no file name can end in
    /// (empty, or holding a path separator). The entry is dropped; without this
    /// warning a bare `RUN` name would simply stop linking.
    RunExtension(String),

    /// A `[workspace.sources].root_extensions` entry that cannot name a root
    /// (empty, holding a path separator, or `i`: an include fragment is never a
    /// root). The entry is dropped.
    RootExtension(String),

    /// A `[workspace.lint]` entry that cannot take effect: a rule or group name
    /// the rule registry does not know, a toggle of the always-on `default`
    /// group, or an override pattern that is not a valid glob. The entry is
    /// ignored and the rest of the table applies.
    Lint(String),

    /// A `[workspace.sources].exclude` pattern that is not a glob. The pattern is
    /// dropped and the rest of the list still applies.
    SourceExclude(String),

    /// The file that `[workspace.schema].classes` names cannot be used: it is
    /// missing, or holds a class that oxabl does not know. A configuration
    /// error, but the rest of `oxabl.toml` applies.
    Classes(String),

    /// The catalog of .NET types that `[dotnet].catalog` names could not be
    /// read or is not a catalog. The run goes on with no catalog, so no .NET
    /// type is judged, which is the answer that a missing catalog gives.
    Dotnet(String),
}

impl std::fmt::Display for ConfigWarning {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ConfigWarning::Config(msg) | ConfigWarning::Classes(msg) => write!(f, "{msg}"),
            ConfigWarning::Schema(d) => write!(f, "schema: [{}] {}", d.code.0, d.message),
            ConfigWarning::SchemaPath(msg) => write!(f, "schema: {msg}"),
            ConfigWarning::RunExtension(entry) => write!(
                f,
                "run_extensions: ignoring `{entry}`, which cannot be a file extension"
            ),
            ConfigWarning::RootExtension(entry) => write!(
                f,
                "root_extensions: ignoring `{entry}`, which cannot be a root file extension"
            ),
            ConfigWarning::Lint(msg) => write!(f, "lint: {msg}"),
            ConfigWarning::SourceExclude(msg) => write!(f, "{msg}"),
            ConfigWarning::Dotnet(msg) => write!(f, "dotnet: {msg}"),
        }
    }
}

/// Caller-supplied values that outrank `oxabl.toml`.
///
/// These are exactly what the CLI flags supply today — `-I`, `--schema`,
/// `--style` — modelled as a struct rather than a positional list so a new flag
/// is an added field, not a signature break. This is the shape the umbrella's
/// `AnalyzeOptions` already uses for the same reason.
#[derive(Debug, Clone, Default)]
pub struct ConfigOverrides {
    /// Include search directories from `-I` flags, in the order given. These
    /// precede the config's own paths (first-match-wins PROPATH), so an explicit
    /// flag shadows a config entry for the same include name.
    pub include_paths: Vec<PathBuf>,

    /// A `--schema` path: a single `.df` file, or a directory whose `.df` files
    /// are all loaded. When present it replaces `[workspace.schema].files`
    /// outright rather than adding to it.
    pub schema_path: Option<PathBuf>,

    /// A `--style` selection. `--style` names a *whole* guide (a preset or a
    /// TOML file, resolved by the caller), so when present it wins outright and
    /// does not merge with `[workspace.style]`.
    pub style: Option<StyleGuide>,

    /// The value of `OXABL_DLC_SOURCES`, which outranks `[workspace.sources].dlc`.
    /// Resolution reads no process environment, so a client that honors the
    /// variable sets this field (see [`ConfigOverrides::from_environment`]).
    pub dlc_sources: Option<PathBuf>,

    /// Load the schema as one database, with no warning about its layout: for a
    /// client with one name space only.
    pub single_schema: bool,
}

impl ConfigOverrides {
    /// No override but the ones the process environment gives: what a client
    /// with no flags passes to the resolution. The one place that reads
    /// `OXABL_DLC_SOURCES` for the pipeline.
    pub fn from_environment() -> Self {
        ConfigOverrides {
            dlc_sources: dlc_sources_from_environment(),
            ..ConfigOverrides::default()
        }
    }
}

/// Everything a pipeline run needs, resolved once.
///
/// Construct with [`PipelineConfig::resolve`]; the fields are public so a client
/// with an unusual source of truth (a test, the browser, which has no
/// filesystem to discover a config on) can build one directly.
#[derive(Debug, Clone)]
pub struct PipelineConfig {
    /// Absolute include search directories, first-match-wins, duplicate-free.
    pub include_paths: Vec<PathBuf>,

    /// Directories under [`include_paths`](Self::include_paths) that came from a
    /// `$DLC` entry (`$DLC` or `$DLC/...`). Class-listing walks skip them because
    /// `$DLC` holds OpenEdge's shipped `.r` files and its classes are already
    /// covered by the built-in catalog and shipped-namespace rules.
    pub dlc_include_paths: Vec<PathBuf>,

    /// The host folder with the OpenEdge sources (`[workspace.sources].dlc`, or
    /// `OXABL_DLC_SOURCES` over it), as an absolute path. Besides the `$DLC`
    /// include entries, the class files of the `OpenEdge.*` and `Ccs.*` built-in
    /// types are read from it, at `<package path>.cls`. `None` when neither is set.
    pub dlc_sources: Option<PathBuf>,

    /// Search directories resolved against each root file's directory and
    /// searched before [`include_paths`](Self::include_paths)
    /// (`[workspace.sources].root_relative_include_paths`), as written. Default
    /// empty. See [`include_paths_for`](Self::include_paths_for).
    pub root_relative_include_paths: Vec<PathBuf>,

    /// Lint settings lowered from `[workspace.lint]`: rule severities, group
    /// toggles and per-directory overrides anchored at the workspace root.
    /// [`LintPipeline`](crate::LintPipeline) resolves them per file.
    pub lint_severities: LintSeverityMap,

    /// The resolved formatter style.
    pub style: StyleGuide,

    /// The schema driving schema-backed resolution.
    pub schema: Schema,

    /// The `.df` files the configuration names, in load order: the files that
    /// [`schema`](Self::schema) was folded from, and the files a Skip
    /// resolution would fold. Directories are expanded and a file named twice
    /// is listed once, as the loader reads them. Empty with no `.df` named.
    /// The `.df` rules read this list to fold the files before the one they
    /// check.
    pub schema_files: Vec<PathBuf>,

    /// Whether a schema was actually loaded.
    ///
    /// Kept **explicit** rather than derived from [`Schema::is_empty`] so a
    /// syntactically valid but empty `.df` still reads as loaded to
    /// schema-dependent diagnostics: "the user gave us a schema and it declares
    /// no tables" is a different fact from "the user gave us no schema", and only
    /// the second should keep `unknown-table-or-field` silent.
    pub schema_loaded: bool,

    /// How [`schema_files`](Self::schema_files) divide into databases.
    pub schema_layout: SchemaLayout,

    /// The compile environment the preprocessor answers its predefined names
    /// from (`[workspace.preprocessor]`).
    ///
    /// Every client that builds a config without an `oxabl.toml` gets
    /// [`PreprocessorConfig::default`], so an `&IF` over `{&OPSYS}` takes the
    /// same branch in the browser as in the CLI.
    pub preprocessor: PreprocessorConfig,

    /// Extensions an extensionless `RUN` target is tried with, in order and
    /// without the dot (`[workspace.sources].run_extensions`). Default `p`, `w`.
    pub run_extensions: Vec<String>,

    /// Resolve classes and `RUN` targets ignoring case when the exact spellings
    /// miss (`[workspace.sources].case_insensitive_lookup`). Default `false`.
    pub case_insensitive_lookup: bool,

    /// How source files read from disk become text
    /// (`[workspace.sources].encoding` and `fallback_encoding`). Default UTF-8.
    /// [`file_system`](Self::file_system) builds the filesystem that honours it.
    pub decoding: SourceDecoding,

    /// Extensions that make a file in a walked directory an ABL root, without the
    /// dot (`[workspace.sources].root_extensions`). Default `p`, `w`, `cls`, `v`.
    pub root_extensions: Vec<String>,

    /// The files and directories a workspace walk skips
    /// (`[workspace.sources].exclude`), relative to
    /// [`config_root`](Self::config_root). Empty when no `oxabl.toml` was found.
    pub source_excludes: Excludes,

    /// The directory that holds the `oxabl.toml` this configuration came from.
    /// `None` when no config file was found. The patterns of
    /// [`source_excludes`](Self::source_excludes) are relative to it.
    pub config_root: Option<PathBuf>,

    /// Which features the project uses (`[workspace.features]`). Both on
    /// without an `oxabl.toml` (off for an editor, see
    /// [`resolve_for_editor`](Self::resolve_for_editor)), both off with one that
    /// was rejected. Read by every client: the CLI, the language server and the
    /// daemon.
    pub features: FeaturesConfig,

    /// How `oxabl check` treats its baseline file (`[workspace.baseline]`).
    pub baseline: BaselineConfig,

    /// The entry points that `oxabl unused` leaves out (`[workspace.unused]`).
    pub unused: UnusedConfig,

    /// Where `oxabl doc` finds the HTTP routes (`[routes]`).
    pub routes: RoutesConfig,

    /// Whether the workspace may name .NET assemblies (`-assemblies` in a
    /// command or a parameter file it names, or an `assemblies.xml` file in the
    /// workspace root). A parameter file that cannot be read counts as one that
    /// names assemblies.
    pub has_assemblies: bool,

    /// Whether `[workspace.sources].include_paths` names an entry that oxabl
    /// cannot list: a `$LIB:<name>` with no usable `[workspace.libraries]`
    /// declaration, or an unresolved `$DLC` entry.
    pub has_unlisted_include_paths: bool,

    /// Lower-cased class name prefixes from `[build.external_packages]` and
    /// from the declared libraries of `[workspace.libraries]` that external
    /// libraries may supply.
    pub external_packages: Vec<String>,

    /// The class files that `[build].entry_classes` lists, as absolute paths.
    pub entry_classes: BTreeSet<PathBuf>,

    /// The catalog of .NET types (`[dotnet].catalog`), read once with the rest
    /// of the configuration and shared by every analysis that borrows it. `None`
    /// when none is configured or it could not be read: no .NET type is then
    /// known, and none is judged.
    pub dotnet: Option<Arc<DotnetTypes>>,
}

impl Default for PipelineConfig {
    /// The configuration of a project with no `oxabl.toml`: no include paths, the
    /// default lint settings, the safe non-mangling base style, and no schema.
    ///
    /// # One table of default severities (R19)
    ///
    /// Every client must give the same answer for the same input, so default
    /// severities live in one place: each rule's registry entry in `oxabl_lint`.
    /// Both this value and [`resolve`](PipelineConfig::resolve) with no config
    /// file lower [`LintConfig::default`], which configures nothing, so both
    /// report each rule at its registry default.
    fn default() -> Self {
        PipelineConfig {
            include_paths: Vec::new(),
            dlc_include_paths: Vec::new(),
            dlc_sources: None,
            root_relative_include_paths: Vec::new(),
            lint_severities: LintConfig::default().to_severity_map(),
            style: StyleGuide::default_base(),
            schema: Schema::empty(),
            schema_files: Vec::new(),
            schema_loaded: false,
            schema_layout: SchemaLayout::Single,
            preprocessor: PreprocessorConfig::default(),
            run_extensions: default_run_extensions(),
            case_insensitive_lookup: false,
            decoding: SourceDecoding::default(),
            root_extensions: default_root_extensions(),
            source_excludes: Excludes::default(),
            config_root: None,
            features: FeaturesConfig::default(),
            baseline: BaselineConfig::default(),
            unused: UnusedConfig::default(),
            routes: RoutesConfig::default(),
            has_assemblies: false,
            has_unlisted_include_paths: false,
            external_packages: Vec::new(),
            entry_classes: BTreeSet::new(),
            dotnet: None,
        }
    }
}

impl PipelineConfig {
    /// The directory the `[workspace.sources].exclude` patterns are relative to.
    /// `fallback` is the workspace root a caller walks, used when this
    /// configuration came from no `oxabl.toml`.
    pub fn exclude_root<'a>(&'a self, fallback: &'a Path) -> &'a Path {
        self.config_root.as_deref().unwrap_or(fallback)
    }

    /// The disk filesystem for this configuration: every file it reads is decoded
    /// as [`decoding`](Self::decoding).
    pub fn file_system(&self) -> EncodedFileSystem {
        EncodedFileSystem::new(self.decoding)
    }

    /// The search paths of the file at `file` with the text `source`: each
    /// root-relative path resolved against its base directory
    /// ([`search_base`](Self::search_base)), then
    /// [`include_paths`](Self::include_paths), each once. The include paths
    /// alone with no file or no root-relative path.
    pub fn include_paths_for(&self, file: Option<&Path>, source: &str) -> Cow<'_, [PathBuf]> {
        self.include_paths_from(self.search_base(file, source).as_deref())
    }

    /// The search paths of `file` to walk when listing workspace `.cls` files:
    /// [`include_paths_for`](Self::include_paths_for) without directories that
    /// came from `$DLC`.
    pub fn class_listing_paths_for(&self, file: Option<&Path>, source: &str) -> Cow<'_, [PathBuf]> {
        if self.dlc_include_paths.is_empty() {
            return self.include_paths_for(file, source);
        }
        let entries = self.include_paths_for(file, source);
        let kept: Vec<PathBuf> = entries
            .iter()
            .filter(|path| !self.dlc_include_paths.contains(*path))
            .cloned()
            .collect();
        assert!(kept.len() <= entries.len());
        Cow::Owned(kept)
    }

    /// The directory the root-relative paths of the file at `file` with the
    /// text `source` are resolved against: its own directory, or for a class
    /// its package root, as the compiler searches
    /// ([`search_base`](oxabl_index::search::search_base)). `None` with no file
    /// or no root-relative path.
    pub fn search_base(&self, file: Option<&Path>, source: &str) -> Option<PathBuf> {
        let file = file.filter(|_| !self.root_relative_include_paths.is_empty())?;
        oxabl_index::search::search_base(file, source)
    }

    /// [`include_paths_for`](Self::include_paths_for) for a file whose base
    /// directory is `base`.
    pub fn include_paths_from(&self, base: Option<&Path>) -> Cow<'_, [PathBuf]> {
        match base {
            Some(base) if !self.root_relative_include_paths.is_empty() => {
                Cow::Owned(oxabl_index::search::root_include_paths(
                    Some(base),
                    &self.root_relative_include_paths,
                    &self.include_paths,
                ))
            }
            _ => Cow::Borrowed(&self.include_paths),
        }
    }

    /// Where the class file at `file` sits on [`include_paths`](Self::include_paths);
    /// see [`ClassFile::new`]. The root-relative paths do not count: they
    /// follow the file, so they would hold every file at its own name.
    pub fn class_file(&self, file: &Path) -> Option<ClassFile> {
        if self.include_paths.is_empty() {
            return None;
        }
        let file = normalize_lexically(&std::path::absolute(file).ok()?);
        let entries: Vec<PathBuf> = self
            .include_paths
            .iter()
            .map(|entry| normalize_lexically(entry))
            .collect();
        let listed = self.entry_classes.contains(&file);
        let class_file = ClassFile::new(&file, &entries)?;
        Some(match listed {
            true => class_file.as_entry_class(),
            false => class_file,
        })
    }

    /// Whether any file has a search path: an include path or a root-relative
    /// one.
    pub fn searches_any_path(&self) -> bool {
        !self.include_paths.is_empty() || !self.root_relative_include_paths.is_empty()
    }

    /// Whether the workspace can hold classes that oxabl cannot see through its
    /// source listing: .NET assemblies or unlisted include path entries
    /// (an undeclared `$LIB:` or an unresolved `$DLC`).
    pub fn class_listing_opaque(&self) -> bool {
        self.has_assemblies || self.has_unlisted_include_paths
    }

    /// Whether `proversion` names a later OpenEdge than the catalog of built-in types.
    pub fn builtin_catalog_behind(&self) -> bool {
        let proversion = self.preprocessor.proversion.as_deref();
        proversion.is_some_and(|version| Catalog::shipped().is_behind(version))
    }

    /// Resolve configuration for a run anchored at `anchor`, which may be the
    /// file or the directory the client was pointed at — both resolve
    /// identically, since a file anchor starts the ancestor walk at its parent.
    ///
    /// Reads `oxabl.toml` **once**: the nearest ancestor of `anchor` holding one
    /// wins (the same discovery rule `cargo`, `rustfmt`, and `tsc` use), and the
    /// parsed value feeds every surface via [`resolve_from_config`]. With no
    /// `oxabl.toml` anywhere above `anchor`, the overrides are applied to
    /// [`PipelineConfig::default`] and no warning is produced — an
    /// unconfigured project is not a misconfigured one.
    ///
    /// Precedence throughout is caller-overrides-first (R6): include paths are
    /// `[flags…, config…]`, `--schema` replaces the configured `.df` set, and
    /// `--style` replaces the configured style guide.
    ///
    /// Warnings are non-fatal by construction — a malformed `oxabl.toml` yields
    /// defaults plus one [`ConfigWarning::Config`], never an error.
    pub fn resolve(anchor: &Path, overrides: &ConfigOverrides) -> (Self, Vec<ConfigWarning>) {
        let resolved = resolve_at(anchor, overrides, SchemaLoading::Load, false);
        (resolved.config, resolved.warnings)
    }

    /// Like [`resolve`](Self::resolve), also returning the [`ConfigInputs`]
    /// consulted on disk so a daemon can stamp them and reuse the loaded
    /// configuration and schema across incremental passes.
    pub fn resolve_with_inputs(
        anchor: &Path,
        overrides: &ConfigOverrides,
    ) -> (Self, Vec<ConfigWarning>, ConfigInputs) {
        let resolved = resolve_at(anchor, overrides, SchemaLoading::Load, false);
        (resolved.config, resolved.warnings, resolved.inputs)
    }

    /// [`resolve`](Self::resolve) for an editor. With no `oxabl.toml` above the
    /// anchor, both [`features`](Self::features) are off: an editor offers only
    /// what needs no setup (the outline) until a project opts in with an
    /// `oxabl.toml`, so installing the CLI never starts formatting or linting
    /// code that no project asked for.
    pub fn resolve_for_editor(
        anchor: &Path,
        overrides: &ConfigOverrides,
    ) -> (Self, Vec<ConfigWarning>) {
        let (config, warnings, _) = resolve_for_editor_at(anchor, overrides, false);
        (config, warnings)
    }

    /// [`resolve_for_editor`](Self::resolve_for_editor), and the
    /// [`ConfiguredInputs`] of the same read of `oxabl.toml`.
    pub fn resolve_for_editor_with_inputs(
        anchor: &Path,
        overrides: &ConfigOverrides,
    ) -> (Self, Vec<ConfigWarning>, ConfiguredInputs) {
        resolve_for_editor_at(anchor, overrides, true)
    }

    /// Resolve everything except the schema, which stays [`Schema::empty`] with
    /// `schema_loaded = false` — no `.df` is opened and no schema warning is
    /// produced (D2).
    ///
    /// For a client whose pipeline cannot consume a schema at all.
    /// [`FormatPipeline`](crate::FormatPipeline) takes a [`StyleGuide`] and
    /// nothing else, so under [`resolve`](Self::resolve) `oxabl format` parsed
    /// every configured `.df` per invocation and printed `warning: schema:` lines
    /// about problems it had no way to act on — on the command most likely to be
    /// wired to save-on-write.
    ///
    /// This is *not* a lighter `resolve` to reach for when the schema is merely
    /// unlikely to be needed: a caller that might read `schema`/`schema_loaded`
    /// would silently see "no schema configured" here. The name says style
    /// because that is the surface it is for.
    pub fn resolve_style_only(
        anchor: &Path,
        overrides: &ConfigOverrides,
    ) -> (Self, Vec<ConfigWarning>) {
        let resolved = resolve_at(anchor, overrides, SchemaLoading::Skip, false);
        (resolved.config, resolved.warnings)
    }
}

/// Files and directories read when resolving a [`PipelineConfig`], so a
/// long-lived daemon can stamp them and reuse the resolved configuration and
/// loaded schema while none of them have changed on disk.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConfigInputs {
    /// Nearest ancestor directory holding `oxabl.toml`, if any.
    pub config_root: Option<PathBuf>,
    /// Files and directories consulted during resolution (`oxabl.toml`,
    /// configured schema entries, expanded `.df` files, and the parameter files
    /// of the commands).
    pub paths: Vec<PathBuf>,
}

impl ConfigInputs {
    /// Discover the configuration root for `anchor` using the same rule as
    /// [`PipelineConfig::resolve`].
    pub fn discover_root(anchor: &Path) -> Option<PathBuf> {
        let dir = start_dir(anchor);
        find_workspace_root(&dir)
    }
}

/// Collect the filesystem paths that [`resolve_at`] reads for `root`, the
/// schema `expansion` of its parsed configuration, the `catalog` of .NET types
/// and the parameter files its commands name, without re-parsing any `.df`
/// file.
fn collect_config_inputs(
    root: Option<&Path>,
    expansion: Option<&SchemaExpansion>,
    catalog: Option<PathBuf>,
    parameter_files: &[PathBuf],
) -> ConfigInputs {
    let mut paths = Vec::new();
    let mut seen = std::collections::HashSet::new();
    let mut push_unique = |path: PathBuf| {
        if seen.insert(path.clone()) {
            paths.push(path);
        }
    };
    if let Some(root) = root {
        push_unique(root.join("oxabl.toml"));
        push_unique(root.join("assemblies.xml"));
        if let Some(expansion) = expansion {
            for entry in &expansion.entries {
                push_unique(entry.clone());
            }
            for file in &expansion.files {
                push_unique(file.clone());
            }
        }
        // The catalog is read with the configuration, so a change to it must
        // read the configuration again.
        if let Some(catalog) = catalog {
            push_unique(catalog);
        }
    }
    for file in parameter_files {
        push_unique(file.clone());
    }
    ConfigInputs {
        config_root: root.map(Path::to_path_buf),
        paths,
    }
}

/// Whether a resolution reads the `.df` files its configuration names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SchemaLoading {
    Load,
    Skip,
}

/// What [`resolve_at`] found.
struct Resolution {
    config: PipelineConfig,
    warnings: Vec<ConfigWarning>,
    /// Whether an `oxabl.toml` was found, readable or not.
    found: bool,
    /// The paths a daemon stamps to reuse the configuration.
    inputs: ConfigInputs,
    /// What the language server's watch filter needs. Empty unless the caller
    /// asked, and when the file cannot be read.
    configured: ConfiguredInputs,
}

/// The `.df` entries of a configuration and the files they expand to.
struct SchemaExpansion {
    entries: Vec<PathBuf>,
    files: Vec<PathBuf>,
}

impl SchemaExpansion {
    /// Expand without the warnings of the expansion: [`derive`] reports them.
    fn of(config: &WorkspaceConfig, root: &Path, schema_path: Option<&PathBuf>) -> Self {
        SchemaExpansion {
            entries: schema_entries(config, root, schema_path),
            files: schema_files(config, root, schema_path, &mut Vec::new()),
        }
    }
}

/// The shared body of the public resolvers: find the root once, read the file
/// once, hand the parsed value to the derivation. With `with_configured`, the
/// [`ConfiguredInputs`] come from the same parsed value, and share the schema
/// expansion of the [`ConfigInputs`] when both name the same schema entries.
///
/// Both entry points funnel through here so the one-parse invariant (KTD3) holds
/// for every caller — a second resolver with its own discovery-and-read would be
/// exactly the duplication [`resolve_from_config`] exists to prevent.
fn resolve_at(
    anchor: &Path,
    overrides: &ConfigOverrides,
    schema: SchemaLoading,
    with_configured: bool,
) -> Resolution {
    let start_dir = start_dir(anchor);

    let root = find_workspace_root(&start_dir);
    let parsed = root.as_ref().map(|r| (r, WorkspaceConfig::from_path(r)));

    match parsed {
        // A config exists and parsed: derive everything from that one value.
        Some((root, Ok(config))) => {
            let expansion = (schema == SchemaLoading::Load)
                .then(|| SchemaExpansion::of(&config, root, overrides.schema_path.as_ref()));
            let parameter_files = scan_assemblies(&config, root, &oxabl_workspace::RealFileSystem);
            let catalog = dotnet_catalog_path(&config, root);
            let mut inputs = collect_config_inputs(
                Some(root),
                expansion.as_ref(),
                catalog,
                &parameter_files.files,
            );
            // Read with the schema, so a change to it must read the
            // configuration again.
            inputs.paths.extend(classes_file(&config, root));
            let configured = if with_configured {
                // The watch filter names the configured schema, not an override.
                let shared = expansion
                    .as_ref()
                    .filter(|_| overrides.schema_path.is_none());
                configured_inputs_of(&config, root, shared, &parameter_files.files)
            } else {
                ConfiguredInputs::default()
            };
            let (config, warnings) = derive(&config, root, overrides, schema);
            Resolution {
                config,
                warnings,
                found: true,
                inputs,
                configured,
            }
        }
        // A config exists but is unreadable or malformed. Degrade every
        // configured surface to its default and report once — not once per
        // surface, which is what the three `resolved_*` helpers do today.
        Some((root, Err(message))) => {
            let inputs = collect_config_inputs(Some(root), None, None, &[]);
            let (mut config, mut warnings) =
                derive(&WorkspaceConfig::defaults(), root, overrides, schema);
            config.features = FeaturesConfig::OFF;
            warnings.insert(0, ConfigWarning::Config(message));
            Resolution {
                config,
                warnings,
                found: true,
                inputs,
                configured: ConfiguredInputs::default(),
            }
        }
        // No config anywhere above the anchor: overrides only, silently.
        None => {
            let inputs = collect_config_inputs(None, None, None, &[]);
            let (mut config, warnings) =
                derive(&WorkspaceConfig::defaults(), &start_dir, overrides, schema);
            // There is no `oxabl.toml` whose directory the exclude patterns
            // could be relative to.
            config.config_root = None;
            Resolution {
                config,
                warnings,
                found: false,
                inputs,
                configured: ConfiguredInputs::default(),
            }
        }
    }
}

/// [`resolve_at`] for an editor: both features are off with no `oxabl.toml`.
fn resolve_for_editor_at(
    anchor: &Path,
    overrides: &ConfigOverrides,
    with_configured: bool,
) -> (PipelineConfig, Vec<ConfigWarning>, ConfiguredInputs) {
    let resolved = resolve_at(anchor, overrides, SchemaLoading::Load, with_configured);
    let mut config = resolved.config;
    if !resolved.found {
        config.features = FeaturesConfig::OFF;
    }
    (config, resolved.warnings, resolved.configured)
}

/// Derive every configuration surface from one already-parsed `config`.
///
/// `root` anchors the config's relative paths — its include paths and its `.df`
/// files are joined against the directory holding `oxabl.toml`, not against the
/// process's working directory, so moving the anchor deeper into the tree does
/// not move what the config means. Caller-supplied relative paths are anchored
/// to the working directory instead, because that is where the user typed them.
///
/// This function performs **no** config I/O, which is the point (KTD3): with the
/// read confined to [`PipelineConfig::resolve`], there is no code path through
/// which one resolution parses `oxabl.toml` twice. It does read the `.df` files
/// the resolved configuration names — schema content is not part of
/// `oxabl.toml`.
pub fn resolve_from_config(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
) -> (PipelineConfig, Vec<ConfigWarning>) {
    derive(config, root, overrides, SchemaLoading::Load)
}

/// [`resolve_from_config`]'s body, with the schema step made optional so
/// [`PipelineConfig::resolve_style_only`] can skip it (D2).
///
/// Deliberately one function rather than two: every non-schema surface is derived
/// identically either way, and a second copy would be a second set of precedence
/// rules to keep in step.
fn derive(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
    schema_loading: SchemaLoading,
) -> (PipelineConfig, Vec<ConfigWarning>) {
    let mut warnings = Vec::new();

    // Include paths: [CLI flags in order, config paths in file order], then an
    // order-preserving dedup so a directory named by both a flag and the config
    // is not stat'd twice per include lookup.
    let mut include_paths: Vec<PathBuf> = overrides.include_paths.iter().map(absolutize).collect();
    let dlc = dlc_sources(
        overrides.dlc_sources.as_deref(),
        config.workspace.sources.dlc.as_deref(),
        root,
    );
    let mut has_unlisted_include_paths = false;
    let mut non_dlc: std::collections::HashSet<PathBuf> =
        overrides.include_paths.iter().map(absolutize).collect();
    let mut dlc_candidates: Vec<PathBuf> = Vec::new();
    let mut library_packages: Vec<String> = Vec::new();
    for entry in &config.workspace.sources.include_paths {
        match include_entry(root, dlc.as_deref(), entry) {
            IncludeEntry::Directory(directory) => {
                include_paths.push(directory.clone());
                if is_dlc_include_entry(entry) {
                    dlc_candidates.push(directory);
                } else {
                    non_dlc.insert(directory);
                }
            }
            IncludeEntry::UnresolvedDlc => has_unlisted_include_paths = true,
            IncludeEntry::Library(name) => {
                match config
                    .workspace
                    .libraries
                    .get(&name)
                    .and_then(library_package_prefixes)
                {
                    Some(prefixes) => library_packages.extend(prefixes),
                    None => has_unlisted_include_paths = true,
                }
            }
        }
    }
    // A path named both as `$DLC/...` and as a workspace directory stays listed.
    let mut dlc_include_paths: Vec<PathBuf> = Vec::new();
    for directory in dlc_candidates {
        if !non_dlc.contains(&directory) && !dlc_include_paths.contains(&directory) {
            dlc_include_paths.push(directory);
        }
    }
    let has_assemblies =
        scan_assemblies(config, root, &oxabl_workspace::RealFileSystem).has_assemblies;
    let mut external_packages: Vec<String> = config
        .build
        .external_packages
        .keys()
        .map(|prefix| prefix.to_ascii_lowercase())
        .collect();
    for prefix in library_packages {
        if !external_packages.contains(&prefix) {
            external_packages.push(prefix);
        }
    }
    let mut seen = std::collections::HashSet::new();
    include_paths.retain(|p| seen.insert(p.clone()));
    let entry_classes: BTreeSet<PathBuf> = config
        .build
        .entry_classes
        .iter()
        .filter_map(|entry| std::path::absolute(root.join(entry)).ok())
        .map(|file| normalize_lexically(&file))
        .collect();

    // Style: `--style` is a whole-guide selection, so it wins outright. Absent
    // it, the config load has already laid `[workspace.style]` over its
    // `preset`, or over `StyleGuide::default_base()` when it names none.
    let style = overrides
        .style
        .clone()
        .unwrap_or_else(|| config.workspace.style.clone());

    let (lint_severities, rejected_patterns) = config.workspace.lint.to_severity_map_at(root);
    // Which of these hold depends on the layout of the schema, known below.
    let rejected_at = warnings.len();
    warnings.extend(lint_name_warnings(&config.workspace.lint));
    let mut preprocessor = config.workspace.preprocessor.clone();
    let (_, name_problems) = declared_databases(&preprocessor);
    warnings.extend(name_problems.into_iter().map(ConfigWarning::Schema));
    let run_extensions = normalize_run_extensions(&config.workspace.sources.run_extensions);
    warnings.extend(
        run_extensions
            .rejected
            .into_iter()
            .map(ConfigWarning::RunExtension),
    );
    let run_extensions = run_extensions.extensions;
    let root_extensions = normalize_root_extensions(&config.workspace.sources.root_extensions);
    warnings.extend(
        root_extensions
            .rejected
            .into_iter()
            .map(ConfigWarning::RootExtension),
    );
    let root_extensions = root_extensions.extensions;
    let mut exclude_warnings = Vec::new();
    let source_excludes = Excludes::new_lenient(
        "[workspace.sources].exclude",
        &config.workspace.sources.exclude,
        |message| exclude_warnings.push(message),
    );
    warnings.extend(
        exclude_warnings
            .into_iter()
            .map(ConfigWarning::SourceExclude),
    );
    let config_root = Some(root.to_path_buf());
    let decoding = config.workspace.sources.decoding();

    let schema_path = match schema_loading {
        SchemaLoading::Load => overrides.schema_path.as_ref(),
        // No `.df` is opened and `[workspace.schema]` is not consulted: the
        // resolution reports exactly what it did, which is nothing.
        SchemaLoading::Skip => {
            // The names of the files are kept and no file is read.
            let schema_files = schema_files(
                config,
                root,
                overrides.schema_path.as_ref(),
                &mut Vec::new(),
            );
            // The load reports the problems of the layout.
            let (schema_layout, _) = schema_layout(config, root, overrides, &schema_files);
            insert_rejected_patterns(
                &mut warnings,
                rejected_at,
                rejected_patterns,
                &schema_layout,
            );
            return (
                PipelineConfig {
                    include_paths,
                    dlc_include_paths,
                    dlc_sources: dlc,
                    root_relative_include_paths: config
                        .workspace
                        .sources
                        .root_relative_include_paths
                        .clone(),
                    lint_severities,
                    style,
                    schema: Schema::empty(),
                    schema_files,
                    schema_layout,
                    schema_loaded: false,
                    preprocessor,
                    run_extensions,
                    case_insensitive_lookup: config.workspace.sources.case_insensitive_lookup,
                    decoding,
                    root_extensions,
                    source_excludes,
                    config_root,
                    features: config.workspace.features,
                    baseline: config.workspace.baseline,
                    unused: config.workspace.unused.clone(),
                    routes: config.routes.clone(),
                    has_assemblies,
                    has_unlisted_include_paths,
                    external_packages,
                    entry_classes,
                    dotnet: None,
                },
                warnings,
            );
        }
    };

    assert_eq!(schema_path, overrides.schema_path.as_ref());
    let LoadedSchema {
        schema,
        loaded: schema_loaded,
        files: schema_files,
        layout: schema_layout,
    } = load_schema(
        config,
        root,
        overrides,
        &mut preprocessor,
        decoding,
        &mut warnings,
    );
    insert_rejected_patterns(
        &mut warnings,
        rejected_at,
        rejected_patterns,
        &schema_layout,
    );

    if schema_loaded {
        warnings.extend(unmatched_writer_warnings(&lint_severities, &schema));
    }
    let mut lint_severities = lint_severities;
    // A deferred run reads the classes when it loads the schema.
    if schema_loading == SchemaLoading::Load {
        lint_severities.set_field_classes(field_classes(
            config,
            root,
            &oxabl_workspace::RealFileSystem,
            schema_loaded.then_some(&schema),
            &mut warnings,
        ));
    }

    let dotnet = load_dotnet(config, root, &mut warnings);

    (
        PipelineConfig {
            include_paths,
            dlc_include_paths,
            dlc_sources: dlc,
            root_relative_include_paths: config
                .workspace
                .sources
                .root_relative_include_paths
                .clone(),
            lint_severities,
            style,
            schema,
            schema_files,
            schema_layout,
            schema_loaded,
            preprocessor,
            run_extensions,
            case_insensitive_lookup: config.workspace.sources.case_insensitive_lookup,
            decoding,
            root_extensions,
            source_excludes,
            config_root,
            features: config.workspace.features,
            baseline: config.workspace.baseline,
            unused: config.workspace.unused.clone(),
            routes: config.routes.clone(),
            has_assemblies,
            has_unlisted_include_paths,
            external_packages,
            entry_classes,
            dotnet,
        },
        warnings,
    )
}

/// Whether an entry of `[workspace.sources].include_paths` names `$DLC` or a
/// directory below it.
fn is_dlc_include_entry(entry: &Path) -> bool {
    entry
        .to_str()
        .is_some_and(|text| text == "$DLC" || text.starts_with("$DLC/"))
}

/// The lower-cased package prefixes a declared `$LIB:` library supplies, each
/// with a trailing `.`, or `None` when an entry is empty or only dots: such a
/// library is not described, so it stays unlisted and the caller fails closed.
fn library_package_prefixes(library: &oxabl_workspace::LibraryConfig) -> Option<Vec<String>> {
    library
        .packages
        .iter()
        .map(|entry| {
            let package = entry.trim().trim_end_matches('.');
            if package.is_empty() {
                return None;
            }
            let mut prefix = package.to_ascii_lowercase();
            prefix.push('.');
            assert!(!prefix.is_empty());
            assert!(prefix.ends_with('.'));
            Some(prefix)
        })
        .collect()
}

/// Whether the commands of `config` or the root directory may name .NET
/// assemblies: `-assemblies` in a command or in a parameter file it names, a
/// parameter file that cannot be read or exceeds the scan bounds, or an
/// `assemblies.xml` file in the root. The parameter files are read through
/// `fs`, and each one is reported in `PfScan::files`, read or not.
fn scan_assemblies(
    config: &WorkspaceConfig,
    root: &Path,
    fs: &dyn oxabl_workspace::FileSystem,
) -> crate::pf::PfScan {
    let mut scan = crate::pf::scan_commands(
        &[
            &config.build.workers.command,
            &config.run.parameters,
            &config.run.command,
        ],
        root,
        fs,
    );
    scan.has_assemblies |= fs.exists(&root.join("assemblies.xml"));
    scan
}

/// The path of the catalog `[dotnet].catalog` names, anchored at `root`.
fn dotnet_catalog_path(config: &WorkspaceConfig, root: &Path) -> Option<PathBuf> {
    config
        .dotnet
        .catalog
        .as_ref()
        .map(|path| anchor_to(root, path))
}

/// Read the catalog of .NET types that `[dotnet].catalog` names. One read for a
/// resolution: every analysis that borrows the resolved configuration shares it.
/// A catalog that cannot be read is a warning and no catalog, never an error.
fn load_dotnet(
    config: &WorkspaceConfig,
    root: &Path,
    warnings: &mut Vec<ConfigWarning>,
) -> Option<Arc<DotnetTypes>> {
    let path = dotnet_catalog_path(config, root)?;
    match DotnetCatalog::read_text(&path).and_then(|text| DotnetTypes::from_json(&text)) {
        Ok(types) => Some(Arc::new(types)),
        Err(error) => {
            warnings.push(ConfigWarning::Dotnet(error.to_string()));
            None
        }
    }
}

static SCHEMA_CACHE: OnceLock<Box<dyn SchemaCache>> = OnceLock::new();

/// Let every schema load of this process go through `cache`, so a load of
/// `.df` files it already holds parses nothing. Returns `false` and keeps the
/// first cache when one is already set.
///
/// A process that never calls this parses its `.df` files on each load.
pub fn set_schema_cache(cache: Box<dyn SchemaCache>) -> bool {
    SCHEMA_CACHE.set(cache).is_ok()
}

/// The schema a configuration names.
struct LoadedSchema {
    schema: Schema,
    /// Whether a `.df` was named at all.
    loaded: bool,
    files: Vec<PathBuf>,
    layout: SchemaLayout,
}

/// The layout of `files`, which the entries of `config` expanded to.
fn schema_layout(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
    files: &[PathBuf],
) -> (SchemaLayout, Vec<Diagnostic>) {
    let entries = schema_entries(config, root, overrides.schema_path.as_ref());
    SchemaLayout::resolve(&LayoutInput {
        config,
        root,
        files,
        entries: &entries,
        overrides,
    })
}

/// The schema a configuration names, and whether one was loaded.
///
/// `--schema` replaces the configured set rather than adding to it; absent it,
/// `[workspace.schema].files` is the set. Either way the entries go through the
/// same expansion, so a directory means the same thing wherever it is written.
fn load_schema(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
    preprocessor: &mut PreprocessorConfig,
    decoding: SourceDecoding,
    warnings: &mut Vec<ConfigWarning>,
) -> LoadedSchema {
    let files = schema_files(config, root, overrides.schema_path.as_ref(), warnings);
    let (layout, problems) = schema_layout(config, root, overrides, &files);
    warnings.extend(problems.into_iter().map(ConfigWarning::Schema));

    // Nothing to open — no entries at all, or every entry was a directory that
    // yielded nothing (already warned about) — reads as no schema, so
    // schema-dependent diagnostics stay off. Otherwise load diagnostics are
    // non-fatal: a partially-loaded schema drives resolution better than none,
    // and an intentionally empty `.df` is a schema the user supplied.
    if files.is_empty() {
        return LoadedSchema {
            schema: Schema::empty(),
            loaded: false,
            files,
            layout,
        };
    }
    // The databases the schema describes are the ones connected, unless the
    // config says which are. A file name is only a guess at the logical name,
    // so this list stays apart from the one the config states.
    if preprocessor.databases.is_none() {
        preprocessor.inferred_databases = Some(logical_database_names(&files));
    }
    let fs = EncodedFileSystem::new(decoding);
    let cache = SCHEMA_CACHE.get().map(|cache| &**cache);
    let (mut schema, diags) = match &layout {
        SchemaLayout::Multi(multi) if MULTI_DATABASE_BUILD => {
            SchemaLoader::load_databases_cached(&multi.databases, &multi.aliases, &fs, cache)
        }
        _ => SchemaLoader::load_files_cached(&files, &fs, cache),
    };
    if let Some(stated) = &preprocessor.databases {
        schema.state_databases(stated);
    }
    warnings.extend(diags.into_iter().map(ConfigWarning::Schema));
    LoadedSchema {
        schema,
        loaded: true,
        files,
        layout,
    }
}

/// The `.df` files a configuration names, directories expanded.
///
/// A file that the entries name more than once (as itself and through its
/// directory, or by two spellings) is loaded once, at its last place, with a
/// warning: every reader of the list (the analysis, the build, the schema
/// browser) then sees one order. The last place keeps what reading the file at
/// every place gave, because a later read of a file replaces what an earlier
/// read of it declared. Two names with different stems are two databases,
/// also when they resolve to one file, so both stay.
fn schema_files(
    config: &WorkspaceConfig,
    root: &Path,
    schema_path: Option<&PathBuf>,
    warnings: &mut Vec<ConfigWarning>,
) -> Vec<PathBuf> {
    let mut named: Vec<((PathBuf, String), PathBuf)> = Vec::new();
    for entry in &schema_entries(config, root, schema_path) {
        for file in expand_schema_entry(entry, warnings) {
            let path = oxabl_common::canonical_path(&file).unwrap_or_else(|_| file.clone());
            let stem = file
                .file_stem()
                .map(|stem| stem.to_string_lossy().to_ascii_lowercase())
                .unwrap_or_default();
            named.push(((path, stem), file));
        }
    }
    dedupe_schema_files(&named, warnings)
}

/// The schema entries as written, anchored: `--schema`, or else
/// `[workspace.schema].files`.
fn schema_entries(
    config: &WorkspaceConfig,
    root: &Path,
    schema_path: Option<&PathBuf>,
) -> Vec<PathBuf> {
    match schema_path {
        Some(path) => vec![path.clone()],
        None => config
            .workspace
            .schema
            .files
            .iter()
            .map(|f| anchor_to(root, f))
            .collect(),
    }
}

/// What the `oxabl.toml` above an anchor says about the schema, for a client
/// that reads the `.df` files itself (the schema browser).
pub(crate) enum SchemaSources {
    /// No `oxabl.toml` above the anchor.
    NoConfig { searched_from: PathBuf },
    /// An `oxabl.toml` that cannot be read or parsed.
    Unreadable { config: PathBuf, message: String },
    /// The `.df` files it names, directories expanded, in load order, and the
    /// warnings of the expansion.
    Files {
        config: PathBuf,
        files: Vec<PathBuf>,
        /// The entries as written, anchored: files and directories.
        entries: Vec<PathBuf>,
        warnings: Vec<ConfigWarning>,
        decoding: SourceDecoding,
        layout: SchemaLayout,
    },
}

/// The `.df` files that [`PipelineConfig::resolve_for_editor`] loads for
/// `anchor`, found by the same discovery and expansion. Nothing is read but
/// `oxabl.toml` and the schema directories.
pub(crate) fn schema_sources(anchor: &Path, overrides: &ConfigOverrides) -> SchemaSources {
    let start = start_dir(anchor);
    let Some(root) = find_workspace_root(&start) else {
        return SchemaSources::NoConfig {
            searched_from: start,
        };
    };
    let config_path = root.join("oxabl.toml");
    match WorkspaceConfig::from_path(&root) {
        Err(message) => SchemaSources::Unreadable {
            config: config_path,
            message,
        },
        Ok(config) => {
            let mut warnings = Vec::new();
            let schema_path = overrides.schema_path.as_ref();
            let files = schema_files(&config, &root, schema_path, &mut warnings);
            let (layout, _) = schema_layout(&config, &root, overrides, &files);
            SchemaSources::Files {
                config: config_path,
                files,
                entries: schema_entries(&config, &root, schema_path),
                warnings,
                decoding: config.workspace.sources.decoding(),
                layout,
            }
        }
    }
}

/// What the `oxabl.toml` above an anchor makes the analysis read, besides the
/// include paths and the files under the workspace root.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ConfiguredInputs {
    /// The `.df` files and schema directories, the directories walked for root
    /// files, and the parameter files of the commands, anchored. Each may lie
    /// outside the workspace root.
    pub paths: Vec<PathBuf>,
    /// A root-relative search path is absolute or leaves the directory of its
    /// root file, so no fixed list of directories says what the analysis reads.
    pub unbounded: bool,
    /// The file that `[workspace.schema].classes` names, also in `paths`. A
    /// change of it is a change of the configuration.
    pub classes_file: Option<PathBuf>,
}

/// The [`ConfiguredInputs`] of the parsed `config` whose `oxabl.toml` is in
/// `root`. Reads the schema directories, and no `.df` file.
///
/// The server uses them with the include paths to tell which watched files the
/// session reads. One boundary is not covered: with `root_relative_include_paths`
/// such as `["."]`, a class file whose package segments name the directories of
/// the workspace root itself (`CLASS alpha.Foo:` in `<parent>/alpha`) resolves
/// the search path from the directory above the root. A file read only there,
/// by the daemon's workspace pass and by no open buffer, is not a place, so
/// the server drops its watched-file event.
fn configured_inputs_of(
    config: &WorkspaceConfig,
    root: &Path,
    shared: Option<&SchemaExpansion>,
    parameter_files: &[PathBuf],
) -> ConfiguredInputs {
    let mut inputs = ConfiguredInputs::default();
    let own;
    let schema = match shared {
        Some(schema) => schema,
        None => {
            own = SchemaExpansion::of(config, root, None);
            &own
        }
    };
    let sources = &config.workspace.sources;
    inputs
        .paths
        .extend(sources.directories.iter().map(|dir| anchor_to(root, dir)));
    inputs.paths.extend(schema.entries.iter().cloned());
    inputs.paths.extend(schema.files.iter().cloned());
    inputs.paths.extend(parameter_files.iter().cloned());
    // A change of the catalog of .NET types is a change of the configuration.
    inputs.paths.extend(dotnet_catalog_path(config, root));
    inputs.classes_file = classes_file(config, root);
    inputs.paths.extend(inputs.classes_file.clone());
    inputs.unbounded = sources.root_relative_include_paths.iter().any(|path| {
        path.is_absolute()
            || path
                .components()
                .any(|part| matches!(part, std::path::Component::ParentDir))
    });
    inputs
}

/// Resolve like [`resolve_from_config`], but leave the schema empty and
/// unloaded. [`PipelineConfig::load_schema`] loads it when a run needs it, and
/// [`configured_schema_files`] names the files without reading them.
///
/// For a client that decides after resolving whether it analyses anything, so
/// that a run which analyses nothing never parses a `.df`.
pub fn resolve_from_config_deferred(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
) -> (PipelineConfig, Vec<ConfigWarning>) {
    derive(config, root, overrides, SchemaLoading::Skip)
}

/// The `.df` files `config` names under `overrides`, directories expanded, in
/// the order [`resolve_from_config`] loads them. Nothing is read.
pub fn configured_schema_files(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
) -> (Vec<PathBuf>, Vec<ConfigWarning>) {
    let mut warnings = Vec::new();
    let files = schema_files(config, root, overrides.schema_path.as_ref(), &mut warnings);
    (files, warnings)
}

/// [`configured_schema_files`] with the layout of those files. The problems of
/// the layout are not among the warnings: the analysis reports them.
pub fn configured_schema_layout(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
) -> (Vec<PathBuf>, SchemaLayout, Vec<ConfigWarning>) {
    let (files, warnings) = configured_schema_files(config, root, overrides);
    let (layout, _) = schema_layout(config, root, overrides, &files);
    (files, layout, warnings)
}

/// The layout of `files`, which the entries of `config` name, whether or not
/// they are on disk.
pub fn layout_of_files(
    config: &WorkspaceConfig,
    root: &Path,
    overrides: &ConfigOverrides,
    files: &[PathBuf],
) -> SchemaLayout {
    schema_layout(config, root, overrides, files).0
}

impl PipelineConfig {
    /// Load the schema of `config` into a configuration that
    /// [`resolve_from_config_deferred`] left without one, as
    /// [`resolve_from_config`] would have.
    pub fn load_schema(
        &mut self,
        config: &WorkspaceConfig,
        root: &Path,
        overrides: &ConfigOverrides,
    ) -> Vec<ConfigWarning> {
        let mut warnings = Vec::new();
        let loaded = load_schema(
            config,
            root,
            overrides,
            &mut self.preprocessor,
            self.decoding,
            &mut warnings,
        );
        self.schema = loaded.schema;
        self.schema_files = loaded.files;
        self.schema_layout = loaded.layout;
        self.schema_loaded = loaded.loaded;
        if self.schema_loaded {
            warnings.extend(unmatched_writer_warnings(
                &self.lint_severities,
                &self.schema,
            ));
        }
        self.lint_severities.set_field_classes(field_classes(
            config,
            root,
            &oxabl_workspace::RealFileSystem,
            self.schema_loaded.then_some(&self.schema),
            &mut warnings,
        ));
        warnings
    }

    /// Load the schema of `config` from `fs` into a configuration that
    /// [`resolve_from_config_deferred`] left without one. The files load as one
    /// database, whatever `[workspace.preprocessor] databases` lists.
    ///
    /// Mirrors [`load_schema`](Self::load_schema) — anchors
    /// `[workspace.schema].files` against `root`, expands directories through
    /// `fs.list_dir`, deduplicates last-write-wins, populates
    /// `preprocessor.inferred_databases` when `databases` is absent, and calls
    /// [`SchemaLoader::load_files`].
    pub fn load_schema_from_fs(
        &mut self,
        config: &WorkspaceConfig,
        root: &Path,
        fs: &dyn oxabl_workspace::FileSystem,
    ) -> Vec<ConfigWarning> {
        assert!(
            !root.as_os_str().is_empty(),
            "workspace root must not be empty"
        );
        let mut warnings = Vec::new();
        // `assemblies.xml` and the parameter files are read through the same file
        // system as the schema.
        self.has_assemblies = scan_assemblies(config, root, fs).has_assemblies;
        let files = schema_files_from_fs(config, root, fs, &mut warnings);
        self.schema_layout = SchemaLayout::Single;
        if files.is_empty() {
            self.schema = Schema::empty();
            self.schema_files = Vec::new();
            self.schema_loaded = false;
            if self.preprocessor.databases.is_none() {
                self.preprocessor.inferred_databases = None;
            }
            self.lint_severities.set_field_classes(field_classes(
                config,
                root,
                fs,
                None,
                &mut warnings,
            ));
            return warnings;
        }
        if self.preprocessor.databases.is_none() {
            self.preprocessor.inferred_databases = Some(logical_database_names(&files));
        }
        let (mut schema, diags) = SchemaLoader::load_files(&files, fs);
        warnings.extend(diags.into_iter().map(ConfigWarning::Schema));
        if let Some(stated) = &self.preprocessor.databases {
            schema.state_databases(stated);
        }
        self.schema = schema;
        self.schema_files = files;
        self.schema_loaded = true;
        warnings.extend(unmatched_writer_warnings(
            &self.lint_severities,
            &self.schema,
        ));
        self.lint_severities.set_field_classes(field_classes(
            config,
            root,
            fs,
            Some(&self.schema),
            &mut warnings,
        ));
        warnings
    }
}

/// The `.df` files `config` names in `fs`, directories expanded through
/// `fs.list_dir` and deduplicated last-write-wins without touching disk.
fn schema_files_from_fs(
    config: &WorkspaceConfig,
    root: &Path,
    fs: &dyn oxabl_workspace::FileSystem,
    warnings: &mut Vec<ConfigWarning>,
) -> Vec<PathBuf> {
    let mut named: Vec<((PathBuf, String), PathBuf)> = Vec::new();
    for entry in &schema_entries(config, root, None) {
        for file in expand_schema_entry_from_fs(entry, fs, warnings) {
            let normalized = oxabl_index::search::normalize_lexically(&file);
            let stem = file
                .file_stem()
                .map(|stem| stem.to_string_lossy().to_ascii_lowercase())
                .unwrap_or_default();
            named.push(((normalized, stem), file));
        }
    }
    dedupe_schema_files(&named, warnings)
}

/// Deduplicate expanded schema paths last-write-wins, warning on shadowed copies.
fn dedupe_schema_files(
    named: &[((PathBuf, String), PathBuf)],
    warnings: &mut Vec<ConfigWarning>,
) -> Vec<PathBuf> {
    let mut last = std::collections::HashMap::with_capacity(named.len());
    for (at, (key, _)) in named.iter().enumerate() {
        last.insert(key, at);
    }
    let mut files = Vec::with_capacity(last.len());
    for (at, (key, file)) in named.iter().enumerate() {
        let kept = last[key];
        if kept == at {
            files.push(file.clone());
        } else {
            warnings.push(ConfigWarning::SchemaPath(format!(
                "`{}` is named more than once (last as `{}`); it is loaded once, at its last place",
                file.display(),
                named[kept].1.display()
            )));
        }
    }
    assert!(files.len() <= named.len());
    files
}

/// Expand one anchored schema entry against `fs` without touching the host disk.
fn expand_schema_entry_from_fs(
    entry: &Path,
    fs: &dyn oxabl_workspace::FileSystem,
    warnings: &mut Vec<ConfigWarning>,
) -> Vec<PathBuf> {
    let normalized = oxabl_index::search::normalize_lexically(entry);
    if fs.exists(&normalized) {
        return vec![normalized];
    }
    if let Some(entries) = fs.list_dir(&normalized) {
        let mut files: Vec<PathBuf> = entries
            .into_iter()
            .filter(|item| {
                !item.is_dir
                    && Path::new(&item.name)
                        .extension()
                        .and_then(|ext| ext.to_str())
                        .is_some_and(|ext| ext.eq_ignore_ascii_case("df"))
            })
            .map(|item| normalized.join(&item.name))
            .collect();
        // The same order as `df_files_in_dir` on disk: it decides which
        // copy of a table a later file overrides.
        files.sort();
        if files.is_empty() {
            warnings.push(ConfigWarning::SchemaPath(format!(
                "`{}` matched no .df files; schema-backed resolution is off for this run",
                normalized.display()
            )));
        }
        return files;
    }
    // Missing path: let SchemaLoader::load_files emit SCHEMA0001, matching disk.
    vec![normalized]
}

/// Put the warnings of the rejected lint patterns at `at`. A `writers` key
/// `db.table` is rejected only where the schema has one database.
fn insert_rejected_patterns(
    warnings: &mut Vec<ConfigWarning>,
    at: usize,
    rejected: Vec<RejectedLintPattern>,
    layout: &SchemaLayout,
) {
    let joined = matches!(layout, SchemaLayout::Multi(_));
    let found = rejected
        .into_iter()
        .filter(|r| {
            !(joined && r.security_key == Some("writers") && r.reason == QUALIFIED_WRITER_KEY)
        })
        .map(|r| {
            ConfigWarning::Lint(match r.security_key {
                Some(key) => format!(
                    "ignoring `[workspace.lint.security]` `{key}` pattern `{}`: {}",
                    r.pattern, r.reason
                ),
                None if r.pattern.is_empty() => format!("ignoring override: {}", r.reason),
                None => format!("ignoring override pattern `{}`: {}", r.pattern, r.reason),
            })
        });
    warnings.splice(at..at, found.collect::<Vec<_>>());
}

/// A warning for each key of `[workspace.lint.security.writers]` that names no
/// table of the loaded schema.
fn unmatched_writer_warnings(severities: &LintSeverityMap, schema: &Schema) -> Vec<ConfigWarning> {
    let policy = severities.security_policy();
    if policy.is_empty() {
        return Vec::new();
    }
    let names: Vec<Vec<&str>> = (0..schema.databases().len())
        .map(|at| {
            let database = DatabaseId::new(u8::try_from(at).unwrap_or(u8::MAX));
            schema.declared_names(database).collect()
        })
        .collect();
    let builtin = oxabl_schema::metaschema();
    let mut tables: Vec<(&str, &[&str])> = schema
        .tables()
        .map(|(id, table)| {
            let database = schema.database_of(id).index();
            (table.name.as_str(), names[database].as_slice())
        })
        .collect();
    // Each database has the metaschema.
    for (_, table) in builtin.tables() {
        tables.extend(
            names
                .iter()
                .map(|names| (table.name.as_str(), names.as_slice())),
        );
    }
    policy
        .unmatched_writer_keys(&tables)
        .into_iter()
        .map(|key| {
            ConfigWarning::Lint(format!(
                "`[workspace.lint.security.writers]` `{key}` matches no table of the schema"
            ))
        })
        .collect()
}

/// The file that `[workspace.schema].classes` names.
fn classes_file(config: &WorkspaceConfig, root: &Path) -> Option<PathBuf> {
    match config.workspace.schema.classes.as_ref()? {
        ClassesConfig::File(path) => Some(anchor_to(root, path)),
        ClassesConfig::Inline(_) => None,
    }
}

/// Resolve `[workspace.schema.classes]` against `schema` and the metaschema,
/// once, for the rules to read. With no schema there is nothing to
/// classify, but a file that cannot be used is still an error.
fn field_classes(
    config: &WorkspaceConfig,
    root: &Path,
    fs: &dyn oxabl_workspace::FileSystem,
    schema: Option<&Schema>,
    warnings: &mut Vec<ConfigWarning>,
) -> FieldClasses {
    let mut classes = FieldClasses::default();
    let read;
    let patterns = match &config.workspace.schema.classes {
        None => return classes,
        Some(ClassesConfig::Inline(patterns)) => patterns,
        Some(ClassesConfig::File(path)) => {
            let file = anchor_to(root, path);
            let parsed = fs
                .read(&file)
                .map_err(|error| error.to_string())
                .and_then(|text| ClassPatterns::from_toml(&text));
            match parsed {
                Ok(patterns) => read = patterns,
                Err(error) => {
                    warnings.push(ConfigWarning::Classes(format!(
                        "`[workspace.schema].classes`: cannot use `{}`: {error}",
                        file.display()
                    )));
                    return classes;
                }
            }
            &read
        }
    };

    if schema.is_none() && config.workspace.schema.files.is_empty() {
        warnings.push(ConfigWarning::Lint(
            "`[workspace.schema.classes]` classifies no field without a schema: name `.df` files \
             under `[workspace.schema]`"
                .to_string(),
        ));
    }
    for (class, written) in patterns.entries() {
        let pattern = match FieldPattern::parse(written) {
            Ok(pattern) => pattern,
            Err(reason) => {
                warnings.push(ConfigWarning::Lint(format!(
                    "ignoring `[workspace.schema.classes]` `{}` pattern `{written}`: {reason}",
                    class.name()
                )));
                continue;
            }
        };
        if pattern.names_database() && !schema.is_some_and(Schema::is_multi) {
            warnings.push(ConfigWarning::Lint(format!(
                "ignoring `[workspace.schema.classes]` `{}` pattern `{written}`: {}",
                class.name(),
                FieldPattern::WITHOUT_DATABASE
            )));
            continue;
        }
        let Some(schema) = schema else { continue };
        let matched = insert_matching(&mut classes, schema, &pattern, class);
        if !matched {
            warnings.push(ConfigWarning::Lint(format!(
                "`[workspace.schema.classes]` `{}` pattern `{written}` matches no field of the \
                 schema",
                class.name()
            )));
        }
    }
    classes
}

/// Give `class` to each field that `pattern` matches, and say whether one did.
fn insert_matching(
    classes: &mut FieldClasses,
    schema: &Schema,
    pattern: &FieldPattern,
    class: FieldClass,
) -> bool {
    let mut matched = false;
    let own = schema.tables().map(|(id, table)| (Some(id), table));
    for (id, table) in own.chain(metaschema_tables(schema)) {
        let database = id.map_or(DatabaseId::FIRST, |id| schema.database_of(id));
        if !pattern.matches_table(&table.display_name)
            || !pattern.matches_database(schema.declared_names(database))
        {
            continue;
        }
        for field in &table.fields {
            if pattern.matches_field(&field.display_name) {
                let name = id.map_or(table.display_name.as_str(), |id| schema.qualified_name(id));
                classes.insert(name, &field.display_name, class);
                matched = true;
            }
        }
    }
    matched
}

/// The metaschema tables of each database of `schema`, each with its id where
/// the schema has two or more.
fn metaschema_tables(schema: &Schema) -> impl Iterator<Item = (Option<TableId>, &Table)> {
    let catalog = || oxabl_schema::metaschema().tables().map(|(_, table)| table);
    // With one database the list of names is empty.
    let databases: Vec<DatabaseId> = schema
        .databases()
        .iter()
        .filter(|_| schema.is_multi())
        .filter_map(|database| schema.database_named(database.name.as_ref()?))
        .collect();
    let single = catalog()
        .filter(|_| !schema.is_multi())
        .map(|table| (None, table));
    let each = databases.into_iter().flat_map(move |database| {
        let scope = DatabaseScope::In(database);
        catalog().filter_map(
            move |table| match schema.lookup_table(&table.name, scope).lookup {
                Lookup::One(id) => Some((Some(id), table)),
                _ => None,
            },
        )
    });
    single.chain(each)
}

/// A warning for each `[workspace.lint]` name the built-in rule registry does
/// not know, and for each attempt to toggle an always-on group.
fn lint_name_warnings(lint: &LintConfig) -> Vec<ConfigWarning> {
    let registry = oxabl_lint::Registry::builtin_shared();
    let mut warnings = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for rule in lint.rule_selectors() {
        if registry.rule(rule).is_none() && seen.insert(("rule", rule)) {
            warnings.push(ConfigWarning::Lint(format!("unknown rule `{rule}`")));
        }
    }
    for group in lint.group_selectors() {
        let selected = registry.groups_selected_by(group);
        let message = if selected.is_empty() {
            format!("unknown rule group `{group}`")
        } else if selected.iter().any(|g| !g.toggleable) {
            format!(
                "rule group `{group}` is always on and cannot be enabled or disabled; \
                 set its rules to `off` one by one"
            )
        } else {
            continue;
        };
        if seen.insert(("group", group)) {
            warnings.push(ConfigWarning::Lint(message));
        }
    }
    warnings
}

/// The logical database names that `.df` files stand for: each file name without
/// its extension, once per name however it is cased.
fn logical_database_names(files: &[PathBuf]) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    for stem in files.iter().filter_map(|f| f.file_stem()) {
        let stem = stem.to_string_lossy();
        if !names.iter().any(|n| n.eq_ignore_ascii_case(&stem)) {
            names.push(stem.into_owned());
        }
    }
    names
}

/// Expand one schema entry — a `--schema` path or a `[workspace.schema].files`
/// entry — into the `.df` files it names.
///
/// A named path expands to itself, unread: a missing or unreadable `.df` the user
/// pointed at is a schema they supplied, so it reads as loaded and its load
/// diagnostic is the report.
///
/// A *directory* is the case that can silently yield **nothing** — no match, or no
/// read at all — and both had been resolving as a loaded-but-empty schema (A2).
/// Neither does: each gets its own warning and expands to nothing, which leaves
/// `schema_loaded` false so schema-dependent diagnostics stay off exactly as they
/// do with no schema at all. Shared by both entry sources because a directory in
/// `oxabl.toml` had kept the old behaviour — `SchemaLoader` read it as a file and
/// reported `Is a directory`, then the empty schema flooded the run with
/// undefined-symbol findings.
fn expand_schema_entry(path: &Path, warnings: &mut Vec<ConfigWarning>) -> Vec<PathBuf> {
    if !path.is_dir() {
        return vec![path.to_path_buf()];
    }
    match oxabl_schema::df_files_in_dir(path) {
        Err(e) => {
            warnings.push(ConfigWarning::SchemaPath(format!(
                "cannot read schema directory `{}`: {e}; schema-backed \
                 resolution is off for this run",
                path.display()
            )));
            Vec::new()
        }
        Ok(files) if files.is_empty() => {
            warnings.push(ConfigWarning::SchemaPath(format!(
                "`{}` matched no .df files; schema-backed resolution is off \
                 for this run",
                path.display()
            )));
            Vec::new()
        }
        Ok(files) => files,
    }
}

/// Where the ancestor walk for `oxabl.toml` begins: the anchor itself when it is
/// a directory, otherwise its parent. This is what makes a file anchor and its
/// containing directory resolve identically.
fn start_dir(anchor: &Path) -> PathBuf {
    let abs = absolutize(anchor);
    if abs.is_dir() {
        abs
    } else {
        abs.parent().map(Path::to_path_buf).unwrap_or(abs)
    }
}

/// Make a path absolute without touching the filesystem.
///
/// Relative paths are joined against the working directory. We deliberately do
/// **not** canonicalize (that errors on a not-yet-existing directory) and do not
/// collapse `..` (there is no allocation-free std normalizer, and include
/// resolution's `dir.join(name)` + existence check handles an embedded `..`
/// fine). A configured-but-absent directory simply never matches.
fn absolutize(p: impl AsRef<Path>) -> PathBuf {
    let p = p.as_ref();
    if p.is_absolute() {
        p.to_path_buf()
    } else {
        std::env::current_dir()
            .map(|cwd| cwd.join(p))
            .unwrap_or_else(|_| p.to_path_buf())
    }
}

/// Anchor a config-supplied path to the workspace root, leaving an absolute
/// config path verbatim.
fn anchor_to(root: &Path, p: &Path) -> PathBuf {
    if p.is_absolute() {
        p.to_path_buf()
    } else {
        root.join(p)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_common::Severity;
    use oxabl_style::IndentStyle;
    use std::fs;
    use tempfile::TempDir;

    #[test]
    fn a_multi_database_layout_holds_each_database_and_its_files() {
        let tmp = TempDir::new().unwrap();
        write(
            tmp.path(),
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\n[workspace.schema]\n\
             files = [\"app.df\", \"stock.df\"]\n\
             database = { \"app.df\" = [\"live\", \"archive\"] }\n\n\
             [workspace.preprocessor]\n\
             databases = [\"live\", \"audit\", \"archive\", \"stock\"]\n\
             aliases = { dictdb = \"stock\" }\n",
        );
        write(tmp.path(), "app.df", "ADD TABLE \"a\"\n");
        write(tmp.path(), "stock.df", "ADD TABLE \"s\"\n");
        let (config, warnings) = PipelineConfig::resolve(tmp.path(), &ConfigOverrides::default());
        assert!(warnings.is_empty(), "{warnings:?}");
        let SchemaLayout::Multi(multi) = &config.schema_layout else {
            panic!("{:?}", config.schema_layout);
        };
        let files: Vec<(&str, Vec<u32>)> = multi
            .databases
            .iter()
            .map(|database| {
                let ids = database.files.iter().map(|file| file.id.raw()).collect();
                (database.name.as_str(), ids)
            })
            .collect();
        let expected = [
            ("live", vec![1]),
            ("audit", vec![]),
            ("archive", vec![1]),
            ("stock", vec![2]),
        ];
        assert_eq!(files, expected);
        assert_eq!(
            multi.aliases,
            [("dictdb".to_string(), oxabl_schema::DatabaseId::new(3))]
        );
        assert_eq!(config.schema.databases().len(), 4);

        let single = ConfigOverrides {
            single_schema: true,
            ..ConfigOverrides::default()
        };
        let (config, warnings) = PipelineConfig::resolve(tmp.path(), &single);
        assert!(warnings.is_empty(), "{warnings:?}");
        assert_eq!(config.schema_layout, SchemaLayout::Single);
        assert_eq!(config.schema.databases().len(), 1);
    }

    fn write(dir: &Path, name: &str, contents: &str) {
        fs::write(dir.join(name), contents).unwrap();
    }

    /// The severity a built-in rule resolves to under `config`'s global lint
    /// settings, or `None` when it is off.
    fn rule_severity(config: &PipelineConfig, code: &str) -> Option<Severity> {
        let registry = oxabl_lint::Registry::builtin_shared();
        registry.severity_for(registry.rule(code).unwrap(), &config.lint_severities)
    }

    fn lint_warnings(toml: &str) -> Vec<String> {
        let parsed =
            WorkspaceConfig::from_toml(&format!("[workspace]\nname = \"p\"\n{toml}")).unwrap();
        let (_, warnings) =
            resolve_from_config(&parsed, Path::new("/ws"), &ConfigOverrides::default());
        warnings
            .into_iter()
            .map(|w| {
                assert!(matches!(w, ConfigWarning::Lint(_)), "{w:?}");
                w.to_string()
            })
            .collect()
    }

    #[test]
    fn known_lint_names_resolve_without_warnings() {
        let warnings = lint_warnings(
            "[workspace.lint]\nenable = [\"strict\", \"strict.calls\"]\n\
             LINT0002 = \"off\"\nUnused-Variable = \"info\"\n\
             CL001 = \"error\"\nrun-value = \"error\"\ndynamic-invoke = \"off\"\n\
             cl005 = \"warn\"\nmissing-no-undo = \"info\"\nTX006 = \"hint\"\n\
             [[workspace.lint.overrides]]\nfiles = [\"legacy\"]\ndisable = [\"strict.nulls\"]\n",
        );
        assert!(warnings.is_empty(), "{warnings:?}");
    }

    #[test]
    fn an_override_without_a_usable_pattern_is_a_warning() {
        let warnings = lint_warnings(
            "[[workspace.lint.overrides]]\nLINT0002 = \"off\"\n\
             [[workspace.lint.overrides]]\nfiles = []\nLINT0001 = \"off\"\n\
             [[workspace.lint.overrides]]\nfiles = [\"\"]\nLINT0003 = \"off\"\n",
        );
        assert_eq!(
            warnings,
            [
                "lint: ignoring override: the override has no `files` patterns, so it applies \
                 to no file",
                "lint: ignoring override: the override has no `files` patterns, so it applies \
                 to no file",
                "lint: ignoring override: empty pattern",
            ]
        );
    }

    #[test]
    fn unknown_lint_names_are_warnings_not_errors() {
        let warnings = lint_warnings(
            "[workspace.lint]\nenable = [\"strict.speed\"]\nno-such-rule = \"off\"\n\
             [[workspace.lint.overrides]]\nfiles = [\"a/[\"]\nno-such-rule = \"error\"\n\
             disable = [\"default\"]\n",
        );
        assert_eq!(
            warnings,
            [
                "lint: ignoring override pattern `a/[`: Pattern syntax error near position 2: \
                 invalid range pattern",
                "lint: unknown rule `no-such-rule`",
                "lint: unknown rule group `strict.speed`",
                "lint: rule group `default` is always on and cannot be enabled or disabled; \
                 set its rules to `off` one by one",
            ]
        );
    }

    const CATALOG: &str = r#"{"version": 1, "assemblies": ["A"], "types": [
        {"name": "Acme.Widget", "kind": "class", "assembly": "A"}]}"#;

    /// The catalog of `[dotnet].catalog` is read once with the configuration,
    /// relative to the directory of `oxabl.toml`, and a change of it is a
    /// change of the configuration, for the daemon's stamps and for the watch
    /// filter.
    #[test]
    fn the_dotnet_catalog_is_read_with_the_configuration_and_stamped() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[dotnet]\ncatalog = \"cat.json\"\n",
        );
        write(root, "cat.json", CATALOG);
        let none = ConfigOverrides::default();
        let (config, warnings, stamps) = PipelineConfig::resolve_with_inputs(root, &none);
        assert!(warnings.is_empty(), "{warnings:?}");
        let types = config.dotnet.expect("the catalog is loaded");
        assert!(types.catalog().find_type("acme.widget").is_some());
        assert!(stamps.paths.contains(&root.join("cat.json")), "{stamps:?}");
        assert!(inputs_at(root).paths.contains(&root.join("cat.json")));
        // A configuration with no `[dotnet]` has no catalog and no extra stamp.
        write(root, "oxabl.toml", "[workspace]\nname = \"p\"\n");
        let (config, warnings, stamps) = PipelineConfig::resolve_with_inputs(root, &none);
        assert!(config.dotnet.is_none() && warnings.is_empty());
        assert_eq!(
            stamps.paths,
            [root.join("oxabl.toml"), root.join("assemblies.xml")]
        );
        // The style-only resolution reads no catalog: its pipeline cannot use one.
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[dotnet]\ncatalog = \"cat.json\"\n",
        );
        let (style_only, _) = PipelineConfig::resolve_style_only(root, &none);
        assert!(style_only.dotnet.is_none());
    }

    #[test]
    fn a_catalog_that_cannot_be_read_is_one_warning_and_no_catalog() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        let none = ConfigOverrides::default();
        for (name, text) in [
            ("missing", None),
            ("damaged", Some("not json")),
            ("future", Some(r#"{"version": 2, "types": []}"#)),
        ] {
            write(
                root,
                "oxabl.toml",
                &format!("[workspace]\nname = \"p\"\n[dotnet]\ncatalog = \"{name}.json\"\n"),
            );
            if let Some(text) = text {
                write(root, &format!("{name}.json"), text);
            }
            let (config, warnings) = PipelineConfig::resolve(root, &none);
            assert!(config.dotnet.is_none(), "{name}");
            assert_eq!(warnings.len(), 1, "{name}: {warnings:?}");
            assert!(matches!(&warnings[0], ConfigWarning::Dotnet(_)), "{name}");
            assert!(warnings[0].to_string().starts_with("dotnet: "), "{name}");
        }
    }

    fn inputs_at(anchor: &Path) -> ConfiguredInputs {
        PipelineConfig::resolve_for_editor_with_inputs(anchor, &ConfigOverrides::default()).2
    }

    /// The daemon's stamps and the watch filter's places come from one read, and
    /// each keeps its own content: the stamps start with `oxabl.toml` and follow
    /// the `--schema` override, the places start with the walked directories and
    /// name the configured schema.
    #[test]
    fn the_stamps_and_the_places_keep_their_own_content() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ndirectories = [\"src\"]\n\
             [workspace.schema]\nfiles = [\"db/a.df\"]\n",
        );
        std::fs::create_dir(root.join("db")).unwrap();
        write(root, "db/a.df", "");
        write(root, "db/b.df", "");
        let a = root.join("db/a.df");
        let none = ConfigOverrides::default();

        let (_, _, stamps) = PipelineConfig::resolve_with_inputs(root, &none);
        assert_eq!(stamps.config_root.as_deref(), Some(root));
        assert_eq!(
            stamps.paths,
            [
                root.join("oxabl.toml"),
                root.join("assemblies.xml"),
                a.clone()
            ]
        );
        let (_, _, places) = PipelineConfig::resolve_for_editor_with_inputs(root, &none);
        assert_eq!(places.paths, [root.join("src"), a.clone(), a.clone()]);

        let over = ConfigOverrides {
            schema_path: Some(root.join("db/b.df")),
            ..ConfigOverrides::default()
        };
        let (_, _, stamps) = PipelineConfig::resolve_with_inputs(root, &over);
        assert_eq!(
            stamps.paths,
            [
                root.join("oxabl.toml"),
                root.join("assemblies.xml"),
                root.join("db/b.df")
            ]
        );
        let (_, _, places) = PipelineConfig::resolve_for_editor_with_inputs(root, &over);
        assert_eq!(places.paths, [root.join("src"), a.clone(), a]);
    }

    #[test]
    fn configured_inputs_name_the_schema_and_the_walked_directories() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ndirectories = [\"src\", \"../other\"]\n\
             [workspace.schema]\nfiles = [\"db/a.df\"]\n",
        );
        std::fs::create_dir(root.join("db")).unwrap();
        write(root, "db/a.df", "");
        let inputs = inputs_at(&root.join("main.p"));
        assert!(!inputs.unbounded);
        for expected in [
            root.join("src"),
            root.join("../other"),
            root.join("db/a.df"),
        ] {
            assert!(inputs.paths.contains(&expected), "{expected:?}: {inputs:?}");
        }

        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\nroot_relative_include_paths = [\"rf\", \"../shared\"]\n",
        );
        assert!(inputs_at(root).unbounded, "a path that leaves its file");
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\nroot_relative_include_paths = [\".\", \"rf\"]\n",
        );
        assert!(!inputs_at(root).unbounded);
        std::fs::remove_file(root.join("oxabl.toml")).unwrap();
        assert_eq!(inputs_at(root), ConfiguredInputs::default());
    }

    /// One call resolves all three configured surfaces — the whole point of
    /// collapsing three helpers into one resolution (R6, KTD3).
    #[test]
    fn one_call_resolves_include_paths_lint_and_style() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ninclude_paths = [\"inc\"]\n\
             [workspace.lint]\nunused-variable = \"off\"\n\
             [workspace.style]\nindent_size = 2\n",
        );
        write(root, "main.p", "");

        let (config, warnings) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());

        assert!(warnings.is_empty(), "{warnings:?}");
        assert_eq!(config.include_paths, vec![root.join("inc")]);
        assert_eq!(rule_severity(&config, "LINT0002"), None, "off");
        assert_eq!(
            rule_severity(&config, "LINT0001"),
            Some(Severity::Error),
            "unspecified rules keep their default"
        );
        assert_eq!(config.style.indent_size, 2);
        assert_eq!(
            config.style.indent_style,
            IndentStyle::Spaces,
            "unspecified style fields fall back to default_base"
        );
    }

    /// CLI-first, order-preserving, duplicate-free — the PROPATH precedence the
    /// three helpers established and this collapse must preserve exactly.
    #[test]
    fn cli_include_paths_precede_config_paths_dedup_preserving_order() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ninclude_paths = [\"/shared\", \"/cfg\"]\n",
        );
        write(root, "main.p", "");

        let overrides = ConfigOverrides {
            // `/shared` is named by both a flag and the config: it must appear
            // once, in the flag's earlier position.
            include_paths: vec![PathBuf::from("/first"), PathBuf::from("/shared")],
            ..Default::default()
        };
        let (config, _) = PipelineConfig::resolve(&root.join("main.p"), &overrides);

        assert_eq!(
            config.include_paths,
            vec![
                PathBuf::from("/first"),
                PathBuf::from("/shared"),
                PathBuf::from("/cfg"),
            ]
        );
    }

    /// A relative `-I` is absolutized against the working directory — where the
    /// user typed it — so the preprocessor never has to resolve a path whose
    /// meaning depends on where the process happens to be by then.
    #[test]
    fn relative_cli_include_paths_are_absolutized_against_the_cwd() {
        let tmp = TempDir::new().unwrap();
        write(tmp.path(), "lonely.p", "");

        let overrides = ConfigOverrides {
            include_paths: vec![PathBuf::from("some/rel/inc")],
            ..Default::default()
        };
        let (config, _) = PipelineConfig::resolve(&tmp.path().join("lonely.p"), &overrides);

        assert_eq!(config.include_paths.len(), 1);
        let resolved = &config.include_paths[0];
        assert!(resolved.is_absolute(), "got {}", resolved.display());
        assert!(
            resolved.ends_with("some/rel/inc"),
            "got {}",
            resolved.display()
        );
    }

    /// Config-relative include paths anchor to the directory holding
    /// `oxabl.toml`, not to the anchor's own subdirectory.
    #[test]
    fn config_relative_include_paths_anchor_to_workspace_root() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\"inc\"]\n",
        );
        let deep = root.join("a").join("b");
        fs::create_dir_all(&deep).unwrap();
        write(&deep, "deep.p", "");

        let (config, _) =
            PipelineConfig::resolve(&deep.join("deep.p"), &ConfigOverrides::default());
        assert_eq!(config.include_paths, vec![root.join("inc")]);
    }

    /// A malformed config is a warning, never an error, and is reported *once* —
    /// not once per surface it would have fed, which is the multiplication the
    /// three `resolved_*` helpers produce today.
    #[test]
    fn malformed_config_yields_defaults_and_exactly_one_warning() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(root, "oxabl.toml", "this is not valid toml {{{");
        write(root, "main.p", "");

        let overrides = ConfigOverrides {
            include_paths: vec![PathBuf::from("/flag")],
            ..Default::default()
        };
        let (config, warnings) = PipelineConfig::resolve(&root.join("main.p"), &overrides);

        assert_eq!(warnings.len(), 1, "{warnings:?}");
        assert!(matches!(warnings[0], ConfigWarning::Config(_)));
        assert!(warnings[0].to_string().contains("oxabl.toml"));

        // Overrides survive; every configured surface degrades to its default.
        assert_eq!(config.include_paths, vec![PathBuf::from("/flag")]);
        assert_eq!(rule_severity(&config, "LINT0001"), Some(Severity::Error));
        assert_eq!(
            config.style.to_toml().unwrap(),
            StyleGuide::default_base().to_toml().unwrap()
        );
        assert!(!config.schema_loaded);
    }

    /// An unknown `[workspace.lint]` key is a hard parse error
    /// (`deny_unknown_fields`), so it takes the same single-warning path.
    #[test]
    fn unknown_lint_key_is_one_warning_not_three() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.lint]\nnonexistent-rule = \"warn\"\n",
        );
        write(root, "main.p", "");

        let (_, warnings) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());
        assert_eq!(warnings.len(), 1, "{warnings:?}");
    }

    /// An unconfigured project is not a misconfigured one: defaults, no warning.
    #[test]
    fn missing_config_yields_defaults_and_no_warnings() {
        let tmp = TempDir::new().unwrap();
        write(tmp.path(), "lonely.p", "");

        let (config, warnings) =
            PipelineConfig::resolve(&tmp.path().join("lonely.p"), &ConfigOverrides::default());

        assert!(warnings.is_empty(), "{warnings:?}");
        assert!(config.include_paths.is_empty());
        assert!(!config.schema_loaded);
        assert_eq!(
            config.style.to_toml().unwrap(),
            StyleGuide::default_base().to_toml().unwrap()
        );
        assert_eq!(rule_severity(&config, "LINT0005"), Some(Severity::Info));
    }

    /// `check <dir>` and `analyze <dir>/file.p` must see the same configuration.
    #[test]
    fn file_anchor_and_parent_dir_anchor_resolve_identically() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ninclude_paths = [\"inc\"]\n\
             [workspace.style]\nindent_size = 3\n",
        );
        write(root, "main.p", "");

        let (from_file, _) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());
        let (from_dir, _) = PipelineConfig::resolve(root, &ConfigOverrides::default());

        assert_eq!(from_file.include_paths, from_dir.include_paths);
        assert_eq!(from_file.style.indent_size, from_dir.style.indent_size);
        assert_eq!(from_file.style.indent_size, 3);
    }

    /// `--style` names a whole guide, so it replaces the configured table rather
    /// than merging with it — while the *other* surfaces still come from the
    /// same single parse.
    #[test]
    fn style_override_wins_wholesale_without_losing_other_surfaces() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ninclude_paths = [\"inc\"]\n\
             [workspace.style]\nindent_size = 2\n",
        );
        write(root, "main.p", "");

        let overrides = ConfigOverrides {
            style: Some(StyleGuide::oestandards()),
            ..Default::default()
        };
        let (config, _) = PipelineConfig::resolve(&root.join("main.p"), &overrides);

        assert_eq!(
            config.style.to_toml().unwrap(),
            StyleGuide::oestandards().to_toml().unwrap(),
            "an explicit --style must ignore the discovered table"
        );
        assert_eq!(
            config.include_paths,
            vec![root.join("inc")],
            "a style override must not suppress the rest of the resolution"
        );
    }

    /// The distinction `schema_loaded` exists to preserve: an empty `.df` is a
    /// loaded schema, so schema-dependent diagnostics stay on.
    #[test]
    fn empty_df_reads_as_loaded_and_no_schema_path_does_not() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(root, "empty.df", "");
        write(root, "main.p", "");

        let overrides = ConfigOverrides {
            schema_path: Some(root.join("empty.df")),
            ..Default::default()
        };
        let (config, _) = PipelineConfig::resolve(&root.join("main.p"), &overrides);
        assert!(
            config.schema.is_empty(),
            "an empty .df declares no tables..."
        );
        assert!(
            config.schema_loaded,
            "...but it is still a schema the user supplied"
        );

        let (config, _) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());
        assert!(!config.schema_loaded, "no schema path supplied");
    }

    fn preprocessor_of(table: &str, overrides: &ConfigOverrides) -> PreprocessorConfig {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        fs::create_dir_all(root.join("schema")).unwrap();
        for name in ["ledger.df", "Stock.DF", "STOCK.df", "notes.txt"] {
            write(&root.join("schema"), name, "");
        }
        write(root, "main.p", "");
        write(
            root,
            "oxabl.toml",
            &format!("[workspace]\nname = \"p\"\n{table}"),
        );
        let (config, _) = PipelineConfig::resolve(&root.join("main.p"), overrides);
        config.preprocessor
    }

    const SCHEMA_FILES: &str = "[workspace.schema]\nfiles = [\"schema/ledger.df\", \"schema/Stock.DF\", \"schema/STOCK.df\"]\n";

    /// The schema files are the databases the code compiles against, so each
    /// one's name is a connected logical database, once however it is cased. The
    /// names stay apart from the stated list, as a file name is only a guess.
    #[test]
    fn databases_default_to_the_names_of_the_schema_files() {
        let pp = preprocessor_of(SCHEMA_FILES, &ConfigOverrides::default());
        assert_eq!(pp.inferred_databases.unwrap(), ["ledger", "Stock"]);
        assert_eq!(pp.databases, None);
    }

    #[test]
    fn a_schema_directory_names_a_database_per_df_file() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        fs::create_dir_all(root.join("schema")).unwrap();
        write(&root.join("schema"), "ledger.df", "");
        write(&root.join("schema"), "stock.df", "");
        write(&root.join("schema"), "readme.txt", "");
        write(root, "main.p", "");

        let overrides = ConfigOverrides {
            schema_path: Some(root.join("schema")),
            ..Default::default()
        };
        let (config, _) = PipelineConfig::resolve(&root.join("main.p"), &overrides);
        assert_eq!(
            config.preprocessor.inferred_databases.unwrap(),
            ["ledger", "stock"]
        );

        let overrides = ConfigOverrides {
            schema_path: Some(root.join("schema/stock.df")),
            ..Default::default()
        };
        let (config, _) = PipelineConfig::resolve(&root.join("main.p"), &overrides);
        assert_eq!(config.preprocessor.inferred_databases.unwrap(), ["stock"]);
    }

    #[test]
    fn a_configured_database_list_replaces_the_schema_names() {
        let table = format!("{SCHEMA_FILES}[workspace.preprocessor]\ndatabases = [\"main\"]\n");
        let pp = preprocessor_of(&table, &ConfigOverrides::default());
        assert_eq!(pp.databases.unwrap(), ["main"]);
        assert_eq!(pp.inferred_databases, None);
        let table = format!("{SCHEMA_FILES}[workspace.preprocessor]\ndatabases = []\n");
        let pp = preprocessor_of(&table, &ConfigOverrides::default());
        assert_eq!(pp.databases.unwrap(), Vec::<String>::new());
        assert_eq!(pp.inferred_databases, None);
    }

    #[test]
    fn no_schema_and_no_list_leave_the_databases_unknown() {
        let pp = preprocessor_of("", &ConfigOverrides::default());
        assert_eq!((pp.databases, pp.inferred_databases), (None, None));

        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(root, "main.p", "");
        write(
            root,
            "oxabl.toml",
            &format!("[workspace]\nname = \"p\"\n{SCHEMA_FILES}"),
        );
        let (config, _) =
            PipelineConfig::resolve_style_only(&root.join("main.p"), &ConfigOverrides::default());
        assert_eq!(config.preprocessor.databases, None);
        assert_eq!(config.preprocessor.inferred_databases, None);
    }

    /// A `--schema` *directory* holding no `.df` file is a misconfiguration, not
    /// a request for schemaless resolution (A2).
    ///
    /// Hard-coding `schema_loaded = true` here turned a typo'd `--schema` path
    /// into an `undefined-symbol` error on every table reference in the tree plus
    /// a `LINT0003` on every field — a flood of findings about correct code, with
    /// nothing anywhere saying the schema had not loaded. The distinction that
    /// matters is *directory with no matches* versus *a named file*: an
    /// explicitly named empty `.df` is stated user intent and stays loaded.
    #[test]
    fn schema_dir_with_no_df_files_warns_and_does_not_read_as_loaded() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        let schema_dir = root.join("schema");
        fs::create_dir_all(&schema_dir).unwrap();
        write(root, "main.p", "");

        let overrides = ConfigOverrides {
            schema_path: Some(schema_dir),
            ..Default::default()
        };
        let (config, warnings) = PipelineConfig::resolve(&root.join("main.p"), &overrides);

        assert!(
            !config.schema_loaded,
            "a directory with no .df must not read as a loaded schema"
        );
        assert!(config.schema.is_empty());
        assert!(
            warnings
                .iter()
                .any(|w| w.to_string().contains("no .df files")),
            "the misconfiguration must be reported, got: {warnings:?}"
        );
    }

    /// An unreadable `--schema` directory reports the I/O error itself, so the
    /// message names the real cause rather than the empty result it produced.
    #[cfg(unix)]
    #[test]
    fn unreadable_schema_dir_warns_with_the_io_error_and_does_not_read_as_loaded() {
        use std::os::unix::fs::PermissionsExt;

        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        let schema_dir = root.join("schema");
        fs::create_dir_all(&schema_dir).unwrap();
        write(&schema_dir, "s.df", "ADD TABLE \"Customer\"\n");
        write(root, "main.p", "");
        fs::set_permissions(&schema_dir, fs::Permissions::from_mode(0o000)).unwrap();

        if fs::read_dir(&schema_dir).is_ok() {
            eprintln!(
                "skipping: this process can list a 0o000 directory (running privileged), \
                 so there is no unreadable-directory case to observe"
            );
            return;
        }

        let overrides = ConfigOverrides {
            schema_path: Some(schema_dir.clone()),
            ..Default::default()
        };
        let (config, warnings) = PipelineConfig::resolve(&root.join("main.p"), &overrides);

        // Restore before the assertions so a failure still lets TempDir clean up.
        fs::set_permissions(&schema_dir, fs::Permissions::from_mode(0o755)).unwrap();

        assert!(!config.schema_loaded);
        assert!(
            warnings
                .iter()
                .any(|w| matches!(w, ConfigWarning::SchemaPath(_))),
            "expected a schema-path warning, got: {warnings:?}"
        );
    }

    /// `--schema` replaces `[workspace.schema].files` rather than adding to it,
    /// matching the whole-selection semantics of `--style`.
    #[test]
    fn schema_override_replaces_configured_files() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"absent.df\"]\n",
        );
        write(root, "empty.df", "");
        write(root, "main.p", "");

        let overrides = ConfigOverrides {
            schema_path: Some(root.join("empty.df")),
            ..Default::default()
        };
        let (config, warnings) = PipelineConfig::resolve(&root.join("main.p"), &overrides);

        assert!(config.schema_loaded);
        assert!(
            warnings.is_empty(),
            "the configured (missing) file must not be read at all: {warnings:?}"
        );
    }

    /// `resolve_style_only` reads the style from the same single parse but opens no
    /// `.df` and reports no schema problem (D2) — the surface a style-only client
    /// like [`FormatPipeline`](crate::FormatPipeline) can actually act on.
    #[test]
    fn resolve_style_only_reads_the_style_and_no_schema() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.schema]\nfiles = [\"absent.df\"]\n\
             [workspace.style]\nindent_size = 2\n",
        );
        write(root, "main.p", "");

        let (config, warnings) =
            PipelineConfig::resolve_style_only(&root.join("main.p"), &ConfigOverrides::default());

        assert_eq!(config.style.indent_size, 2, "the style still resolves");
        assert!(!config.schema_loaded);
        assert!(config.schema.is_empty());
        assert!(
            warnings.is_empty(),
            "an unreadable .df that was never opened cannot warn: {warnings:?}"
        );

        // …and the same tree through the full resolver does warn, so the
        // difference is the schema step and not the fixture.
        let (_, warnings) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());
        assert!(
            warnings
                .iter()
                .any(|w| matches!(w, ConfigWarning::Schema(_))),
            "{warnings:?}"
        );
    }

    /// A schema-free resolution still reports a config it could not parse: the
    /// skipped step is the schema, not the honesty about the file.
    #[test]
    fn resolve_style_only_still_reports_an_unusable_config() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(root, "oxabl.toml", "this is not valid toml {{{");
        write(root, "main.p", "");

        let (config, warnings) =
            PipelineConfig::resolve_style_only(&root.join("main.p"), &ConfigOverrides::default());

        assert_eq!(warnings.len(), 1, "{warnings:?}");
        assert!(matches!(warnings[0], ConfigWarning::Config(_)));
        assert_eq!(
            config.style.to_toml().unwrap(),
            StyleGuide::default_base().to_toml().unwrap()
        );
    }

    /// A configured `.df` that cannot be read is a warning, not a failure — and
    /// the resolution still reports the schema as loaded, since the user asked
    /// for one.
    #[test]
    fn unreadable_configured_schema_file_warns_without_failing() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"absent.df\"]\n",
        );
        write(root, "main.p", "");

        let (config, warnings) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());

        assert!(config.schema_loaded);
        assert!(
            warnings
                .iter()
                .any(|w| matches!(w, ConfigWarning::Schema(_))),
            "{warnings:?}"
        );
    }

    /// A *directory* in `[workspace.schema].files` is the same misconfiguration as
    /// a `--schema` directory holding no `.df`, and gets the same answer. It used
    /// to reach `SchemaLoader` as a file, which reported `Is a directory` and left
    /// an empty schema reading as loaded — every symbol in the run then came back
    /// undefined.
    #[test]
    fn configured_schema_dir_with_no_df_files_warns_and_does_not_read_as_loaded() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        fs::create_dir_all(root.join("sch")).unwrap();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"sch\"]\n",
        );
        write(root, "main.p", "");

        let (config, warnings) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());

        assert!(
            !config.schema_loaded,
            "a configured directory with no .df must not read as a loaded schema"
        );
        assert!(config.schema.is_empty());
        assert!(
            warnings
                .iter()
                .any(|w| matches!(w, ConfigWarning::SchemaPath(_))),
            "expected a schema-path warning, got: {warnings:?}"
        );
    }

    /// The other half: a configured directory that *does* hold a `.df` loads it,
    /// so routing configured entries through the directory handling did not cost
    /// the capability.
    #[test]
    fn configured_schema_dir_holding_a_df_loads_it() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        let schema_dir = root.join("sch");
        fs::create_dir_all(&schema_dir).unwrap();
        write(&schema_dir, "s.df", "ADD TABLE \"Customer\"\n");
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"sch\"]\n",
        );
        write(root, "main.p", "");

        let (config, warnings) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());

        assert!(config.schema_loaded, "{warnings:?}");
        assert!(!config.schema.is_empty());
        assert!(
            !warnings
                .iter()
                .any(|w| matches!(w, ConfigWarning::SchemaPath(_))),
            "a directory that matched should not warn: {warnings:?}"
        );
    }

    /// `resolve_from_config` derives all three surfaces from one already-parsed
    /// value, with no config I/O of its own — so no path exists through which a
    /// single resolution reads `oxabl.toml` twice (KTD3). The proof is that it
    /// works at all against a root directory holding **no** `oxabl.toml`: a
    /// re-reading implementation would find nothing there and lose the values.
    #[test]
    fn resolve_from_config_derives_every_surface_without_reading_a_file() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        assert!(
            !root.join("oxabl.toml").exists(),
            "the fixture must not have a config file on disk"
        );

        let parsed = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ninclude_paths = [\"inc\"]\n\
             [workspace.lint]\nundefined-symbol = \"off\"\n\
             [workspace.style]\nindent_size = 7\n",
        )
        .unwrap();

        let (config, warnings) = resolve_from_config(&parsed, root, &ConfigOverrides::default());

        assert!(warnings.is_empty(), "{warnings:?}");
        assert_eq!(config.include_paths, vec![root.join("inc")]);
        assert_eq!(rule_severity(&config, "LINT0001"), None);
        assert_eq!(config.style.indent_size, 7);
    }

    #[test]
    fn the_source_encoding_reaches_the_config_and_the_schema_files() {
        use oxabl_workspace::SourceEncoding;
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        fs::write(
            root.join("ledger.df"),
            b"ADD TABLE \"cust\"\n  DESCRIPTION \"caf\xe9\"\nADD FIELD \"id\" OF \"cust\" AS integer\n",
        )
        .unwrap();
        let toml = |sources: &str| {
            format!(
                "[workspace]\nname = \"p\"\n[workspace.sources]\n{sources}\
                 [workspace.schema]\nfiles = [\"ledger.df\"]\n"
            )
        };

        fs::write(root.join("oxabl.toml"), toml("")).unwrap();
        let (config, warnings) = PipelineConfig::resolve(root, &ConfigOverrides::default());
        assert_eq!(config.decoding, SourceDecoding::default());
        assert!(!warnings.is_empty(), "invalid UTF-8 is a schema warning");
        assert!(config.schema.is_empty());

        fs::write(
            root.join("oxabl.toml"),
            toml("encoding = \"windows-1252\"\n"),
        )
        .unwrap();
        let (config, warnings) = PipelineConfig::resolve(root, &ConfigOverrides::default());
        assert_eq!(config.decoding.encoding, SourceEncoding::Windows1252);
        assert_eq!(warnings, []);
        assert!(!config.schema.is_empty());
    }

    #[test]
    fn root_extensions_are_normalized_and_a_bad_entry_warns() {
        let tmp = TempDir::new().unwrap();
        fs::write(
            tmp.path().join("oxabl.toml"),
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\nroot_extensions = [\".p\", \"i\", \"pp\"]\n",
        )
        .unwrap();
        let (config, warnings) = PipelineConfig::resolve(tmp.path(), &ConfigOverrides::default());
        assert_eq!(config.root_extensions, ["p", "pp"]);
        assert_eq!(warnings, [ConfigWarning::RootExtension("i".to_string())]);
        assert_eq!(
            PipelineConfig::default().root_extensions,
            ["p", "w", "cls", "v"]
        );
    }

    #[test]
    fn source_excludes_are_compiled_and_a_bad_pattern_warns() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        fs::write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\nexclude = [\"**/templates\", \"a/[\"]\n",
        )
        .unwrap();
        let (config, warnings) = PipelineConfig::resolve(root, &ConfigOverrides::default());
        assert_eq!(config.config_root.as_deref(), Some(root));
        assert!(config.source_excludes.excludes("src/templates/T.cls"));
        assert!(!config.source_excludes.excludes("src/app/T.cls"));
        assert_eq!(warnings.len(), 1, "{warnings:?}");
        assert!(
            matches!(&warnings[0], ConfigWarning::SourceExclude(message)
                if message.contains("[workspace.sources].exclude") && message.contains("a/[")),
            "{warnings:?}"
        );
    }

    #[test]
    fn run_extensions_are_normalized_and_a_bad_entry_warns() {
        let parsed = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\nrun_extensions = [\".p\", \"\", \"a/b\", \"w\"]\n",
        )
        .unwrap();

        let (config, warnings) = resolve_from_config(
            &parsed,
            Path::new("/nonexistent-root"),
            &ConfigOverrides::default(),
        );

        assert_eq!(config.run_extensions, ["p", "w"]);
        assert_eq!(
            warnings,
            [
                ConfigWarning::RunExtension(String::new()),
                ConfigWarning::RunExtension("a/b".to_string()),
            ]
        );
    }

    /// The nearest `oxabl.toml` wins, as with every ancestor-walking tool.
    #[test]
    fn nearest_ancestor_config_shadows_a_parent() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.style]\nindent_size = 8\n",
        );
        let deep = root.join("a").join("b");
        fs::create_dir_all(&deep).unwrap();
        write(
            &deep,
            "oxabl.toml",
            "[workspace]\nname = \"child\"\n[workspace.style]\nindent_size = 2\n",
        );
        write(&deep, "deep.p", "");

        let (config, _) =
            PipelineConfig::resolve(&deep.join("deep.p"), &ConfigOverrides::default());
        assert_eq!(config.style.indent_size, 2);
    }

    #[test]
    fn config_warning_renders_readably() {
        let w = ConfigWarning::Config("failed to parse oxabl.toml: boom".to_string());
        assert_eq!(w.to_string(), "failed to parse oxabl.toml: boom");
    }

    #[test]
    fn root_relative_paths_come_first_resolved_against_the_files_directory() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ninclude_paths = [\"inc\", \"app/rf\"]\n\
             root_relative_include_paths = [\".\", \"rf\"]\n",
        );
        let (config, _) = PipelineConfig::resolve(root, &ConfigOverrides::default());
        assert_eq!(
            config.root_relative_include_paths,
            [".", "rf"].map(PathBuf::from)
        );
        assert_eq!(
            config.include_paths,
            [root.join("inc"), root.join("app/rf")]
        );

        let file = root.join("app/main.p");
        assert_eq!(
            config.include_paths_for(Some(&file), "").into_owned(),
            [root.join("app"), root.join("app/rf"), root.join("inc")]
        );
        assert_eq!(
            config.include_paths_for(None, "").into_owned(),
            config.include_paths
        );
        assert!(config.searches_any_path());
    }

    #[test]
    fn class_listing_paths_leave_out_directories_that_came_from_dlc() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\n\
             include_paths = [\".\", \"$DLC/tty\", \"$DLC/src\", \"$DLC\"]\n\
             dlc = \"/fake/dlc\"\n",
        );
        let (config, _) = PipelineConfig::resolve(root, &ConfigOverrides::default());
        let dlc = PathBuf::from("/fake/dlc");
        assert_eq!(
            config.include_paths,
            [
                root.join("."),
                dlc.join("tty"),
                dlc.join("src"),
                dlc.clone()
            ]
        );
        assert_eq!(
            config.dlc_include_paths,
            [dlc.join("tty"), dlc.join("src"), dlc]
        );
        assert_eq!(
            config.class_listing_paths_for(None, "").into_owned(),
            [root.join(".")]
        );
    }

    #[test]
    fn the_dlc_override_wins_over_the_file_and_the_default_reads_no_environment() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\n\
             include_paths = [\"$DLC/tty\"]\n\
             dlc = \"/from/file\"\n",
        );
        let overrides = ConfigOverrides {
            dlc_sources: Some(PathBuf::from("/from/override")),
            ..ConfigOverrides::default()
        };
        let (config, _) = PipelineConfig::resolve(root, &overrides);
        assert_eq!(config.include_paths, [PathBuf::from("/from/override/tty")]);
        let (config, _) = PipelineConfig::resolve(root, &ConfigOverrides::default());
        assert_eq!(config.include_paths, [PathBuf::from("/from/file/tty")]);
    }

    #[test]
    fn class_listing_paths_match_the_include_paths_without_dlc_entries() {
        let config = PipelineConfig {
            include_paths: vec![PathBuf::from("/inc")],
            ..PipelineConfig::default()
        };
        assert!(matches!(
            config.class_listing_paths_for(Some(Path::new("/app/main.p")), ""),
            Cow::Borrowed(paths) if paths == [PathBuf::from("/inc")]
        ));
        assert_eq!(
            config.class_listing_paths_for(Some(Path::new("/app/main.p")), ""),
            config.include_paths_for(Some(Path::new("/app/main.p")), "")
        );
    }

    #[test]
    fn an_explicit_workspace_path_that_matches_a_dlc_directory_stays_listed() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [workspace.sources]\ninclude_paths = [\"$DLC/tty\", \"dlc/tty\"]\n\
             dlc = \"dlc\"\n",
        );
        let (config, _) = PipelineConfig::resolve(root, &ConfigOverrides::default());
        let directory = root.join("dlc/tty");
        assert_eq!(config.include_paths, std::slice::from_ref(&directory));
        assert!(
            config.dlc_include_paths.is_empty(),
            "{:?}",
            config.dlc_include_paths
        );
        assert_eq!(
            config.class_listing_paths_for(None, "").into_owned(),
            [directory]
        );
    }

    #[test]
    fn without_root_relative_paths_every_file_searches_the_include_paths() {
        let config = PipelineConfig {
            include_paths: vec![PathBuf::from("/inc")],
            ..PipelineConfig::default()
        };
        assert!(matches!(
            config.include_paths_for(Some(Path::new("/app/main.p")), ""),
            Cow::Borrowed(paths) if paths == [PathBuf::from("/inc")]
        ));
        let none = PipelineConfig {
            root_relative_include_paths: vec![PathBuf::from(".")],
            ..PipelineConfig::default()
        };
        assert!(none.searches_any_path());
        assert!(!PipelineConfig::default().searches_any_path());
    }

    #[test]
    fn assemblies_xml_is_read_through_the_file_system() {
        let ws = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        let load = |fs: &oxabl_workspace::InMemoryFileSystem| {
            let (mut config, _) =
                resolve_from_config_deferred(&ws, Path::new("/ws"), &ConfigOverrides::default());
            config.load_schema_from_fs(&ws, Path::new("/ws"), fs);
            config.has_assemblies
        };
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        assert!(!load(&fs));
        fs.insert(PathBuf::from("/ws/assemblies.xml"), "<assemblies/>");
        assert!(load(&fs));
    }

    #[test]
    fn a_parameter_file_in_a_command_may_name_assemblies() {
        let has = |toml: &str| {
            let ws = WorkspaceConfig::from_toml(toml).unwrap();
            let (config, _) =
                resolve_from_config_deferred(&ws, Path::new("/ws"), &ConfigOverrides::default());
            config.has_assemblies
        };
        assert!(!has(
            "[workspace]\nname = \"p\"\n[run]\nparameters = [\"-b\"]\n"
        ));
        for toml in [
            "[workspace]\nname = \"p\"\n[build.workers]\ncommand = [\"prowin\", \"-pf\", \"env.pf\"]\n",
            "[workspace]\nname = \"p\"\n[run]\nparameters = [\"-PF env.pf\"]\n",
            "[workspace]\nname = \"p\"\n[run]\ncommand = [\"x\", \"-pf\", \"a.pf\"]\n",
        ] {
            assert!(has(toml), "{toml}");
        }
    }

    #[test]
    fn a_readable_parameter_file_without_assemblies_is_an_input() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write(
            root,
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n\
             [build.workers]\ncommand = [\"prowin\", \"-pf\", \"connect.pf\"]\n",
        );
        write(root, "connect.pf", "-db mydb -S 50000\n");
        let none = ConfigOverrides::default();

        let (config, _, stamps) = PipelineConfig::resolve_with_inputs(root, &none);
        assert!(!config.has_assemblies);
        assert!(
            stamps.paths.contains(&root.join("connect.pf")),
            "{stamps:?}"
        );

        let (_, _, places) = PipelineConfig::resolve_for_editor_with_inputs(root, &none);
        assert!(
            places.paths.contains(&root.join("connect.pf")),
            "{places:?}"
        );
    }

    #[test]
    fn a_parameter_file_outside_the_workspace_root_is_an_input() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        let name = root.file_name().unwrap().to_string_lossy();
        let outside = root.parent().unwrap().join(format!("{name}-pf"));
        fs::create_dir_all(&outside).unwrap();
        fs::write(outside.join("connect.pf"), "-db mydb\n").unwrap();
        let relative = format!("../{name}-pf/connect.pf");
        write(
            root,
            "oxabl.toml",
            &format!(
                "[workspace]\nname = \"p\"\n\
                 [build.workers]\ncommand = [\"prowin\", \"-pf\", \"{relative}\"]\n"
            ),
        );
        let none = ConfigOverrides::default();
        let expected = root.join(&relative);

        let (config, _, stamps) = PipelineConfig::resolve_with_inputs(root, &none);
        assert!(!config.has_assemblies);
        assert!(stamps.paths.contains(&expected), "{stamps:?}");
        let (_, _, places) = PipelineConfig::resolve_for_editor_with_inputs(root, &none);
        assert!(places.paths.contains(&expected), "{places:?}");

        fs::remove_dir_all(&outside).unwrap();
    }

    #[test]
    fn load_schema_from_fs_loads_single_file_and_infers_db() {
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        fs.insert(
            PathBuf::from("/ws/schema/sp2k.df"),
            "ADD TABLE \"Customer\"\n  AREA \"Schema Area\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n",
        );
        let ws = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema/sp2k.df\"]\n",
        )
        .unwrap();
        let (mut config, resolve_warnings) =
            resolve_from_config_deferred(&ws, Path::new("/ws"), &ConfigOverrides::default());
        assert!(resolve_warnings.is_empty());
        assert!(!config.schema_loaded);

        let warnings = config.load_schema_from_fs(&ws, Path::new("/ws"), &fs);
        assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
        assert!(config.schema_loaded);
        assert!(config.schema.table("Customer").is_some());
        assert_eq!(
            config.preprocessor.inferred_databases,
            Some(vec!["sp2k".to_string()])
        );
    }

    #[test]
    fn load_schema_from_fs_expands_virtual_directory_sorted_and_warns_on_empty() {
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        // Second file alphabetically redeclares `Item` with an extra field,
        // proving sorted load order (a.df then b.df).
        fs.insert(
            PathBuf::from("/ws/schema/b.df"),
            "ADD TABLE \"Order\"\n  AREA \"Schema Area\"\n",
        );
        fs.insert(
            PathBuf::from("/ws/schema/a.df"),
            "ADD TABLE \"Customer\"\n  AREA \"Schema Area\"\n",
        );
        fs.insert(PathBuf::from("/ws/schema/notes.txt"), "ignored");
        let ws = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema\"]\n",
        )
        .unwrap();
        let (mut config, _) =
            resolve_from_config_deferred(&ws, Path::new("/ws"), &ConfigOverrides::default());
        let warnings = config.load_schema_from_fs(&ws, Path::new("/ws"), &fs);
        assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
        assert!(config.schema_loaded);
        assert!(config.schema.table("Customer").is_some());
        assert!(config.schema.table("Order").is_some());
        assert_eq!(
            config.preprocessor.inferred_databases,
            Some(vec!["a".to_string(), "b".to_string()])
        );

        // Directory with no `.df` files emits SchemaPath and leaves schema unloaded.
        let mut empty_fs = oxabl_workspace::InMemoryFileSystem::new();
        empty_fs.insert(PathBuf::from("/ws/empty/readme.txt"), "no schemas here");
        let empty_ws = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"empty\"]\n",
        )
        .unwrap();
        let (mut empty_config, _) =
            resolve_from_config_deferred(&empty_ws, Path::new("/ws"), &ConfigOverrides::default());
        let empty_warnings =
            empty_config.load_schema_from_fs(&empty_ws, Path::new("/ws"), &empty_fs);
        assert!(!empty_config.schema_loaded);
        assert!(
            empty_warnings
                .iter()
                .any(|w| matches!(w, ConfigWarning::SchemaPath(_))),
            "expected SchemaPath warning, got {empty_warnings:?}"
        );
    }

    // A schema folder loads in the same order from memory as from disk: the
    // order decides which file's copy of a table wins.
    #[test]
    fn load_schema_from_fs_orders_a_folder_like_the_disk_path() {
        let names = ["b.df", "B2.df", "a.df", "A1.df"];
        let dir = tempfile::tempdir().unwrap();
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        for name in names {
            std::fs::write(dir.path().join(name), "").unwrap();
            fs.insert(PathBuf::from("/ws/schema").join(name), "");
        }
        let on_disk: Vec<String> = oxabl_schema::df_files_in_dir(dir.path())
            .unwrap()
            .iter()
            .map(|f| f.file_stem().unwrap().to_string_lossy().into_owned())
            .collect();

        let ws = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema\"]\n",
        )
        .unwrap();
        let (mut config, _) =
            resolve_from_config_deferred(&ws, Path::new("/ws"), &ConfigOverrides::default());
        config.load_schema_from_fs(&ws, Path::new("/ws"), &fs);

        assert_eq!(config.preprocessor.inferred_databases, Some(on_disk));
    }

    #[test]
    fn load_schema_from_fs_deduplicates_last_write_wins_and_reports_missing_file() {
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        fs.insert(
            PathBuf::from("/ws/schema/sp2k.df"),
            "ADD TABLE \"Customer\"\n  AREA \"Schema Area\"\n",
        );
        let dup_ws = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n[workspace.schema]\n\
             files = [\"schema/sp2k.df\", \"schema/./sp2k.df\"]\n",
        )
        .unwrap();
        let (mut config, _) =
            resolve_from_config_deferred(&dup_ws, Path::new("/ws"), &ConfigOverrides::default());
        let warnings = config.load_schema_from_fs(&dup_ws, Path::new("/ws"), &fs);
        assert!(config.schema_loaded);
        assert_eq!(
            warnings
                .iter()
                .filter(|w| matches!(w, ConfigWarning::SchemaPath(_)))
                .count(),
            1,
            "expected one duplicate-path warning, got {warnings:?}"
        );

        let missing_ws = WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema/missing.df\"]\n",
        )
        .unwrap();
        let (mut missing_config, _) = resolve_from_config_deferred(
            &missing_ws,
            Path::new("/ws"),
            &ConfigOverrides::default(),
        );
        let missing_warnings =
            missing_config.load_schema_from_fs(&missing_ws, Path::new("/ws"), &fs);
        assert!(
            missing_warnings
                .iter()
                .any(|w| matches!(w, ConfigWarning::Schema(d) if d.code.0 == "SCHEMA0001")),
            "expected SCHEMA0001 warning, got {missing_warnings:?}"
        );
    }

    fn derived(toml: &str) -> PipelineConfig {
        let parsed =
            WorkspaceConfig::from_toml(&format!("[workspace]\nname = \"p\"\n{toml}")).unwrap();
        resolve_from_config(&parsed, Path::new("/ws"), &ConfigOverrides::default()).0
    }

    #[test]
    fn an_undeclared_library_include_path_stays_unlisted() {
        let config = derived("[workspace.sources]\ninclude_paths = [\"$LIB:vendor\"]\n");
        assert!(config.has_unlisted_include_paths);
    }

    #[test]
    fn declared_libraries_supply_their_packages_as_external() {
        let config = derived(
            "[workspace.sources]\ninclude_paths = [\"$LIB:vendor\", \"$LIB:OpenEdge.Net\"]\n\
             [workspace.libraries]\n\
             vendor = { packages = [\"vendor\", \"VENDOR.\"] }\n\
             \"OpenEdge.Net\" = { packages = [\"OpenEdge.Net.\"] }\n",
        );
        assert!(!config.has_unlisted_include_paths);
        assert_eq!(
            config
                .external_packages
                .iter()
                .filter(|prefix| *prefix == "vendor.")
                .count(),
            1,
            "{:?}",
            config.external_packages
        );
        assert!(
            config
                .external_packages
                .contains(&"openedge.net.".to_string()),
            "{:?}",
            config.external_packages
        );
    }

    #[test]
    fn a_procedure_only_library_is_listed() {
        let config = derived(
            "[workspace.sources]\ninclude_paths = [\"$LIB:procs\"]\n\
             [workspace.libraries]\nprocs = { packages = [] }\n",
        );
        assert!(!config.has_unlisted_include_paths);
    }

    #[test]
    fn a_library_with_a_blank_package_entry_fails_closed() {
        for entry in ["", ".", "  ", " . "] {
            let config = derived(&format!(
                "[workspace.sources]\ninclude_paths = [\"$LIB:vendor\"]\n\
                 [workspace.libraries]\nvendor = {{ packages = [\"{entry}\"] }}\n"
            ));
            assert!(config.has_unlisted_include_paths, "entry {entry:?}");
        }
    }

    #[test]
    fn one_undeclared_library_beside_a_declared_one_fails_closed() {
        let config = derived(
            "[workspace.sources]\ninclude_paths = [\"$LIB:vendor\", \"$LIB:other\"]\n\
             [workspace.libraries]\nvendor = { packages = [\"vendor\"] }\n",
        );
        assert!(config.has_unlisted_include_paths);
    }
}
