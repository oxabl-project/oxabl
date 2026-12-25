//! Virtual in-memory project state behind the `project_*` WASM exports.
//!
//! Every analysis, inlay hint, hover, definition, completion, and format
//! result is delegated to `oxabl_pipeline` (R11), and every wire position is
//! derived through [`oxabl_pipeline::position`] (R13).

use std::collections::BTreeMap;
use std::path::{Component, Path, PathBuf};
use std::sync::Arc;

use oxabl::common::SourceMap;
use oxabl::workspace::{FeaturesConfig, FileSystem, InMemoryFileSystem, WorkspaceConfig};
use oxabl_pipeline::{
    ConfigOverrides, ConfigWarning, ExpandedUnit, Expansion, HintKinds, InlayHint, InlayKind,
    LintPipeline, Navigation, NavigationModel, PipelineConfig, completion, position,
    resolve_from_config_deferred,
};
use serde::{Deserialize, Serialize};

use crate::{FormatResponse, WireDiagnostic, WirePosition, diagnostic_to_wire, format_with_style};

const VIRTUAL_ROOT: &str = "/workspace";
const CONFIG_RELATIVE: &str = "oxabl.toml";
const MAX_PROJECT_FILES: usize = 64;
const MAX_FILE_BYTES: usize = 512 * 1024;
const MAX_TOTAL_BYTES: usize = 2 * 1024 * 1024;
const MAX_CONFIG_BYTES: usize = 64 * 1024;

const _: () = assert!(MAX_CONFIG_BYTES <= MAX_FILE_BYTES);
const _: () = assert!(MAX_FILE_BYTES <= MAX_TOTAL_BYTES);
const _: () = assert!(MAX_PROJECT_FILES > 0);

#[derive(Deserialize)]
struct ProjectOpenRequest {
    files: BTreeMap<String, String>,
    #[serde(default)]
    config: Option<String>,
    #[serde(default)]
    schemas: BTreeMap<String, String>,
}

#[derive(Clone, Serialize)]
pub(crate) struct WireConfigWarning {
    pub(crate) kind: &'static str,
    pub(crate) message: String,
}

#[derive(Serialize)]
pub(crate) struct ProjectStatusResponse {
    pub(crate) ok: bool,
    pub(crate) error: Option<String>,
    pub(crate) generation: u64,
    pub(crate) schema_loaded: bool,
    pub(crate) table_count: u32,
    pub(crate) warnings: Vec<WireConfigWarning>,
}

/// The browser reads every schema file as one database.
fn overrides() -> ConfigOverrides {
    ConfigOverrides {
        single_schema: true,
        ..ConfigOverrides::default()
    }
}

impl ProjectStatusResponse {
    pub(crate) fn err(message: impl Into<String>) -> Self {
        ProjectStatusResponse {
            ok: false,
            error: Some(message.into()),
            generation: 0,
            schema_loaded: false,
            table_count: 0,
            warnings: Vec::new(),
        }
    }
}

#[derive(Serialize)]
pub(crate) struct ProjectAnalyzeResponse {
    pub(crate) diagnostics: Vec<WireDiagnostic>,
    pub(crate) config_warnings: Vec<WireConfigWarning>,
    pub(crate) error: Option<String>,
}

impl ProjectAnalyzeResponse {
    pub(crate) fn err(message: impl Into<String>) -> Self {
        ProjectAnalyzeResponse {
            diagnostics: Vec::new(),
            config_warnings: Vec::new(),
            error: Some(message.into()),
        }
    }
}

fn default_true() -> bool {
    true
}

#[derive(Deserialize)]
struct InlayHintsRequest {
    #[serde(default = "default_true")]
    locks: bool,
    #[serde(default = "default_true")]
    index: bool,
    #[serde(default = "default_true")]
    scope: bool,
    #[serde(default = "default_true")]
    transactions: bool,
    #[serde(default)]
    parameters: bool,
}

impl Default for InlayHintsRequest {
    fn default() -> Self {
        InlayHintsRequest {
            locks: true,
            index: true,
            scope: true,
            transactions: true,
            parameters: false,
        }
    }
}

#[derive(Serialize)]
pub(crate) struct WireInlayHint {
    at: WirePosition,
    kind: &'static str,
    label: String,
    tooltip: String,
    after: bool,
}

#[derive(Serialize)]
pub(crate) struct InlayHintsResponse {
    pub(crate) hints: Vec<WireInlayHint>,
}

impl InlayHintsResponse {
    pub(crate) fn empty() -> Self {
        InlayHintsResponse { hints: Vec::new() }
    }
}

#[derive(Serialize)]
pub(crate) struct WireHover {
    contents: String,
    start: Option<WirePosition>,
    end: Option<WirePosition>,
}

#[derive(Serialize)]
pub(crate) struct WireTarget {
    path: String,
    start: Option<WirePosition>,
    end: Option<WirePosition>,
}

#[derive(Serialize)]
pub(crate) struct DefinitionsResponse {
    pub(crate) targets: Vec<WireTarget>,
}

impl DefinitionsResponse {
    pub(crate) fn empty() -> Self {
        DefinitionsResponse {
            targets: Vec::new(),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum WireResolveData {
    Doc {
        doc: u16,
    },
    Reference {
        key: String,
    },
    Symbol {
        generation: u64,
        path: String,
        symbol: u32,
    },
    Table {
        generation: u64,
        table: u32,
    },
    Field {
        generation: u64,
        table: u32,
        field: u32,
    },
    Path {
        path: String,
        entry: String,
    },
    Member {
        generation: u64,
        path: String,
        class: String,
        member_kind: String,
        name: String,
    },
}

#[derive(Serialize)]
pub(crate) struct WireCompletionItem {
    label: String,
    kind: &'static str,
    detail: Option<String>,
    sort_text: String,
    insert: String,
    snippet: bool,
    resolve_data: Option<WireResolveData>,
}

#[derive(Serialize)]
pub(crate) struct WireCompletionList {
    incomplete: bool,
    word_start: WirePosition,
    word_end: WirePosition,
    cursor: WirePosition,
    items: Vec<WireCompletionItem>,
}

#[derive(Serialize)]
pub(crate) struct ResolveCompletionResponse {
    pub(crate) documentation: Option<String>,
}

impl ResolveCompletionResponse {
    pub(crate) fn none() -> Self {
        ResolveCompletionResponse {
            documentation: None,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum FileKind {
    ConfigToml,
    SchemaDf,
    Abl,
}

struct MemberResolveQuery<'a> {
    generation: u64,
    path: &'a str,
    class: &'a str,
    member_kind: &'a str,
    name: &'a str,
}

struct CachedFile {
    path: PathBuf,
    generation: u64,
    source: Arc<str>,
    source_map: SourceMap,
    expansion: Expansion,
    unit: Option<Arc<ExpandedUnit>>,
    nav_model: Option<Arc<NavigationModel>>,
    raw_tokens: Option<Vec<completion::Token>>,
    class_memo: completion::ClassMemo,
}

pub(crate) struct ProjectState {
    fs: InMemoryFileSystem,
    file_bytes: BTreeMap<PathBuf, usize>,
    total_bytes: usize,
    config_text: Option<String>,
    workspace_config: Option<WorkspaceConfig>,
    pipeline_config: PipelineConfig,
    non_schema_warnings: Vec<WireConfigWarning>,
    schema_warnings: Vec<WireConfigWarning>,
    schema_paths: Vec<PathBuf>,
    generation: u64,
    cached: Option<CachedFile>,
}

impl ProjectState {
    pub(crate) fn open(json: &str) -> Result<Self, ProjectStatusResponse> {
        let request: ProjectOpenRequest = serde_json::from_str(json)
            .map_err(|e| ProjectStatusResponse::err(format!("invalid project request: {e}")))?;

        let mut state = ProjectState {
            fs: InMemoryFileSystem::new(),
            file_bytes: BTreeMap::new(),
            total_bytes: 0,
            config_text: None,
            workspace_config: None,
            pipeline_config: PipelineConfig::default(),
            non_schema_warnings: Vec::new(),
            schema_warnings: Vec::new(),
            schema_paths: Vec::new(),
            generation: 1,
            cached: None,
        };

        for (raw_path, text) in &request.files {
            state
                .insert_bounded(raw_path, text)
                .map_err(ProjectStatusResponse::err)?;
        }
        for (raw_path, text) in &request.schemas {
            state
                .insert_bounded(raw_path, text)
                .map_err(ProjectStatusResponse::err)?;
        }
        if let Some(config) = &request.config {
            state
                .insert_bounded(CONFIG_RELATIVE, config)
                .map_err(ProjectStatusResponse::err)?;
        }

        let cfg_path = config_path();
        state.config_text = state.fs.read(&cfg_path).ok().map(|s| s.to_string());
        state.resolve_config_and_schema();
        assert!(state.total_bytes <= MAX_TOTAL_BYTES);
        assert!(state.file_bytes.len() <= MAX_PROJECT_FILES);
        Ok(state)
    }

    pub(crate) fn status_ok(&self) -> ProjectStatusResponse {
        let table_count = u32::try_from(self.pipeline_config.schema.len()).unwrap_or(u32::MAX);
        ProjectStatusResponse {
            ok: true,
            error: None,
            generation: self.generation,
            schema_loaded: self.pipeline_config.schema_loaded,
            table_count,
            warnings: self.all_warnings(),
        }
    }

    pub(crate) fn update_file(&mut self, path: &str, text: &str) -> ProjectStatusResponse {
        let abs_path = match self.insert_bounded(path, text) {
            Ok(p) => p,
            Err(err) => return ProjectStatusResponse::err(err),
        };
        self.bump_generation();
        if abs_path == config_path() {
            self.config_text = Some(text.to_string());
            self.resolve_config_and_schema();
        } else if self.is_schema_file(&abs_path) {
            self.reload_schema_only();
        }
        self.status_ok()
    }

    pub(crate) fn remove_file(&mut self, path: &str) -> ProjectStatusResponse {
        let abs_path = match normalize_project_path(path) {
            Ok(p) => p,
            Err(err) => return ProjectStatusResponse::err(err),
        };
        let _removed = self.fs.remove(&abs_path);
        if let Some(prev) = self.file_bytes.remove(&abs_path) {
            self.total_bytes = self.total_bytes.saturating_sub(prev);
        }
        self.bump_generation();
        if abs_path == config_path() {
            self.config_text = None;
            self.resolve_config_and_schema();
        } else if self.is_schema_file(&abs_path) {
            self.reload_schema_only();
        }
        self.status_ok()
    }

    pub(crate) fn analyze(&mut self, path: &str) -> ProjectAnalyzeResponse {
        let abs_path = match normalize_project_path(path) {
            Ok(p) => p,
            Err(err) => return ProjectAnalyzeResponse::err(err),
        };
        if !self.fs.exists(&abs_path) {
            return ProjectAnalyzeResponse::err(format!("file not found: {path}"));
        }
        match file_kind(&abs_path) {
            FileKind::ConfigToml => {
                return ProjectAnalyzeResponse {
                    diagnostics: Vec::new(),
                    config_warnings: self.non_schema_warnings.clone(),
                    error: None,
                };
            }
            FileKind::SchemaDf => {
                return ProjectAnalyzeResponse {
                    diagnostics: Vec::new(),
                    config_warnings: self.schema_warnings.clone(),
                    error: None,
                };
            }
            FileKind::Abl => {}
        }
        if !self.pipeline_config.features.diagnostics {
            return ProjectAnalyzeResponse {
                diagnostics: Vec::new(),
                config_warnings: self.all_warnings(),
                error: None,
            };
        }
        if let Err(err) = self.ensure_cached(&abs_path) {
            return ProjectAnalyzeResponse::err(err);
        }
        let Some(cached) = self.cached.as_ref() else {
            return ProjectAnalyzeResponse::err("failed to cache file");
        };
        // The project's files are the whole listing: a class that none holds is
        // missing.
        let run = LintPipeline::new(&self.pipeline_config, &self.fs).with_deferred_class_listing();
        let pipeline = run.with_file(&abs_path);
        let result = match cached.unit.as_ref() {
            Some(unit) => pipeline.collect_unit(&cached.expansion, unit),
            None => pipeline.collect(&cached.expansion),
        };
        let diagnostics = result
            .into_diagnostics()
            .diagnostics
            .into_iter()
            .map(|diagnostic| diagnostic_to_wire(diagnostic, &cached.source_map))
            .collect();
        ProjectAnalyzeResponse {
            diagnostics,
            config_warnings: self.all_warnings(),
            error: None,
        }
    }

    pub(crate) fn inlay_hints(&mut self, path: &str, kinds_json: &str) -> InlayHintsResponse {
        let Ok(abs_path) = normalize_project_path(path) else {
            return InlayHintsResponse::empty();
        };
        if file_kind(&abs_path) != FileKind::Abl || !self.fs.exists(&abs_path) {
            return InlayHintsResponse::empty();
        }
        let request: InlayHintsRequest = if kinds_json.trim().is_empty() {
            InlayHintsRequest::default()
        } else {
            match serde_json::from_str(kinds_json) {
                Ok(req) => req,
                Err(_) => return InlayHintsResponse::empty(),
            }
        };
        if request.parameters {
            if self.ensure_nav_model(&abs_path).is_err() {
                return InlayHintsResponse::empty();
            }
        } else if self.ensure_cached(&abs_path).is_err() {
            return InlayHintsResponse::empty();
        }
        let Some(cached) = self.cached.as_ref() else {
            return InlayHintsResponse::empty();
        };
        let Some(unit) = cached.unit.as_ref() else {
            return InlayHintsResponse::empty();
        };
        let run = LintPipeline::new(&self.pipeline_config, &self.fs);
        let pipeline = run.with_file(&abs_path);
        let mut raw_hints = Vec::new();
        if pipeline.database_hints_enabled() {
            let db_kinds = HintKinds {
                locks: request.locks,
                index: request.index,
                scope: request.scope,
                transactions: request.transactions,
            };
            raw_hints.extend(pipeline.database_hints_of(
                &cached.source,
                &cached.expansion,
                unit,
                db_kinds,
            ));
        }
        if request.parameters
            && let Some(model) = cached.nav_model.as_ref()
        {
            let file_of = |id| pipeline.indexed_path(id);
            if let Some(nav) =
                pipeline.navigation_with_unit(&cached.expansion, unit, Arc::clone(model), &file_of)
            {
                raw_hints.extend(nav.parameter_hints(&abs_path));
                raw_hints.sort_by_key(|hint| hint.at);
            }
        }
        let hints = raw_hints
            .into_iter()
            .map(|hint| inlay_hint_to_wire(hint, &cached.source_map))
            .collect();
        InlayHintsResponse { hints }
    }

    pub(crate) fn hover(&mut self, path: &str, byte_offset: u32) -> Option<WireHover> {
        let abs_path = normalize_project_path(path).ok()?;
        if file_kind(&abs_path) != FileKind::Abl || !self.fs.exists(&abs_path) {
            return None;
        }
        self.ensure_nav_model(&abs_path).ok()?;
        let cached = self.cached.as_ref()?;
        let unit = cached.unit.as_ref()?;
        let model = cached.nav_model.as_ref()?;
        let run = LintPipeline::new(&self.pipeline_config, &self.fs);
        let pipeline = run.with_file(&abs_path);
        let file_of = |id| pipeline.indexed_path(id);
        let nav =
            pipeline.navigation_with_unit(&cached.expansion, unit, Arc::clone(model), &file_of)?;
        let hover = nav.hover(&abs_path, byte_offset)?;
        let (start, end) = match hover.span {
            Some(span) => {
                let resolved = position::resolve_offsets(&cached.source_map, span.start, span.end);
                (
                    Some(WirePosition::from(resolved.start)),
                    Some(WirePosition::from(resolved.end)),
                )
            }
            None => (None, None),
        };
        Some(WireHover {
            contents: hover.contents,
            start,
            end,
        })
    }

    pub(crate) fn definitions(&mut self, path: &str, byte_offset: u32) -> DefinitionsResponse {
        let Ok(abs_path) = normalize_project_path(path) else {
            return DefinitionsResponse::empty();
        };
        if file_kind(&abs_path) != FileKind::Abl || !self.fs.exists(&abs_path) {
            return DefinitionsResponse::empty();
        }
        if self.ensure_nav_model(&abs_path).is_err() {
            return DefinitionsResponse::empty();
        }
        let Some(cached) = self.cached.as_ref() else {
            return DefinitionsResponse::empty();
        };
        let (Some(unit), Some(model)) = (cached.unit.as_ref(), cached.nav_model.as_ref()) else {
            return DefinitionsResponse::empty();
        };
        let run = LintPipeline::new(&self.pipeline_config, &self.fs);
        let pipeline = run.with_file(&abs_path);
        let file_of = |id| pipeline.indexed_path(id);
        let Some(nav) =
            pipeline.navigation_with_unit(&cached.expansion, unit, Arc::clone(model), &file_of)
        else {
            return DefinitionsResponse::empty();
        };
        let targets = nav
            .definitions(&abs_path, byte_offset)
            .into_iter()
            .filter_map(|target| self.target_to_wire(target, cached))
            .collect();
        DefinitionsResponse { targets }
    }

    pub(crate) fn complete(
        &mut self,
        path: &str,
        byte_offset: u32,
        trigger: Option<&str>,
    ) -> Option<WireCompletionList> {
        let abs_path = normalize_project_path(path).ok()?;
        let rel_path = to_relative_path(&abs_path)?;
        if file_kind(&abs_path) != FileKind::Abl || !self.fs.exists(&abs_path) {
            return None;
        }
        self.ensure_nav_model(&abs_path).ok()?;
        self.ensure_raw_tokens(&abs_path).ok()?;
        let cached = self.cached.as_ref()?;
        let unit = cached.unit.as_ref()?;
        let model = cached.nav_model.as_ref()?;
        let run = LintPipeline::new(&self.pipeline_config, &self.fs);
        let pipeline = run.with_file(&abs_path);
        let file_of = |id| pipeline.indexed_path(id);
        let nav =
            pipeline.navigation_with_unit(&cached.expansion, unit, Arc::clone(model), &file_of)?;
        let listing = completion::FreshListing(&self.fs);
        let trigger_char = trigger.and_then(|s| s.chars().next());
        let base = completion::CompletionBase {
            navigation: &nav,
            text: &cached.source,
            fragment: is_include_path(&abs_path),
            stale: false,
            tokens: cached.raw_tokens.as_deref(),
            classes: Some(cached.class_memo.at(self.generation)),
            callees: None,
        };
        let request = completion::CompletionRequest {
            text: &cached.source,
            offset: byte_offset,
            path: &abs_path,
            keyword_case: self.pipeline_config.style.keyword_case,
            snippets: true,
            call_arguments: completion::CallArguments::None,
            trigger: trigger_char,
            config: &self.pipeline_config,
            listing: &listing,
            classes: None,
            relations: None,
        };
        let list = completion::complete(&request, Some(&base))?;
        Some(completion_list_to_wire(
            list,
            &cached.source_map,
            self.generation,
            &rel_path,
        ))
    }

    pub(crate) fn resolve_completion(&mut self, data_json: &str) -> ResolveCompletionResponse {
        let Ok(data) = serde_json::from_str::<WireResolveData>(data_json) else {
            return ResolveCompletionResponse::none();
        };
        let documentation = match data {
            WireResolveData::Doc { doc } => completion::keyword_documentation(doc),
            WireResolveData::Reference { key } => completion::reference_documentation(&key),
            WireResolveData::Path { path, entry } => {
                Some(completion::path_documentation(&path, Path::new(&entry)))
            }
            WireResolveData::Table { generation, table } => (generation == self.generation)
                .then(|| completion::table_documentation(&self.pipeline_config.schema, table, None))
                .flatten(),
            WireResolveData::Field {
                generation,
                table,
                field,
            } => (generation == self.generation)
                .then(|| {
                    completion::table_documentation(
                        &self.pipeline_config.schema,
                        table,
                        Some(field),
                    )
                })
                .flatten(),
            WireResolveData::Symbol {
                generation,
                path,
                symbol,
            } => self.resolve_symbol_doc(generation, &path, symbol),
            WireResolveData::Member {
                generation,
                path,
                class,
                member_kind,
                name,
            } => self.resolve_member_doc(&MemberResolveQuery {
                generation,
                path: &path,
                class: &class,
                member_kind: &member_kind,
                name: &name,
            }),
        };
        ResolveCompletionResponse { documentation }
    }

    pub(crate) fn format(&self, path: &str) -> FormatResponse {
        let abs_path = match normalize_project_path(path) {
            Ok(p) => p,
            Err(err) => {
                return FormatResponse {
                    source: String::new(),
                    changed: false,
                    error: Some(err),
                };
            }
        };
        let Ok(source) = self.fs.read(&abs_path) else {
            return FormatResponse {
                source: String::new(),
                changed: false,
                error: Some(format!("file not found: {path}")),
            };
        };
        if file_kind(&abs_path) != FileKind::Abl {
            return FormatResponse {
                source: source.to_string(),
                changed: false,
                error: Some("formatting is only supported for ABL files".to_string()),
            };
        }
        if !self.pipeline_config.features.format {
            return FormatResponse {
                source: source.to_string(),
                changed: false,
                error: Some("formatting is disabled in oxabl.toml".to_string()),
            };
        }
        format_with_style(&source, self.pipeline_config.style.clone())
    }

    fn resolve_symbol_doc(&mut self, generation: u64, path: &str, symbol: u32) -> Option<String> {
        if generation != self.generation {
            return None;
        }
        self.with_navigation(path, |nav| completion::symbol_documentation(nav, symbol))
    }

    fn resolve_member_doc(&mut self, query: &MemberResolveQuery<'_>) -> Option<String> {
        if query.generation != self.generation {
            return None;
        }
        self.with_navigation(query.path, |nav| {
            completion::member_documentation(nav, query.class, query.member_kind, query.name)
        })
    }

    fn with_navigation<T>(
        &mut self,
        path: &str,
        query: impl FnOnce(&Navigation<'_, '_>) -> Option<T>,
    ) -> Option<T> {
        let abs_path = normalize_project_path(path).ok()?;
        if file_kind(&abs_path) != FileKind::Abl || !self.fs.exists(&abs_path) {
            return None;
        }
        self.ensure_nav_model(&abs_path).ok()?;
        let cached = self.cached.as_ref()?;
        let unit = cached.unit.as_ref()?;
        let model = cached.nav_model.as_ref()?;
        let run = LintPipeline::new(&self.pipeline_config, &self.fs);
        let pipeline = run.with_file(&abs_path);
        let file_of = |id| pipeline.indexed_path(id);
        let nav =
            pipeline.navigation_with_unit(&cached.expansion, unit, Arc::clone(model), &file_of)?;
        query(&nav)
    }

    fn insert_bounded(&mut self, raw_path: &str, text: &str) -> Result<PathBuf, String> {
        let abs_path = normalize_project_path(raw_path)?;
        let len = text.len();
        if abs_path == config_path() && len > MAX_CONFIG_BYTES {
            return Err(format!(
                "config file exceeds limit of {MAX_CONFIG_BYTES} bytes"
            ));
        }
        if len > MAX_FILE_BYTES {
            return Err(format!(
                "file `{raw_path}` exceeds limit of {MAX_FILE_BYTES} bytes"
            ));
        }
        let prev = self.file_bytes.get(&abs_path).copied().unwrap_or(0);
        let is_new = !self.file_bytes.contains_key(&abs_path);
        if is_new && self.file_bytes.len() >= MAX_PROJECT_FILES {
            return Err(format!(
                "project exceeds limit of {MAX_PROJECT_FILES} files"
            ));
        }
        let next_total = self.total_bytes.saturating_sub(prev).saturating_add(len);
        if next_total > MAX_TOTAL_BYTES {
            return Err(format!(
                "project exceeds limit of {MAX_TOTAL_BYTES} total bytes"
            ));
        }
        self.fs.insert(abs_path.clone(), text);
        self.file_bytes.insert(abs_path.clone(), len);
        self.total_bytes = next_total;
        assert!(self.total_bytes <= MAX_TOTAL_BYTES);
        assert!(self.file_bytes.len() <= MAX_PROJECT_FILES);
        Ok(abs_path)
    }

    fn bump_generation(&mut self) {
        self.generation = self.generation.saturating_add(1);
        self.cached = None;
        assert!(self.generation > 0);
    }

    fn resolve_config_and_schema(&mut self) {
        let root = Path::new(VIRTUAL_ROOT);
        let Some(text) = self.config_text.as_deref() else {
            self.workspace_config = None;
            self.pipeline_config = PipelineConfig::default();
            self.non_schema_warnings.clear();
            self.schema_warnings.clear();
            self.schema_paths.clear();
            return;
        };
        match WorkspaceConfig::from_toml(text) {
            Ok(ws) => {
                let (mut pipeline, resolve_warnings) =
                    resolve_from_config_deferred(&ws, root, &overrides());
                let schema_warnings = pipeline.load_schema_from_fs(&ws, root, &self.fs);
                self.schema_paths = ws
                    .workspace
                    .schema
                    .files
                    .iter()
                    .map(|p| anchor_virtual_path(root, p))
                    .collect();
                self.workspace_config = Some(ws);
                self.pipeline_config = pipeline;
                self.non_schema_warnings = resolve_warnings
                    .into_iter()
                    .map(config_warning_to_wire)
                    .collect();
                self.schema_warnings = schema_warnings
                    .into_iter()
                    .map(config_warning_to_wire)
                    .collect();
            }
            Err(message) => {
                let (mut pipeline, mut warnings) =
                    resolve_from_config_deferred(&WorkspaceConfig::defaults(), root, &overrides());
                pipeline.features = FeaturesConfig::OFF;
                warnings.insert(0, ConfigWarning::Config(message));
                self.workspace_config = None;
                self.pipeline_config = pipeline;
                self.non_schema_warnings =
                    warnings.into_iter().map(config_warning_to_wire).collect();
                self.schema_warnings.clear();
                self.schema_paths.clear();
            }
        }
    }

    fn reload_schema_only(&mut self) {
        let Some(ws) = self.workspace_config.as_ref() else {
            return;
        };
        let warnings =
            self.pipeline_config
                .load_schema_from_fs(ws, Path::new(VIRTUAL_ROOT), &self.fs);
        self.schema_warnings = warnings.into_iter().map(config_warning_to_wire).collect();
    }

    fn is_schema_file(&self, abs_path: &Path) -> bool {
        if is_df_path(abs_path) {
            return true;
        }
        self.schema_paths
            .iter()
            .any(|configured| abs_path == configured || abs_path.starts_with(configured))
    }

    fn all_warnings(&self) -> Vec<WireConfigWarning> {
        let mut all =
            Vec::with_capacity(self.non_schema_warnings.len() + self.schema_warnings.len());
        all.extend(self.non_schema_warnings.iter().cloned());
        all.extend(self.schema_warnings.iter().cloned());
        all
    }

    fn ensure_cached(&mut self, abs_path: &Path) -> Result<(), String> {
        if let Some(cached) = self.cached.as_ref()
            && cached.path == abs_path
            && cached.generation == self.generation
        {
            return Ok(());
        }
        let source = self
            .fs
            .read(abs_path)
            .map_err(|e| format!("cannot read `{}`: {e}", abs_path.display()))?;
        let source_map = SourceMap::new(&source);
        let run = LintPipeline::new(&self.pipeline_config, &self.fs).with_define_record(true);
        let pipeline = run.with_file(abs_path);
        let expansion = pipeline.expand(&source);
        let unit = expansion
            .expanded()
            .map(|expanded| Arc::new(ExpandedUnit::parse(Arc::new(expanded.clone()))));
        self.cached = Some(CachedFile {
            path: abs_path.to_path_buf(),
            generation: self.generation,
            source,
            source_map,
            expansion,
            unit,
            nav_model: None,
            raw_tokens: None,
            class_memo: completion::ClassMemo::default(),
        });
        Ok(())
    }

    fn ensure_nav_model(&mut self, abs_path: &Path) -> Result<(), String> {
        self.ensure_cached(abs_path)?;
        let needs_model = self
            .cached
            .as_ref()
            .is_some_and(|cached| cached.nav_model.is_none() && cached.unit.is_some());
        if !needs_model {
            return Ok(());
        }
        let model = {
            let Some(cached) = self.cached.as_ref() else {
                return Ok(());
            };
            let Some(unit) = cached.unit.as_ref() else {
                return Ok(());
            };
            let run = LintPipeline::new(&self.pipeline_config, &self.fs);
            let pipeline = run.with_file(abs_path);
            Arc::new(pipeline.navigation_model_of(unit))
        };
        if let Some(cached) = self.cached.as_mut() {
            cached.nav_model = Some(model);
        }
        Ok(())
    }

    fn ensure_raw_tokens(&mut self, abs_path: &Path) -> Result<(), String> {
        self.ensure_cached(abs_path)?;
        if let Some(cached) = self.cached.as_mut()
            && cached.raw_tokens.is_none()
        {
            cached.raw_tokens = Some(completion::lex(&cached.source));
        }
        Ok(())
    }

    fn target_to_wire(
        &self,
        target: oxabl_pipeline::Target,
        cached: &CachedFile,
    ) -> Option<WireTarget> {
        let rel_path = to_relative_path(&target.path)?;
        let (start, end) = match target.span {
            Some(span) => {
                if target.path == cached.path {
                    let resolved =
                        position::resolve_offsets(&cached.source_map, span.start, span.end);
                    (
                        Some(WirePosition::from(resolved.start)),
                        Some(WirePosition::from(resolved.end)),
                    )
                } else if let Ok(text) = self.fs.read(&target.path) {
                    let target_map = SourceMap::new(&text);
                    let resolved = position::resolve_offsets(&target_map, span.start, span.end);
                    (
                        Some(WirePosition::from(resolved.start)),
                        Some(WirePosition::from(resolved.end)),
                    )
                } else {
                    (None, None)
                }
            }
            None => (None, None),
        };
        Some(WireTarget {
            path: rel_path,
            start,
            end,
        })
    }
}

fn config_path() -> PathBuf {
    Path::new(VIRTUAL_ROOT).join(CONFIG_RELATIVE)
}

fn anchor_virtual_path(root: &Path, path: &Path) -> PathBuf {
    if path.is_absolute() {
        path.to_path_buf()
    } else {
        root.join(path)
    }
}

fn normalize_project_path(raw: &str) -> Result<PathBuf, String> {
    if raw.is_empty() {
        return Err("path must not be empty".to_string());
    }
    if raw.contains('\0') {
        return Err("path must not contain NUL bytes".to_string());
    }
    let replaced = raw.replace('\\', "/");
    if replaced.starts_with('/') {
        return Err(format!("path `{raw}` must be relative"));
    }
    let mut joined = PathBuf::from(VIRTUAL_ROOT);
    let mut component_count: usize = 0;
    for component in Path::new(&replaced).components() {
        match component {
            Component::Normal(part) => {
                joined.push(part);
                component_count += 1;
            }
            Component::CurDir => {}
            Component::ParentDir => {
                return Err(format!("path `{raw}` must not contain `..`"));
            }
            Component::RootDir | Component::Prefix(_) => {
                return Err(format!("path `{raw}` must be relative"));
            }
        }
    }
    if component_count == 0 {
        return Err("path must not be empty".to_string());
    }
    assert!(joined.starts_with(VIRTUAL_ROOT));
    Ok(joined)
}

fn to_relative_path(path: &Path) -> Option<String> {
    let stripped = path.strip_prefix(VIRTUAL_ROOT).ok()?;
    let mut parts = Vec::new();
    for component in stripped.components() {
        match component {
            Component::Normal(part) => parts.push(part.to_str()?),
            Component::CurDir => {}
            _ => return None,
        }
    }
    if parts.is_empty() {
        return None;
    }
    Some(parts.join("/"))
}

fn is_df_path(path: &Path) -> bool {
    path.extension()
        .and_then(|ext| ext.to_str())
        .is_some_and(|ext| ext.eq_ignore_ascii_case("df"))
}

fn is_include_path(path: &Path) -> bool {
    path.extension()
        .and_then(|ext| ext.to_str())
        .is_some_and(|ext| ext.eq_ignore_ascii_case("i"))
}

fn file_kind(abs_path: &Path) -> FileKind {
    if abs_path == config_path()
        || abs_path
            .extension()
            .and_then(|ext| ext.to_str())
            .is_some_and(|ext| ext.eq_ignore_ascii_case("toml"))
    {
        return FileKind::ConfigToml;
    }
    if is_df_path(abs_path) {
        return FileKind::SchemaDf;
    }
    FileKind::Abl
}

fn config_warning_to_wire(warning: ConfigWarning) -> WireConfigWarning {
    let kind = match &warning {
        ConfigWarning::Config(_) => "config",
        ConfigWarning::Schema(_) => "schema",
        ConfigWarning::SchemaPath(_) => "schema_path",
        ConfigWarning::Lint(_) => "lint",
        ConfigWarning::RunExtension(_) => "run_extension",
        ConfigWarning::RootExtension(_) => "root_extension",
        _ => "config",
    };
    WireConfigWarning {
        kind,
        message: warning.to_string(),
    }
}

fn inlay_hint_to_wire(hint: InlayHint, source_map: &SourceMap) -> WireInlayHint {
    let kind = match hint.kind {
        InlayKind::Lock => "lock",
        InlayKind::Index => "index",
        InlayKind::Scope => "scope",
        InlayKind::Transaction => "transaction",
        InlayKind::Parameter => "parameter",
    };
    WireInlayHint {
        at: WirePosition::from(position::resolve_offset(source_map, hint.at)),
        kind,
        label: hint.label,
        tooltip: hint.tooltip,
        after: hint.after,
    }
}

fn completion_item_kind(kind: completion::ItemKind) -> &'static str {
    match kind {
        completion::ItemKind::Keyword => "keyword",
        completion::ItemKind::Snippet => "snippet",
        completion::ItemKind::Variable => "variable",
        completion::ItemKind::Property => "property",
        completion::ItemKind::Method => "method",
        completion::ItemKind::Function => "function",
        completion::ItemKind::Struct => "struct",
        completion::ItemKind::Field => "field",
        completion::ItemKind::Class => "class",
        completion::ItemKind::Interface => "interface",
        completion::ItemKind::Enum => "enum",
        completion::ItemKind::EnumMember => "enum_member",
        completion::ItemKind::Event => "event",
        completion::ItemKind::Module => "module",
        completion::ItemKind::File => "file",
        completion::ItemKind::Folder => "folder",
        completion::ItemKind::Constant => "constant",
    }
}

fn completion_item_data(
    data: completion::ItemData,
    generation: u64,
    rel_path: &str,
) -> Option<WireResolveData> {
    match data {
        // An edit of the answer, never data to resolve, and a name that the
        // answer spells before it goes out.
        completion::ItemData::None
        | completion::ItemData::Using(_)
        | completion::ItemData::Class(_)
        | completion::ItemData::Spelled { .. } => None,
        completion::ItemData::Doc(doc) => Some(WireResolveData::Doc { doc }),
        completion::ItemData::Reference(key) => Some(WireResolveData::Reference { key }),
        completion::ItemData::Symbol(symbol) => Some(WireResolveData::Symbol {
            generation,
            path: rel_path.to_string(),
            symbol,
        }),
        completion::ItemData::Table(table) => Some(WireResolveData::Table { generation, table }),
        completion::ItemData::Field { table, field } => Some(WireResolveData::Field {
            generation,
            table,
            field,
        }),
        completion::ItemData::Path(data) => {
            let entry = to_relative_path(&data.entry)
                .unwrap_or_else(|| data.entry.to_string_lossy().into_owned());
            Some(WireResolveData::Path {
                path: data.path,
                entry,
            })
        }
        completion::ItemData::Member(data) => Some(WireResolveData::Member {
            generation,
            path: rel_path.to_string(),
            class: data.class,
            member_kind: data.kind.to_string(),
            name: data.name,
        }),
    }
}

fn completion_list_to_wire(
    list: completion::CompletionList,
    source_map: &SourceMap,
    generation: u64,
    rel_path: &str,
) -> WireCompletionList {
    let items = list
        .items
        .into_iter()
        .map(|item| WireCompletionItem {
            label: item.label,
            kind: completion_item_kind(item.kind),
            detail: item.detail,
            sort_text: item.sort_text,
            insert: item.insert,
            snippet: item.snippet,
            resolve_data: completion_item_data(item.data, generation, rel_path),
        })
        .collect();
    WireCompletionList {
        incomplete: list.incomplete,
        word_start: WirePosition::from(position::resolve_offset(source_map, list.word_start)),
        word_end: WirePosition::from(position::resolve_offset(source_map, list.word_end)),
        cursor: WirePosition::from(position::resolve_offset(source_map, list.cursor)),
        items,
    }
}

#[cfg(test)]
mod tests {
    use serde_json::{Value, json};

    use super::*;
    use crate::{
        project_analyze, project_complete, project_definitions, project_format, project_hover,
        project_inlay_hints, project_open, project_remove_file, project_resolve_completion,
        project_update_file,
    };

    const SP2K_DF: &str = include_str!("../../oxabl_schema/fixtures/sp2k.df");

    const STRICT_TOML: &str = r#"[workspace]
name = "sports2000-test"

[workspace.sources]
directories = ["src"]
include_paths = ["src", "inc"]

[workspace.schema]
files = ["schema/sp2k.df"]

[workspace.lint]
enable = ["strict.locks", "strict.transactions", "strict.access"]

[workspace.style]
indent_size = 4
"#;

    const MINI_DF: &str = r#"ADD TABLE "Customer"
  AREA "Schema Area"

ADD FIELD "CustNum" OF "Customer" AS integer
  FORMAT ">>>>9"
  INITIAL "0"
  LABEL "Cust Num"

ADD FIELD "Name" OF "Customer" AS character
  FORMAT "x(30)"

ADD FIELD "Phone" OF "Customer" AS character
  FORMAT "x(20)"

ADD INDEX "CustNum" ON "Customer"
  AREA "Schema Area"
  UNIQUE
  PRIMARY
  INDEX-FIELD "CustNum" ASCENDING
"#;

    fn parse(raw: &str) -> Value {
        serde_json::from_str(raw).expect("wasm export must return valid JSON")
    }

    fn offset_of(haystack: &str, needle: &str) -> u32 {
        let index = haystack
            .find(needle)
            .unwrap_or_else(|| panic!("expected `{needle}` in:\n{haystack}"));
        u32::try_from(index).expect("offset fits in u32")
    }

    fn diagnostic_codes(resp: &Value) -> Vec<String> {
        resp["diagnostics"]
            .as_array()
            .expect("diagnostics array")
            .iter()
            .map(|d| d["code"].as_str().unwrap().to_string())
            .collect()
    }

    #[test]
    fn project_open_loads_toml_and_schema_from_memory() {
        let req = json!({
            "files": {
                "src/main.p": "MESSAGE 'hi'.\n",
            },
            "config": STRICT_TOML,
            "schemas": {
                "schema/sp2k.df": MINI_DF,
            },
        });
        let resp = parse(&project_open(&req.to_string()));
        assert_eq!(resp["ok"], true, "got {resp}");
        assert_eq!(resp["error"], Value::Null);
        assert_eq!(resp["generation"], 1);
        assert_eq!(resp["schema_loaded"], true);
        assert!(resp["table_count"].as_u64().unwrap() > 0);
        assert_eq!(resp["warnings"].as_array().map(Vec::len), Some(0));
    }

    #[test]
    fn project_analyze_expands_includes_and_fires_strict_rules() {
        let main_p = concat!(
            "{defs.i}\n",
            "DEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\n",
            "FIND FIRST Customer WHERE Customer.CustNum = iShared NO-ERROR.\n",
            "IF AVAILABLE Customer THEN\n",
            "    MESSAGE Customer.Bogus.\n",
        );
        let req = json!({
            "files": {
                "inc/defs.i": "DEFINE VARIABLE iShared AS INTEGER NO-UNDO.\n",
                "src/main.p": main_p,
            },
            "config": STRICT_TOML,
            "schemas": {
                "schema/sp2k.df": MINI_DF,
            },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        let resp = parse(&project_analyze("src/main.p"));
        assert_eq!(resp["error"], Value::Null, "got {resp}");
        let codes = diagnostic_codes(&resp);
        assert!(codes.iter().any(|c| c == "LK001"), "codes: {codes:?}");
        assert!(codes.iter().any(|c| c == "LINT0003"), "codes: {codes:?}");
        assert!(codes.iter().any(|c| c == "LINT0002"), "codes: {codes:?}");
        assert!(!codes.iter().any(|c| c == "PREPROC007"), "codes: {codes:?}");
        assert!(!codes.iter().any(|c| c == "LINT0001"), "codes: {codes:?}");
    }

    #[test]
    fn project_update_file_updates_abl_config_and_schema_independently() {
        let main_p = concat!(
            "{defs.i}\n",
            "DEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\n",
            "FIND FIRST Customer WHERE Customer.CustNum = iShared NO-ERROR.\n",
            "IF AVAILABLE Customer THEN\n",
            "    MESSAGE Customer.RegionCode.\n",
        );
        let req = json!({
            "files": {
                "inc/defs.i": "DEFINE VARIABLE iShared AS INTEGER NO-UNDO.\n",
                "src/main.p": main_p,
            },
            "config": STRICT_TOML,
            "schemas": {
                "schema/sp2k.df": MINI_DF,
            },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        // 1. Editing `.p` fixes LINT0002 immediately.
        let fixed_p = concat!(
            "{defs.i}\n",
            "FIND FIRST Customer WHERE Customer.CustNum = iShared NO-ERROR.\n",
            "IF AVAILABLE Customer THEN\n",
            "    MESSAGE Customer.RegionCode.\n",
        );
        let status = parse(&project_update_file("src/main.p", fixed_p));
        assert_eq!(status["ok"], true);
        let codes = diagnostic_codes(&parse(&project_analyze("src/main.p")));
        assert!(!codes.iter().any(|c| c == "LINT0002"), "codes: {codes:?}");
        assert!(codes.iter().any(|c| c == "LK001"), "codes: {codes:?}");
        assert!(codes.iter().any(|c| c == "LINT0003"), "codes: {codes:?}");

        // 2. Editing `inc/defs.i` invalidates `.p` cache and surfaces LINT0001.
        assert_eq!(
            parse(&project_update_file("inc/defs.i", "/* empty */\n"))["ok"],
            true
        );
        let codes = diagnostic_codes(&parse(&project_analyze("src/main.p")));
        assert!(codes.iter().any(|c| c == "LINT0001"), "codes: {codes:?}");
        assert_eq!(
            parse(&project_update_file(
                "inc/defs.i",
                "DEFINE VARIABLE iShared AS INTEGER NO-UNDO.\n"
            ))["ok"],
            true
        );

        // 3. Editing `oxabl.toml` to disable strict.locks drops LK001.
        let relaxed_toml = STRICT_TOML.replace("\"strict.locks\", ", "");
        assert_eq!(
            parse(&project_update_file("oxabl.toml", &relaxed_toml))["ok"],
            true
        );
        let codes = diagnostic_codes(&parse(&project_analyze("src/main.p")));
        assert!(!codes.iter().any(|c| c == "LK001"), "codes: {codes:?}");
        assert!(codes.iter().any(|c| c == "LINT0003"), "codes: {codes:?}");

        // 4. Editing `schema/sp2k.df` to add RegionCode clears LINT0003.
        let extended_df = format!(
            "{MINI_DF}\nADD FIELD \"RegionCode\" OF \"Customer\" AS character\n  FORMAT \"x(8)\"\n"
        );
        assert_eq!(
            parse(&project_update_file("schema/sp2k.df", &extended_df))["ok"],
            true
        );
        let codes = diagnostic_codes(&parse(&project_analyze("src/main.p")));
        assert!(!codes.iter().any(|c| c == "LINT0003"), "codes: {codes:?}");

        // 5. Removing a file deletes it from the virtual filesystem.
        assert_eq!(parse(&project_remove_file("inc/defs.i"))["ok"], true);
        let after_remove = parse(&project_analyze("inc/defs.i"));
        assert!(after_remove["error"].is_string(), "got {after_remove}");
    }

    #[test]
    fn project_inlay_hints_returns_all_four_database_kinds_and_respects_flags() {
        let main_p = concat!(
            "PROCEDURE demo:\n",
            "    FIND FIRST Customer WHERE Customer.CustNum = 1 NO-ERROR.\n",
            "    FOR EACH Customer WHERE Customer.Phone BEGINS \"555\" NO-LOCK:\n",
            "    END.\n",
            "    MESSAGE Customer.Name.\n",
            "    FOR EACH Customer WHERE Customer.CustNum = 1 EXCLUSIVE-LOCK:\n",
            "        Customer.Name = \"Updated\".\n",
            "    END.\n",
            "END PROCEDURE.\n",
        );
        let req = json!({
            "files": { "src/main.p": main_p },
            "config": STRICT_TOML,
            "schemas": { "schema/sp2k.df": MINI_DF },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        let all = parse(&project_inlay_hints("src/main.p", "{}"));
        let hints = all["hints"].as_array().expect("hints array");
        let has_kind = |kind: &str| hints.iter().any(|h| h["kind"] == kind);
        assert!(has_kind("lock"), "hints: {hints:?}");
        assert!(has_kind("index"), "hints: {hints:?}");
        assert!(has_kind("scope"), "hints: {hints:?}");
        assert!(has_kind("transaction"), "hints: {hints:?}");
        assert!(
            hints.iter().any(|h| h["label"]
                .as_str()
                .is_some_and(|l| l.contains("SHARE-LOCK"))),
            "expected SHARE-LOCK hint, got {hints:?}"
        );
        assert!(
            hints.iter().any(|h| h["label"]
                .as_str()
                .is_some_and(|l| l.contains("WHOLE-INDEX"))),
            "expected WHOLE-INDEX hint, got {hints:?}"
        );

        let index_only = parse(&project_inlay_hints(
            "src/main.p",
            r#"{"locks":false,"index":true,"scope":false,"transactions":false}"#,
        ));
        let filtered = index_only["hints"].as_array().expect("hints array");
        assert!(!filtered.is_empty(), "expected index hints");
        assert!(
            filtered.iter().all(|h| h["kind"] == "index"),
            "expected only index hints, got {filtered:?}"
        );
    }

    #[test]
    fn project_hover_returns_markdown_for_table_field_variable_and_keyword() {
        let main_p = concat!(
            "DEFINE VARIABLE iTarget AS INTEGER NO-UNDO.\n",
            "FOR EACH Customer WHERE Customer.CustNum = iTarget NO-LOCK:\n",
            "    MESSAGE Customer.Name.\n",
            "END.\n",
        );
        let req = json!({
            "files": { "src/main.p": main_p },
            "config": STRICT_TOML,
            "schemas": { "schema/sp2k.df": MINI_DF },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        let table_hover = parse(&project_hover("src/main.p", offset_of(main_p, "Customer ")));
        assert!(
            table_hover["contents"]
                .as_str()
                .is_some_and(|s| s.contains("Customer")),
            "table hover: {table_hover}"
        );
        assert!(table_hover["start"]["byte"].is_number());
        assert!(table_hover["end"]["byte"].is_number());

        let field_hover = parse(&project_hover("src/main.p", offset_of(main_p, "CustNum")));
        assert!(
            field_hover["contents"]
                .as_str()
                .is_some_and(|s| s.contains("CustNum")),
            "field hover: {field_hover}"
        );

        let var_hover = parse(&project_hover(
            "src/main.p",
            offset_of(main_p, "iTarget NO"),
        ));
        assert!(
            var_hover["contents"]
                .as_str()
                .is_some_and(|s| s.contains("iTarget")),
            "variable hover: {var_hover}"
        );

        let kw_hover = parse(&project_hover("src/main.p", offset_of(main_p, "FOR EACH")));
        assert!(
            kw_hover["contents"].as_str().is_some_and(|s| !s.is_empty()),
            "keyword hover: {kw_hover}"
        );
    }

    #[test]
    fn project_definitions_resolves_local_include_and_schema_df() {
        let defs_i = concat!(
            "/* comment line 1 */\n",
            "/* comment line 2 */\n",
            "DEFINE VARIABLE iFromInc AS INTEGER NO-UNDO.\n",
        );
        let main_p = concat!(
            "{defs.i}\n",
            "FIND FIRST Customer WHERE Customer.CustNum = iFromInc NO-LOCK NO-ERROR.\n",
        );
        let req = json!({
            "files": {
                "inc/defs.i": defs_i,
                "src/main.p": main_p,
            },
            "config": STRICT_TOML,
            "schemas": {
                "schema/sp2k.df": MINI_DF,
            },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        // (a) Variable declared on line 3 of `inc/defs.i` (main.p only has 2 lines,
        // so resolving against caller's SourceMap would produce the wrong line!).
        let var_defs = parse(&project_definitions(
            "src/main.p",
            offset_of(main_p, "iFromInc"),
        ));
        let var_targets = var_defs["targets"].as_array().expect("targets array");
        assert!(
            var_targets
                .iter()
                .any(|t| t["path"] == "inc/defs.i" && t["start"]["line"] == 3),
            "expected inc/defs.i line 3, got {var_defs}"
        );

        // (b) `{defs.i}` include reference itself.
        let inc_defs = parse(&project_definitions(
            "src/main.p",
            offset_of(main_p, "defs.i"),
        ));
        let inc_targets = inc_defs["targets"].as_array().expect("targets array");
        assert!(
            inc_targets.iter().any(|t| t["path"] == "inc/defs.i"),
            "expected inc/defs.i target, got {inc_defs}"
        );

        // (c) `Customer.CustNum` resolves to line 4 of `schema/sp2k.df`.
        let field_defs = parse(&project_definitions(
            "src/main.p",
            offset_of(main_p, "CustNum"),
        ));
        let field_targets = field_defs["targets"].as_array().expect("targets array");
        assert!(
            field_targets
                .iter()
                .any(|t| t["path"] == "schema/sp2k.df" && t["start"]["line"] == 4),
            "expected schema/sp2k.df line 4, got {field_defs}"
        );
    }

    #[test]
    fn project_complete_and_resolve_returns_fields_and_documentation() {
        let main_p = "FIND FIRST Customer WHERE Customer. = 1 NO-LOCK NO-ERROR.\n";
        let req = json!({
            "files": { "src/main.p": main_p },
            "config": STRICT_TOML,
            "schemas": { "schema/sp2k.df": MINI_DF },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        let dot_after = offset_of(main_p, "Customer.") + u32::try_from("Customer.".len()).unwrap();
        let list = parse(&project_complete(
            "src/main.p",
            dot_after,
            Some(".".to_string()),
        ));
        let items = list["items"].as_array().expect("completion items");
        let cust_num = items
            .iter()
            .find(|item| item["label"] == "CustNum" && item["kind"] == "field")
            .unwrap_or_else(|| panic!("expected CustNum field completion, got {list}"));
        assert!(
            items
                .iter()
                .any(|item| item["label"] == "Name" && item["kind"] == "field"),
            "expected Name field completion, got {list}"
        );

        let resolve_data = &cust_num["resolve_data"];
        assert_eq!(resolve_data["kind"], "field");
        let resolved = parse(&project_resolve_completion(&resolve_data.to_string()));
        assert!(
            resolved["documentation"]
                .as_str()
                .is_some_and(|doc| doc.contains("CustNum")),
            "expected schema field documentation, got {resolved}"
        );
    }

    #[test]
    fn project_format_respects_oxabl_toml_style_and_bails_on_parse_error() {
        let toml_two = STRICT_TOML.replace("indent_size = 4", "indent_size = 2");
        let valid_p = "IF TRUE THEN\nMESSAGE \"x\".\n";
        let broken_p = "IF THEN.\n";
        let req = json!({
            "files": {
                "src/valid.p": valid_p,
                "src/broken.p": broken_p,
            },
            "config": toml_two,
            "schemas": { "schema/sp2k.df": MINI_DF },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        let formatted = parse(&project_format("src/valid.p"));
        assert_eq!(formatted["error"], Value::Null);
        assert_eq!(formatted["changed"], true);
        assert_eq!(formatted["source"], "IF TRUE THEN\n  MESSAGE \"x\".\n");

        let bailed = parse(&project_format("src/broken.p"));
        assert_eq!(bailed["changed"], false);
        assert!(bailed["error"].is_string(), "got {bailed}");
        assert_eq!(bailed["source"], broken_p);
    }

    #[test]
    fn project_multibyte_utf8_byte_offsets_match_shared_position_helper() {
        let main_p =
            "/* caf\u{e9} \u{1f600} */ FIND FIRST Customer NO-ERROR.\nMESSAGE Customer.Bogus.\n";
        let req = json!({
            "files": { "src/main.p": main_p },
            "config": STRICT_TOML,
            "schemas": { "schema/sp2k.df": MINI_DF },
        });
        assert_eq!(parse(&project_open(&req.to_string()))["ok"], true);

        let map = SourceMap::new(main_p);
        let cust_offset = offset_of(main_p, "Customer NO-ERROR");
        let expected_cust = position::resolve_offset(&map, cust_offset);
        assert_ne!(
            expected_cust.column,
            main_p[..cust_offset as usize].chars().count() + 1,
            "multibyte prefix must separate byte column from char column"
        );

        let analyze = parse(&project_analyze("src/main.p"));
        let lk = analyze["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .find(|d| d["code"] == "LK001")
            .unwrap_or_else(|| panic!("expected LK001, got {analyze}"));
        let lk_byte = u32::try_from(lk["start"]["byte"].as_u64().unwrap()).unwrap();
        let expected_lk = position::resolve_offset(&map, lk_byte);
        assert_eq!(lk["start"]["line"], expected_lk.line);
        assert_eq!(lk["start"]["column"], expected_lk.column);

        let hover = parse(&project_hover("src/main.p", cust_offset));
        assert_eq!(hover["start"]["byte"], expected_cust.byte);
        assert_eq!(hover["start"]["line"], expected_cust.line);
        assert_eq!(hover["start"]["column"], expected_cust.column);

        let hints = parse(&project_inlay_hints("src/main.p", "{}"));
        let lock_hint = hints["hints"]
            .as_array()
            .unwrap()
            .iter()
            .find(|h| h["kind"] == "lock")
            .unwrap_or_else(|| panic!("expected lock hint, got {hints}"));
        let hint_byte = u32::try_from(lock_hint["at"]["byte"].as_u64().unwrap()).unwrap();
        let expected_hint = position::resolve_offset(&map, hint_byte);
        assert_eq!(lock_hint["at"]["line"], expected_hint.line);
        assert_eq!(lock_hint["at"]["column"], expected_hint.column);
    }

    #[test]
    fn project_rejects_path_traversal_and_enforces_size_caps() {
        let traversal = json!({
            "files": { "../escape.p": "MESSAGE 'no'.\n" },
        });
        let resp = parse(&project_open(&traversal.to_string()));
        assert_eq!(resp["ok"], false);
        assert!(resp["error"].is_string(), "got {resp}");

        let mut too_many = serde_json::Map::new();
        for idx in 0..=MAX_PROJECT_FILES {
            too_many.insert(format!("src/f{idx}.p"), Value::String("/* ok */\n".into()));
        }
        let resp = parse(&project_open(&json!({ "files": too_many }).to_string()));
        assert_eq!(resp["ok"], false);
        assert!(resp["error"].is_string(), "got {resp}");

        let oversized = "x".repeat(MAX_FILE_BYTES + 1);
        let resp = parse(&project_open(
            &json!({ "files": { "src/big.p": oversized } }).to_string(),
        ));
        assert_eq!(resp["ok"], false);
        assert!(resp["error"].is_string(), "got {resp}");
    }

    #[test]
    fn project_malformed_oxabl_toml_degrades_gracefully() {
        let req = json!({
            "files": { "src/main.p": "MESSAGE 'hi'.\n" },
            "config": "[workspace\nbroken = true\n",
            "schemas": { "schema/sp2k.df": MINI_DF },
        });
        let resp = parse(&project_open(&req.to_string()));
        assert_eq!(resp["ok"], true, "got {resp}");
        assert_eq!(resp["schema_loaded"], false);
        assert!(
            resp["warnings"]
                .as_array()
                .unwrap()
                .iter()
                .any(|w| w["kind"] == "config"),
            "expected config warning, got {resp}"
        );

        let toml_diag = parse(&project_analyze("oxabl.toml"));
        assert_eq!(toml_diag["error"], Value::Null);
        assert!(
            toml_diag["config_warnings"]
                .as_array()
                .unwrap()
                .iter()
                .any(|w| w["kind"] == "config"),
            "expected config warning on oxabl.toml, got {toml_diag}"
        );

        let abl_diag = parse(&project_analyze("src/main.p"));
        assert_eq!(abl_diag["error"], Value::Null);
    }

    const EXAMPLE_INC_TOTALS: &str = concat!(
        "DEFINE TEMP-TABLE ttOrderSummary NO-UNDO\n",
        "    FIELD Ordernum AS INTEGER\n",
        "    FIELD NetTotal AS DECIMAL\n",
        "    INDEX idxOrder IS PRIMARY UNIQUE Ordernum.\n",
    );

    const EXAMPLE_ORDER_FULFILLMENT: &str = concat!(
        "BLOCK-LEVEL ON ERROR UNDO, THROW.\n",
        "{order-totals.i}\n",
        "PROCEDURE buildOrderSummaries:\n",
        "    FOR EACH Order WHERE Order.OrderStatus = \"Ordered\" NO-LOCK,\n",
        "        EACH OrderLine WHERE OrderLine.Ordernum = Order.Ordernum NO-LOCK:\n",
        "        FIND FIRST Item WHERE Item.Itemnum = OrderLine.Itemnum NO-LOCK NO-ERROR.\n",
        "        IF AVAILABLE Item THEN DO:\n",
        "            CREATE ttOrderSummary.\n",
        "            ASSIGN ttOrderSummary.Ordernum = Order.Ordernum\n",
        "                   ttOrderSummary.NetTotal = Item.Price.\n",
        "        END.\n",
        "    END.\n",
        "END PROCEDURE.\n",
        "PROCEDURE flagPhoneRegionCustomers:\n",
        "    DEFINE INPUT PARAMETER pcAreaCode AS CHARACTER NO-UNDO.\n",
        "    FOR EACH Customer WHERE Customer.Phone BEGINS pcAreaCode NO-LOCK:\n",
        "        MESSAGE Customer.RegionCode.\n",
        "        FIND FIRST Order WHERE Order.CustNum = Customer.CustNum NO-ERROR.\n",
        "    END.\n",
        "END PROCEDURE.\n",
        "PROCEDURE repriceOpenOrder:\n",
        "    DEFINE INPUT PARAMETER piOrderNum AS INTEGER NO-UNDO.\n",
        "    DEFINE VARIABLE iAdjustedLines AS INTEGER.\n",
        "    DEFINE VARIABLE dLegacyTaxRate AS DECIMAL NO-UNDO.\n",
        "    FOR EACH OrderLine WHERE OrderLine.Ordernum = piOrderNum EXCLUSIVE-LOCK:\n",
        "        ASSIGN OrderLine.ExtendedPrice = OrderLine.Price * OrderLine.Qty\n",
        "               iAdjustedLines = iAdjustedLines + 1.\n",
        "    END.\n",
        "    MESSAGE iAdjustedLines.\n",
        "END PROCEDURE.\n",
        "PROCEDURE auditCustomerOrders:\n",
        "    DEFINE INPUT PARAMETER pcCountry AS CHARACTER NO-UNDO.\n",
        "    FOR EACH Customer WHERE Customer.Country = pcCountry NO-LOCK:\n",
        "    END.\n",
        "    MESSAGE Customer.Name.\n",
        "END PROCEDURE.\n",
    );

    const EXAMPLE_CREDIT_CHECK: &str = concat!(
        "DEFINE VARIABLE dUnusedLimit AS DECIMAL NO-UNDO.\n",
        "IF TRUE\n",
        "    MESSAGE \"missing then\".\n",
    );

    #[test]
    fn two_listed_databases_load_as_one_with_no_layout_warning() {
        let dump = "ADD TABLE \"t\"\n\nADD FIELD \"id\" OF \"t\" AS integer\n  ORDER 10\n";
        let request = json!({
            "files": { "a.p": "MESSAGE \"a\".\n" },
            "config": "[workspace]\nname = \"p\"\n\n\
                       [workspace.schema]\nfiles = [\"ledger.df\", \"stock.df\"]\n\n\
                       [workspace.preprocessor]\ndatabases = [\"ledger\", \"stock\"]\n",
            "schemas": { "ledger.df": dump, "stock.df": dump },
        });
        let status = parse(&project_open(&request.to_string()));
        assert_eq!(status["ok"], true, "got {status}");
        assert_eq!(status["table_count"], 1, "got {status}");
        let warnings = status.to_string();
        assert!(warnings.contains("SCHEMA0010"), "got {status}");
        assert!(!warnings.contains("SCHEMA004"), "got {status}");
    }

    #[test]
    fn project_example_shape_emits_demo_diagnostics_and_inlay_hints() {
        let req = json!({
            "files": {
                "inc/order-totals.i": EXAMPLE_INC_TOTALS,
                "src/order-fulfillment.p": EXAMPLE_ORDER_FULFILLMENT,
                "src/credit-check.p": EXAMPLE_CREDIT_CHECK,
            },
            "config": STRICT_TOML,
            "schemas": {
                "schema/sp2k.df": SP2K_DF,
            },
        });
        let status = parse(&project_open(&req.to_string()));
        assert_eq!(status["ok"], true, "got {status}");
        assert_eq!(status["schema_loaded"], true);
        assert_eq!(status["table_count"], 25);

        let main_diag = parse(&project_analyze("src/order-fulfillment.p"));
        let codes = diagnostic_codes(&main_diag);
        for expected in [
            "DB001", "LINT0003", "LK001", "TX006", "LINT0002", "TX001", "TX005",
        ] {
            assert!(
                codes.iter().any(|c| c == expected),
                "expected {expected} in {codes:?}"
            );
        }
        assert!(!codes.iter().any(|c| c == "PARSE001"), "codes: {codes:?}");
        assert!(!codes.iter().any(|c| c == "PREPROC007"), "codes: {codes:?}");

        let hints_resp = parse(&project_inlay_hints("src/order-fulfillment.p", "{}"));
        let hints = hints_resp["hints"].as_array().expect("hints array");
        for expected_label in [
            "SHARE-LOCK",
            "WHOLE-INDEX",
            "Customer scope starts",
            "Customer scope ends",
            "transaction starts",
            "transaction ends",
        ] {
            assert!(
                hints.iter().any(|h| {
                    h["label"]
                        .as_str()
                        .is_some_and(|label| label.contains(expected_label))
                }),
                "expected inlay hint `{expected_label}`, got {hints:?}"
            );
        }

        // Sibling file with deliberate syntax error emits PARSE001 + recovered LINT0002.
        let credit_diag = parse(&project_analyze("src/credit-check.p"));
        let credit_codes = diagnostic_codes(&credit_diag);
        assert!(
            credit_codes.iter().any(|c| c == "PARSE001"),
            "credit codes: {credit_codes:?}"
        );
        assert!(
            credit_codes.iter().any(|c| c == "LINT0002"),
            "credit codes: {credit_codes:?}"
        );
    }
}
