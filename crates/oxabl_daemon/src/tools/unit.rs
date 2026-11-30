//! What a tool call reads: the session's database, its schema and its open
//! buffers, after the tools made sure the configuration and the index follow the
//! disk.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use crate::db::{AnalysisDatabase, Buffer, SchemaHandle};
use crate::session::{ConfigStamps, SessionHost, ToolConfigState, canonical_path};

/// How often a call reads again after an edit cancelled its analysis.
const ATTEMPTS: usize = 3;

/// One snapshot of the session for one tool call.
pub(super) struct Unit<'h> {
    pub host: &'h SessionHost,
    /// The workspace root of the connection.
    pub root: PathBuf,
    pub snapshot: AnalysisDatabase,
    pub schema: SchemaHandle,
    /// The open buffers of the editors, by path.
    pub overlay: HashMap<PathBuf, Arc<str>>,
    /// What the resolution of the configuration said, in words.
    pub warnings: Arc<Vec<String>>,
}

impl<'h> Unit<'h> {
    /// Make the session ready for a tool and take a snapshot.
    ///
    /// A configuration is resolved and installed only when no client installed
    /// one, or when the files of one that the tools installed changed. The index
    /// bumps each file that changed on disk since it was read, so an edit that no
    /// editor announced is still seen.
    pub(super) fn open(host: &'h SessionHost, root: &Path) -> Result<Self, String> {
        let state = host.with(|sessions| sessions.for_root(root).tool_config_state(root));
        if let ToolConfigState::Needed { generation } = state {
            // Outside the lock: it reads `oxabl.toml` and the schema files.
            let (config, warnings, inputs) = oxabl_pipeline::PipelineConfig::resolve_with_inputs(
                root,
                &oxabl_pipeline::ConfigOverrides::default(),
            );
            let warnings = warnings.iter().map(ToString::to_string).collect();
            let stamps = Arc::new(ConfigStamps::capture(inputs));
            host.with(|sessions| {
                sessions
                    .for_root(root)
                    .install_tool_config(generation, config, stamps, warnings);
            });
        }
        let (snapshot, schema, overlay, warnings) = host.with(|sessions| {
            let session = sessions.for_root(root);
            session.refresh_disk_inputs();
            let warnings = match session.tool_config_state(root) {
                ToolConfigState::Installed { warnings } => warnings,
                ToolConfigState::Needed { .. } => Arc::default(),
            };
            (
                session.database().clone(),
                session.schema_handle(),
                session.buffer_overlay(),
                warnings,
            )
        });
        Ok(Unit {
            host,
            root: root.to_path_buf(),
            snapshot,
            schema,
            overlay,
            warnings,
        })
    }

    /// Run `read` on this snapshot, and on a new one each time an edit cancels the
    /// analysis (`None`), up to [`ATTEMPTS`] times.
    pub(super) fn settle<T>(
        &self,
        mut read: impl FnMut(&Unit<'_>) -> Option<Result<T, String>>,
    ) -> Result<T, String> {
        if let Some(answer) = read(self) {
            return answer;
        }
        for _ in 1..ATTEMPTS {
            let fresh = Unit::open(self.host, &self.root)?;
            if let Some(answer) = read(&fresh) {
                return answer;
            }
        }
        Err(format!(
            "an edit replaced the analysis {ATTEMPTS} times in a row; ask again"
        ))
    }

    /// The file `path` names: absolute, or relative to the workspace root.
    pub(super) fn file(&self, path: &str) -> Result<PathBuf, String> {
        if path.is_empty() {
            return Err("the path is empty".to_string());
        }
        let given = Path::new(path);
        let joined = if given.is_absolute() {
            given.to_path_buf()
        } else {
            self.root.join(given)
        };
        let file = canonical_path(&joined);
        if self.overlay.contains_key(&file) || file.is_file() {
            Ok(file)
        } else {
            Err(format!(
                "{path} is not a file (looked for {})",
                file.display()
            ))
        }
    }

    /// The text of `file` as the analysis reads it: the open buffer, else the disk.
    pub(super) fn read(&self, file: &Path) -> Result<Arc<str>, String> {
        if let Some(text) = self.overlay.get(file) {
            return Ok(Arc::clone(text));
        }
        self.snapshot
            .config()
            .fs
            .read(file)
            .map_err(|error| format!("cannot read {}: {error}", self.display(file)))
    }

    /// `file` as the answers name it: relative to the workspace root when it is
    /// below it.
    pub(super) fn display(&self, file: &Path) -> String {
        file.strip_prefix(&self.root)
            .unwrap_or(file)
            .display()
            .to_string()
    }

    /// The open buffer of `file`, when an editor holds it.
    pub(super) fn buffer(&self, file: &Path) -> Option<Buffer> {
        self.host
            .with(|sessions| sessions.get(&self.root)?.buffer_for_path(file))
    }
}
