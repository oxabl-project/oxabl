//! The `[run]` table of `oxabl.toml`: what differs between starting a worker
//! and starting a session for a person. Everything else (the command, its
//! environment, the databases that its `.pf` connects) comes from
//! `[build.workers]`.

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// The `[run]` table.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct RunConfig {
    /// The kind of session: `batch` (default, `-b`), `character` or `gui`
    /// (the graphical client, `prowin.exe`, on Windows only).
    pub mode: RunMode,

    /// The procedure that `oxabl run` starts when no program is named, as a
    /// path below the workspace root or a name on the PROPATH.
    pub startup: Option<String>,

    /// Startup parameters added after the command, for example `["-param",
    /// "demo"]`.
    pub parameters: Vec<String>,

    /// The whole command, for a session that cannot come from
    /// `[build.workers].command` (a container exec that needs a terminal, for
    /// one). Placeholders: `{root}` (the workspace root as the session sees
    /// it), `{propath}` (the runtime PROPATH) and `{program}` (the startup
    /// procedure). `mode` and `parameters` are then the command's business.
    /// Empty means derive it from `[build.workers].command`.
    pub command: Vec<String>,
}

/// The kind of OpenEdge session that a run starts.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum RunMode {
    /// A batch session (`-b`): no terminal screen, output on standard output.
    #[default]
    Batch,
    /// The character client, which needs a terminal.
    Character,
    /// The graphical client (`prowin.exe`), which has a window of its own.
    /// Windows only.
    Gui,
}

impl RunMode {
    pub fn name(self) -> &'static str {
        match self {
            RunMode::Batch => "batch",
            RunMode::Character => "character",
            RunMode::Gui => "gui",
        }
    }
}
