//! The OpenEdge tools that a session can open.

use std::collections::BTreeMap;

use oxabl_workspace::RunMode;

use super::{BuildWorkspace, Launch, Request};
use crate::error::BuildError;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tool {
    Dictionary,
    Editor,
    Proenv,
}

impl Tool {
    pub const ALL: [Tool; 3] = [Tool::Dictionary, Tool::Editor, Tool::Proenv];

    pub fn name(self) -> &'static str {
        match self {
            Tool::Dictionary => "dictionary",
            Tool::Editor => "editor",
            Tool::Proenv => "proenv",
        }
    }

    pub fn parse(name: &str) -> Option<Tool> {
        Tool::ALL.into_iter().find(|tool| tool.name() == name)
    }
}

/// The procedure that starts the tool, and the kind of session it needs.
pub fn program(tool: Tool) -> Result<(&'static str, RunMode), BuildError> {
    match tool {
        Tool::Dictionary => Ok(("_dict.p", RunMode::Character)),
        Tool::Editor => Ok(("_edit.p", RunMode::Character)),
        Tool::Proenv => Err(BuildError::Usage("ProEnv is not a procedure".to_string())),
    }
}

/// The launch of a tool that is no procedure (ProEnv: the shell script or
/// batch file of the installation), or `None` for a tool that a session
/// starts with `-p`.
pub fn standalone(
    tool: Tool,
    request: &Request<'_>,
    workspace: &BuildWorkspace,
    env: &BTreeMap<String, String>,
) -> Result<Option<Launch>, BuildError> {
    if tool != Tool::Proenv {
        return Ok(None);
    }
    let dlc = request.environment.dlc.as_ref().ok_or_else(|| {
        BuildError::Infrastructure(
            "OpenEdge was not found: ProEnv comes with the installation and DLC is not set. Set DLC to the installation directory.".to_string(),
        )
    })?;
    let mut command = vec![dlc.join("bin/proenv").to_string_lossy().into_owned()];
    let mut env = env.clone();
    env.insert("DLC".to_string(), dlc.to_string_lossy().into_owned());
    super::install::check(
        &mut command,
        &env,
        request.environment,
        &workspace.settings.root,
    )?;
    Ok(Some(Launch {
        command,
        env,
        cwd: workspace.settings.root.clone(),
        mode: RunMode::Character,
        program: None,
        tool: Some(Tool::Proenv),
        propath: Vec::new(),
        program_at: Vec::new(),
        parameter_files: Vec::new(),
        warnings: Vec::new(),
    }))
}
