//! The arguments of the requests the adapter serves. A client adds fields of its own (`name`,
//! `type`, `__sessionId`), so unknown fields are not an error.

use std::collections::BTreeMap;

use serde::Deserialize;
use serde_json::Value;

/// `launch`: start an AVM that the adapter owns.
///
/// `command` is the AVM command as a plain list, as `[build.workers].command` of `oxabl.toml` is.
/// The placeholders `{wrapper}` (the wrapper program, as the AVM sees it), `{root}` and
/// `{propath}` are replaced in each argument, and the adapter adds `-debugReady <port>` and
/// `-param <target>` at the end.
#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct LaunchArguments {
    pub command: Vec<String>,
    /// The file to run, as the AVM sees it. Exactly one of `program` and `class`.
    pub program: Option<String>,
    /// The type name of a class to start with `NEW`.
    pub class: Option<String>,
    /// A `PUBLIC` method with no parameters of the `.cls` file that `program` names: a static
    /// method is run by its class, any other on a new object.
    pub method: Option<String>,
    /// The wrapper's target of `method`, which the adapter sets after its check.
    #[serde(skip)]
    pub(crate) method_target: Option<String>,
    /// The directory the AVM process starts in, on this machine. Default: the adapter's own.
    pub cwd: Option<String>,
    /// The work directory as the AVM sees it, for `{root}`. Default: `cwd`.
    pub root: Option<String>,
    /// Entries of the PROPATH, as the AVM names them. With `pasoe`, they go in front of the
    /// PROPATH of the agent.
    pub propath: Vec<String>,
    pub env: BTreeMap<String, String>,
    /// Run with the PROPATH, the startup parameters and the database connections of the agent of
    /// a PASOE instance, read from its `openedge.properties`.
    pub pasoe: Option<PasoeArguments>,
    /// Where the adapter writes the wrapper program, on this machine. Default: a new directory
    /// in the temporary directory.
    pub wrapper_path: Option<String>,
    /// The path of the wrapper as the AVM sees it. Default: `wrapperPath`.
    pub wrapper_avm_path: Option<String>,
    /// The host of the AVM's debug port. Default: this machine.
    pub host: Option<String>,
    /// The debug port. Default: a free port of this machine.
    pub port: Option<u16>,
    /// The code page of the AVM's stream: `utf-8` (default) or `latin1`.
    pub encoding: Option<String>,
    pub stop_on_entry: bool,
    /// How long to wait for the first stop, in seconds. Default 60.
    pub start_timeout_seconds: Option<u32>,
    /// The command that kills the AVM when the debug protocol cannot stop it (a program in a long
    /// statement). `{pid}` is the process id of the AVM as the AVM sees it. Default: for a
    /// command that starts with `docker exec`, `docker exec <container> kill -KILL {pid}`; for
    /// any other command, none.
    pub terminate_command: Option<Vec<String>>,
    /// The roots of the files on this machine and on the AVM (`pathMappings`, or one pair as
    /// `localRoot` and `remoteRoot`). With none, every path is its own map: the editor names the
    /// files as the AVM sees them, whatever `cwd` and `root` are.
    pub path_mappings: Vec<PathMapping>,
    pub local_root: Option<String>,
    pub remote_root: Option<String>,
}

/// The agent of a PASOE instance whose settings a launch takes (`docs/design/debugger.md`, "PASOE
/// code in a classic session"). A field that is not here is an error: the reader names it.
#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct PasoeArguments {
    /// The instance directory on this machine. The file is `conf/openedge.properties` in it.
    pub instance: String,
    /// The ABL application, a name of `applications` in the section `[AppServer]`.
    pub application: String,
    /// The instance directory as the AVM sees it (`${CATALINA_BASE}`). Default: `instance`.
    pub avm_instance: Option<String>,
    /// Values for the `${NAME}` references of the file that the reader cannot know.
    #[serde(default)]
    pub variables: BTreeMap<String, String>,
    /// The SHA-256 of `openedge.properties` that the person approved. A client that asks before it
    /// launches sets it, and the launch fails when the file has changed since.
    pub expect_sha256: Option<String>,
    /// The `-pf` files of the agent that the person was shown, each with the SHA-256 that this
    /// client read, or `null` for a file that the client could not read. The launch fails when
    /// the files that it reads now are not these, with these hashes and these `null`s.
    pub expect_parameter_files: Option<BTreeMap<String, Option<String>>>,
}

/// One pair of the path map: a directory of the editor and the same directory as the AVM sees it.
#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PathMapping {
    pub local_root: String,
    pub remote_root: String,
}

impl LaunchArguments {
    /// The pairs of the path map: `pathMappings` and the single pair. `cwd` and `root` make no
    /// pair: a launch that names files as the AVM sees them keeps working with any `cwd`.
    ///
    /// # Errors
    ///
    /// The text that says that only one of `localRoot` and `remoteRoot` is set.
    pub fn path_pairs(&self) -> Result<Vec<(String, String)>, String> {
        explicit_pairs(&self.path_mappings, &self.local_root, &self.remote_root)
    }
}

fn explicit_pairs(
    mappings: &[PathMapping],
    local_root: &Option<String>,
    remote_root: &Option<String>,
) -> Result<Vec<(String, String)>, String> {
    let mut pairs: Vec<(String, String)> = mappings
        .iter()
        .map(|pair| (pair.local_root.clone(), pair.remote_root.clone()))
        .collect();
    match (local_root, remote_root) {
        (Some(local), Some(remote)) => pairs.push((local.clone(), remote.clone())),
        (None, None) => {}
        _ => return Err("localRoot and remoteRoot go together: set both or neither".to_string()),
    }
    Ok(pairs)
}

/// `attach`: connect to an AVM that runs with `-debugReady`.
#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct AttachArguments {
    pub host: Option<String>,
    pub port: Option<u16>,
    pub encoding: Option<String>,
    /// Report a stop when the AVM first stops. Default: false (run on).
    pub stop_on_entry: bool,
    pub start_timeout_seconds: Option<u32>,
    pub path_mappings: Vec<PathMapping>,
    pub local_root: Option<String>,
    pub remote_root: Option<String>,
    /// The work directory of the AVM, as the AVM names it. A relative path of a stack frame
    /// (`./a.p`, which a relative PROPATH entry gives) is resolved in it.
    pub root: Option<String>,
    /// The PROPATH of the AVM, as it names the entries. It lets the adapter find the source of
    /// r-code (a launch takes it from `propath`).
    pub propath: Vec<String>,
}

impl AttachArguments {
    /// The pairs of the path map.
    ///
    /// # Errors
    ///
    /// The text that says that only one of `localRoot` and `remoteRoot` is set.
    pub fn path_pairs(&self) -> Result<Vec<(String, String)>, String> {
        explicit_pairs(&self.path_mappings, &self.local_root, &self.remote_root)
    }
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct Source {
    pub path: Option<String>,
    pub source_reference: Option<i64>,
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct SourceArguments {
    pub source: Option<Source>,
    pub source_reference: Option<i64>,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SourceBreakpoint {
    pub line: u32,
    /// A condition in the adapter's own small language. It is never sent to the AVM.
    #[serde(default)]
    pub condition: Option<String>,
    /// `= n`, `>= n` or `% n`.
    #[serde(default)]
    pub hit_condition: Option<String>,
    /// A message with `{expression}` parts. A breakpoint with one logs and never stops.
    #[serde(default)]
    pub log_message: Option<String>,
}

impl SourceBreakpoint {
    /// A breakpoint with no rule, as the old `lines` form has.
    #[must_use]
    pub fn at(line: u32) -> SourceBreakpoint {
        SourceBreakpoint {
            line,
            condition: None,
            hit_condition: None,
            log_message: None,
        }
    }
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default)]
pub struct SetBreakpointsArguments {
    pub source: Source,
    pub breakpoints: Option<Vec<SourceBreakpoint>>,
    /// The old form of `breakpoints`.
    pub lines: Option<Vec<u32>>,
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct StackTraceArguments {
    pub start_frame: Option<u32>,
    pub levels: Option<u32>,
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct DisconnectArguments {
    pub terminate_debuggee: Option<bool>,
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct ScopesArguments {
    pub frame_id: i64,
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct VariablesArguments {
    pub variables_reference: i64,
    /// `indexed` or `named`.
    pub filter: Option<String>,
    pub start: Option<u64>,
    pub count: Option<u64>,
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct SetVariableArguments {
    pub variables_reference: i64,
    pub name: String,
    pub value: String,
}

#[derive(Debug, Clone, Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub struct EvaluateArguments {
    pub expression: String,
    pub frame_id: Option<i64>,
    /// `watch`, `hover`, `repl`, `clipboard` or `variables`: every context reads in the same way.
    pub context: Option<String>,
}

/// Reads the arguments of a request. A request with no arguments gets the defaults.
///
/// # Errors
///
/// The text that says which field is wrong. serde does not name the field of a wrong type, so
/// each field is read alone (every field has a default) to find it.
pub fn read<T: for<'de> Deserialize<'de> + Default>(arguments: &Value) -> Result<T, String> {
    if arguments.is_null() {
        return Ok(T::default());
    }
    match serde_json::from_value(arguments.clone()) {
        Ok(read) => Ok(read),
        Err(error) => {
            let field = arguments.as_object().and_then(|object| {
                object.iter().find_map(|(name, value)| {
                    let alone =
                        Value::Object([(name.clone(), value.clone())].into_iter().collect());
                    serde_json::from_value::<T>(alone)
                        .err()
                        .map(|_| name.clone())
                })
            });
            Err(match field {
                Some(name) => format!("bad arguments: {name}: {error}"),
                None => format!("bad arguments: {error}"),
            })
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn launch_arguments_take_camel_case_and_ignore_what_a_client_adds() {
        let launch: LaunchArguments = read(&json!({
            "command": ["_progres", "-p", "{wrapper}"],
            "program": "/w/a.p",
            "stopOnEntry": true,
            "startTimeoutSeconds": 5,
            "__sessionId": "x",
            "type": "oxabl"
        }))
        .unwrap();
        assert_eq!(launch.command.len(), 3);
        assert!(launch.stop_on_entry);
        assert_eq!(launch.start_timeout_seconds, Some(5));
    }

    #[test]
    fn a_wrong_type_names_the_field() {
        let error = read::<LaunchArguments>(&json!({"command": "x"})).unwrap_err();
        assert!(error.contains("command"), "{error}");
        let error = read::<AttachArguments>(&json!({"port": 70000})).unwrap_err();
        assert!(error.contains("port") || error.contains("70000"), "{error}");
    }

    #[test]
    fn no_arguments_give_the_defaults() {
        let attach: AttachArguments = read(&Value::Null).unwrap();
        assert!(attach.port.is_none() && !attach.stop_on_entry);
    }

    #[test]
    fn cwd_and_root_make_no_path_pair() {
        // A launch that names files as the AVM sees them keeps working when `root` is not `cwd`.
        let launch: LaunchArguments = read(&json!({
            "cwd": "/home/me/erp",
            "root": "/u/ws/erp",
            "program": "/u/ws/erp/a.p"
        }))
        .unwrap();
        assert!(launch.path_pairs().unwrap().is_empty());
        let mapped: LaunchArguments = read(&json!({
            "cwd": "/home/me/erp",
            "root": "/u/ws/erp",
            "pathMappings": [{"localRoot": "/home/me/erp", "remoteRoot": "/u/ws/erp"}]
        }))
        .unwrap();
        assert_eq!(mapped.path_pairs().unwrap().len(), 1);
    }
}
