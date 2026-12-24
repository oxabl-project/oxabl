//! The agent of a PASOE instance, read from its `openedge.properties`: the PROPATH, the startup
//! parameters and the database connections that a classic AVM needs to run the code of an ABL
//! application (`docs/design/debugger.md`, "PASOE code in a classic session").
//!
//! The reader only reads. It never starts, stops or changes the instance, and it never connects
//! to an agent. It reads the file as the file shows it: a value that a child section sets
//! replaces the value of its parent, and nothing is added from the environment of this machine.
//! A line, a key or a `${NAME}` that the reader does not understand is named in an error or in the
//! notes of the report, never guessed.

mod files;
pub mod params;
pub mod words;

pub use oxabl_workspace::openedge_properties as properties;

use std::collections::BTreeMap;
use std::path::Path;

use serde::Serialize;

use files::sha256_hex;
use oxabl_workspace::read_bytes;
use params::{Connection, HostMap, ParameterFile};
use properties::{Properties, Section};
use words::{Origin, Place, Variables};

/// The most entries of a PROPATH.
pub const PROPATH_ENTRIES_MAX: usize = 256;
/// The most notes that the report keeps.
pub const NOTES_MAX: usize = 20;
/// The most variables that a launch configuration gives.
pub const LAUNCH_VARIABLES_MAX: usize = 32;

/// The sections that the reader reads, from the parent to the child. `<sm>` is the name of the
/// session manager.
const AGENT_SECTION: &str = "AppServer.Agent";
const SESSION_MANAGER_SECTION: &str = "AppServer.SessMgr";
const APPLICATIONS_SECTION: &str = "AppServer";

/// What a launch configuration gives to the reader.
pub struct Request<'a> {
    /// The instance directory on this machine. The file is `conf/openedge.properties` in it.
    pub instance: &'a Path,
    /// The ABL application, a name of `applications` in the section `[AppServer]`.
    pub application: &'a str,
    /// The instance directory as the AVM sees it, for `${CATALINA_BASE}`. Default: `instance`.
    pub avm_instance: Option<&'a str>,
    /// Variables for `${NAME}` references that the file makes and the reader cannot know.
    pub variables: &'a BTreeMap<String, String>,
    /// The SHA-256 of `openedge.properties` that the person was shown. When it is set and the
    /// file read now has another hash, the read fails.
    pub expect_sha256: Option<&'a str>,
    /// The `-pf` files that the person was shown: the path of each, with its SHA-256 or `None`
    /// for a file that was not read. When it is set, the files that the read finds must be
    /// these, with the same hashes, the same unread files and no other.
    pub expect_parameter_files: Option<&'a BTreeMap<String, Option<String>>>,
}

/// A variable that a value used, and where its value came from.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Variable {
    pub name: String,
    pub value: String,
    pub from: &'static str,
}

/// A section that the reader read.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SectionRead {
    pub name: String,
    pub line: u32,
}

/// What the file gives for the agent of one application. `startup` holds the words as the AVM gets
/// them; the serialized form holds them with the value of `-P` hidden.
#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Agent {
    pub file: String,
    /// The SHA-256 of the file as it was read.
    pub file_sha256: String,
    pub application: String,
    pub session_manager: String,
    pub sections: Vec<SectionRead>,
    pub propath: Vec<String>,
    pub propath_from: String,
    #[serde(skip)]
    pub startup: Vec<String>,
    #[serde(rename = "startupParameters")]
    pub startup_shown: Vec<String>,
    pub startup_from: Option<String>,
    pub parameter_files: Vec<ParameterFile>,
    pub connections: Vec<Connection>,
    pub variables: Vec<Variable>,
    /// The `workDir` that the file gives, as written. The reader does not use it.
    pub work_dir: Option<String>,
    pub notes: Vec<String>,
}

/// Reads the agent of `request.application`.
///
/// # Errors
///
/// The text that says what the file or the request lacks, or what the reader does not understand.
pub fn resolve(request: &Request<'_>) -> Result<Agent, String> {
    check_variables(request.variables)?;
    let file = request.instance.join("conf").join("openedge.properties");
    let shown = file.display().to_string();
    let bytes = read_bytes(&file, properties::FILE_BYTES_MAX)
        .map_err(|why| format!("cannot read {shown}: {why}"))?;
    let sha256 = sha256_hex(&bytes);
    if let Some(expected) = request.expect_sha256 {
        if expected != sha256 {
            return Err(format!(
                "{shown} is not the file that was shown for approval (its SHA-256 is {sha256}, \
                 not {expected}): it changed after the question. Start the launch again"
            ));
        }
    }
    let text = String::from_utf8(bytes)
        .map_err(|_| format!("cannot read {shown}: it is not UTF-8 text"))?;
    let properties = properties::parse(&text).map_err(|why| format!("{shown}: {why}"))?;
    let agent = from_properties(&properties, request, &file, sha256)
        .map_err(|why| format!("{shown}: {why}"))?;
    if let Some(expected) = request.expect_parameter_files {
        check_parameter_files(&agent.parameter_files, expected)?;
    }
    Ok(agent)
}

// The `-pf` files that the read found against the ones that were shown for approval. A file that
// was shown as read and is unread now, one that was shown as unread and is read now, a changed
// hash, a file that was not shown and a file that is no longer named all stop the launch: what
// the person approved is not what the AVM would read.
fn check_parameter_files(
    found: &[ParameterFile],
    expected: &BTreeMap<String, Option<String>>,
) -> Result<(), String> {
    const AGAIN: &str = "it changed after the question. Start the launch again";
    for file in found {
        let Some(shown) = expected.get(&file.path) else {
            return Err(format!(
                "the -pf file {} of the agent was not shown for approval: {AGAIN}",
                file.path
            ));
        };
        match (shown, file.sha256.as_deref()) {
            (Some(was), Some(now)) if was == now => {}
            (Some(was), Some(now)) => {
                return Err(format!(
                    "the -pf file {} of the agent is not the file that was shown for approval \
                     (its SHA-256 is {now}, not {was}): {AGAIN}",
                    file.path
                ));
            }
            (Some(_), None) => {
                return Err(format!(
                    "the -pf file {} of the agent was shown as read and cannot be read now: {AGAIN}",
                    file.path
                ));
            }
            (None, Some(_)) => {
                return Err(format!(
                    "the -pf file {} of the agent was shown as not read and is read now: {AGAIN}",
                    file.path
                ));
            }
            (None, None) => {}
        }
    }
    for path in expected.keys() {
        if !found.iter().any(|file| &file.path == path) {
            return Err(format!(
                "the -pf file {path} was shown for approval and the agent does not name it now: {AGAIN}"
            ));
        }
    }
    Ok(())
}

fn check_variables(variables: &BTreeMap<String, String>) -> Result<(), String> {
    if variables.len() > LAUNCH_VARIABLES_MAX {
        return Err(format!(
            "pasoe.variables has more than {LAUNCH_VARIABLES_MAX} entries"
        ));
    }
    for (name, value) in variables {
        if !words::valid_variable_name(name) {
            return Err(format!("pasoe.variables: {name} is not a variable name"));
        }
        if value.len() > words::WORD_BYTES_MAX {
            return Err(format!("pasoe.variables: the value of {name} is too long"));
        }
    }
    Ok(())
}

fn from_properties(
    properties: &Properties,
    request: &Request<'_>,
    file: &Path,
    file_sha256: String,
) -> Result<Agent, String> {
    let mut read: Vec<usize> = Vec::new();
    let (application, session_manager) = names(properties, request, &mut read)?;
    let session = chain(
        properties,
        SESSION_MANAGER_SECTION,
        &session_manager,
        &mut read,
    )?;
    let agent = chain(properties, AGENT_SECTION, &session_manager, &mut read)?;
    refuse_notes(properties, &read)?;

    let instance = request
        .avm_instance
        .map_or_else(|| request.instance.display().to_string(), str::to_string);
    let variables = Variables {
        instance: &instance,
        launch: request.variables,
    };
    let mut used = Vec::new();
    let (propath, propath_from) = propath_of(&agent, &session_manager, &variables, &mut used)?;
    let (startup, startup_from) = startup_of(&session, &variables, &mut used)?;
    let host_text = request.instance.display().to_string();
    let map = request
        .avm_instance
        .filter(|avm| *avm != host_text)
        .map(|avm_instance| HostMap {
            avm_instance,
            instance: request.instance,
        });
    let parameters = params::read(&startup, "agentStartupParam", map)?;
    let work_dir = last_entry(&agent, "workDir")?.map(|(_, entry)| entry.value.clone());

    let mut notes = notes_outside(properties, &read);
    if startup_from.is_none() {
        notes.push("the file sets no agentStartupParam: no database is connected".to_string());
    }
    Ok(Agent {
        file: file.display().to_string(),
        file_sha256,
        application,
        session_manager,
        sections: read_sections(properties, &read),
        propath,
        propath_from,
        startup_shown: params::masked(&startup),
        startup,
        startup_from,
        parameter_files: parameters.files,
        connections: parameters.connections,
        variables: used_variables(used),
        work_dir,
        notes,
    })
}

type Used = Vec<(String, String, Origin)>;

fn propath_of(
    agent: &[&Section],
    session_manager: &str,
    variables: &Variables<'_>,
    used: &mut Used,
) -> Result<(Vec<String>, String), String> {
    let (section, entry) = last_entry(agent, "PROPATH")?.ok_or_else(|| {
        format!(
            "no PROPATH for the agent: neither [{AGENT_SECTION}] nor \
             [{AGENT_SECTION}.{session_manager}] sets it"
        )
    })?;
    let propath = split_propath(&entry.value, variables, used)
        .map_err(|why| format!("line {}: PROPATH: {why}", entry.line))?;
    Ok((propath, origin(section, entry.line)))
}

fn startup_of(
    session: &[&Section],
    variables: &Variables<'_>,
    used: &mut Used,
) -> Result<(Vec<String>, Option<String>), String> {
    let Some((section, entry)) = last_entry(session, "agentStartupParam")? else {
        return Ok((Vec::new(), None));
    };
    let startup = startup_words(&entry.value, variables, used)
        .map_err(|why| format!("line {}: agentStartupParam: {why}", entry.line))?;
    Ok((startup, Some(origin(section, entry.line))))
}

// The last directory of a path as the AVM or this machine writes it. A name that is not a
// directory name is empty.
fn instance_name(request: &Request<'_>) -> String {
    match request.avm_instance {
        Some(path) => path
            .trim_end_matches(['/', '\\'])
            .rsplit(['/', '\\'])
            .next()
            .unwrap_or_default()
            .to_string(),
        None => request
            .instance
            .file_name()
            .and_then(|name| name.to_str())
            .unwrap_or_default()
            .to_string(),
    }
}

// The application, and the session manager that its agent section is named after.
//
// `openedge.properties.README` says that `sessionMgr` of `[AppServer]` names the session manager
// of the server and defaults to the instance name, and that `[<application>]` can set it too. The
// sections of the agent are named after it. A name that no section has is an error, and so is a
// default that leaves out the sections that the application's own name has: the reader never
// falls back to the parent's values without saying so.
fn names(
    properties: &Properties,
    request: &Request<'_>,
    read: &mut Vec<usize>,
) -> Result<(String, String), String> {
    let application = request.application.trim();
    if application.is_empty() {
        return Err("the application name is empty".to_string());
    }
    let top = properties.section(APPLICATIONS_SECTION)?;
    refuse_agent_keys(top)?;
    let listed = match top {
        Some((_, section)) => section.get("applications")?.map(|entry| &entry.value),
        None => None,
    };
    let instance_name = instance_name(request);
    match listed {
        Some(list) => {
            let names: Vec<&str> = list
                .split(',')
                .map(str::trim)
                .filter(|name| !name.is_empty())
                .collect();
            if !names.contains(&application) {
                return Err(format!(
                    "the application {application} is not in applications={list} of [{APPLICATIONS_SECTION}]"
                ));
            }
        }
        None => {
            if instance_name != application {
                return Err(format!(
                    "[{APPLICATIONS_SECTION}] sets no applications: the only application is the \
                     instance name ({instance_name}), and {application} is not it"
                ));
            }
        }
    }
    let own = session_manager_of(properties.section(application)?, read)?;
    let shared = session_manager_of(top, read)?;
    let named = own.or(shared);
    let manager = named
        .as_ref()
        .map_or(instance_name.as_str(), |(name, _)| name.as_str())
        .to_string();
    if manager.is_empty() {
        return Err("the session manager is empty".to_string());
    }
    let has = |parent: &str, name: &str| -> Result<bool, String> {
        Ok(properties.section(&format!("{parent}.{name}"))?.is_some())
    };
    let sections = has(AGENT_SECTION, &manager)? || has(SESSION_MANAGER_SECTION, &manager)?;
    match named {
        Some((_, line)) if !sections => Err(format!(
            "line {line}: sessionMgr={manager} names a session manager that has no \
             [{AGENT_SECTION}.{manager}] and no [{SESSION_MANAGER_SECTION}.{manager}] section"
        )),
        None if manager != application
            && (has(AGENT_SECTION, application)? || has(SESSION_MANAGER_SECTION, application)?) =>
        {
            Err(format!(
                "the file sets no sessionMgr, so the session manager is the instance name \
                 ({manager}), and the file has sections for {application}: set sessionMgr or \
                 give the instance directory as the AVM sees it"
            ))
        }
        _ => Ok((application.to_string(), manager)),
    }
}

// Keys that the README lists for `[AppServer.Agent]` and `[AppServer.SessMgr]`. The README says
// that the child sections inherit from `[AppServer]`, and lists neither key there. A value in
// `[AppServer]` would have an effect that is not known, so the read stops.
fn refuse_agent_keys(top: Option<(usize, &Section)>) -> Result<(), String> {
    let Some((_, section)) = top else {
        return Ok(());
    };
    for key in ["PROPATH", "agentStartupParam"] {
        if let Some(entry) = section.get(key)? {
            return Err(format!(
                "line {}: {key} in [{APPLICATIONS_SECTION}]: the reader does not know how the agent \
                 inherits it, and reads it in [{AGENT_SECTION}] or [{SESSION_MANAGER_SECTION}] only",
                entry.line
            ));
        }
    }
    Ok(())
}

// The value of `sessionMgr` in a section and its line.
fn session_manager_of(
    section: Option<(usize, &Section)>,
    read: &mut Vec<usize>,
) -> Result<Option<(String, u32)>, String> {
    let Some((index, section)) = section else {
        return Ok(None);
    };
    read.push(index);
    Ok(section
        .get("sessionMgr")?
        .map(|entry| (entry.value.clone(), entry.line)))
}

// The parent section and the section of the session manager, in this order, as far as the file
// has them. Their indexes are added to `read`.
fn chain<'p>(
    properties: &'p Properties,
    parent: &str,
    session_manager: &str,
    read: &mut Vec<usize>,
) -> Result<Vec<&'p Section>, String> {
    let mut sections = Vec::new();
    for name in [parent.to_string(), format!("{parent}.{session_manager}")] {
        if let Some((index, section)) = properties.section(&name)? {
            read.push(index);
            sections.push(section);
        }
    }
    Ok(sections)
}

// A line that the reader does not understand in a section that it reads could be a key that it
// needs: the read stops.
fn refuse_notes(properties: &Properties, read: &[usize]) -> Result<(), String> {
    for note in &properties.notes {
        // A header that is not understood could be the section that the reader needs.
        if note.text.starts_with('[') || note.section.is_some_and(|index| read.contains(&index)) {
            return Err(format!(
                "line {}: not understood: {} (it is in a section that is read)",
                note.line, note.text
            ));
        }
    }
    Ok(())
}

fn notes_outside(properties: &Properties, read: &[usize]) -> Vec<String> {
    let outside: Vec<String> = properties
        .notes
        .iter()
        .filter(|note| note.section.is_none_or(|index| !read.contains(&index)))
        .map(|note| format!("line {}: not understood: {}", note.line, note.text))
        .collect();
    let mut notes: Vec<String> = outside.iter().take(NOTES_MAX).cloned().collect();
    if outside.len() > NOTES_MAX {
        notes.push(format!(
            "{} more lines are not understood",
            outside.len() - NOTES_MAX
        ));
    }
    notes
}

fn read_sections(properties: &Properties, read: &[usize]) -> Vec<SectionRead> {
    let mut indexes = read.to_vec();
    indexes.sort_unstable();
    indexes.dedup();
    indexes
        .iter()
        .map(|&index| SectionRead {
            name: properties.sections[index].name.clone(),
            line: properties.sections[index].line,
        })
        .collect()
}

// The entry of the last section of the chain that has the key: a child replaces its parent.
fn last_entry<'p>(
    sections: &[&'p Section],
    key: &str,
) -> Result<Option<(&'p Section, &'p properties::Entry)>, String> {
    let mut found = None;
    for section in sections {
        if let Some(entry) = section.get(key)? {
            found = Some((*section, entry));
        }
    }
    Ok(found)
}

fn origin(section: &Section, line: u32) -> String {
    format!("[{}] line {line}", section.name)
}

fn split_propath(
    value: &str,
    variables: &Variables<'_>,
    used: &mut Vec<(String, String, Origin)>,
) -> Result<Vec<String>, String> {
    let mut entries = Vec::new();
    for part in value.split(',') {
        let entry = words::expand(part.trim(), variables, Place::Propath, used)?;
        if entry.is_empty() {
            return Err(
                "an entry is empty (a trailing or a doubled comma): the reader does not \
                        guess what the agent reads for it"
                    .to_string(),
            );
        }
        if entry.chars().any(char::is_control) {
            return Err("an entry has a control character".to_string());
        }
        entries.push(entry);
        if entries.len() > PROPATH_ENTRIES_MAX {
            return Err(format!("more than {PROPATH_ENTRIES_MAX} entries"));
        }
    }
    Ok(entries)
}

// The words are split first, so a value with a space (a quoted path) stays one word.
fn startup_words(
    value: &str,
    variables: &Variables<'_>,
    used: &mut Vec<(String, String, Origin)>,
) -> Result<Vec<String>, String> {
    words::split(value)?
        .iter()
        .map(|word| words::expand(word, variables, Place::Word, used))
        .collect()
}

fn used_variables(used: Vec<(String, String, Origin)>) -> Vec<Variable> {
    used.into_iter()
        .map(|(name, value, origin)| Variable {
            name,
            value,
            from: match origin {
                Origin::Instance => "instance",
                Origin::Launch => "launch",
            },
        })
        .collect()
}
