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
pub mod properties;
pub mod words;

use std::collections::BTreeMap;
use std::path::Path;

use serde::Serialize;

use files::read_text;
use params::{Connection, ParameterFile};
use properties::{Properties, Section};
use words::{Origin, Variables};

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
    let text = read_text(&file, properties::FILE_BYTES_MAX)
        .map_err(|why| format!("cannot read {shown}: {why}"))?;
    let properties = properties::parse(&text).map_err(|why| format!("{shown}: {why}"))?;
    from_properties(&properties, request, &file).map_err(|why| format!("{shown}: {why}"))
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
    let parameters = params::read(&startup, "agentStartupParam")?;
    let work_dir = last_entry(&agent, "workDir")?.map(|(_, entry)| entry.value.clone());

    let mut notes = notes_outside(properties, &read);
    if startup_from.is_none() {
        notes.push("the file sets no agentStartupParam: no database is connected".to_string());
    }
    Ok(Agent {
        file: file.display().to_string(),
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

// The application, and the session manager that its agent section is named after.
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
    let listed = match top {
        Some((_, section)) => section.get("applications")?.map(|entry| &entry.value),
        None => None,
    };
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
            let instance_name = request.instance.file_name().and_then(|name| name.to_str());
            if instance_name != Some(application) {
                return Err(format!(
                    "[{APPLICATIONS_SECTION}] sets no applications: the only application is the \
                     instance name, and {application} is not it"
                ));
            }
        }
    }
    let own = session_manager_of(properties.section(application)?, read)?;
    let shared = session_manager_of(top, read)?;
    let manager = own.or(shared).unwrap_or_else(|| application.to_string());
    if manager.is_empty() {
        return Err("sessionMgr is empty".to_string());
    }
    Ok((application.to_string(), manager))
}

fn session_manager_of(
    section: Option<(usize, &Section)>,
    read: &mut Vec<usize>,
) -> Result<Option<String>, String> {
    let Some((index, section)) = section else {
        return Ok(None);
    };
    read.push(index);
    Ok(section.get("sessionMgr")?.map(|entry| entry.value.clone()))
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
        if note.section.is_some_and(|index| read.contains(&index)) {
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
        let entry = words::expand(part.trim(), variables, used)?;
        if entry.is_empty() {
            return Err("an entry is empty".to_string());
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
        .map(|word| words::expand(word, variables, used))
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
