//! Deterministic `oxabl.toml` renderer and post-generation verifier.

use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;

use crate::build_config::BuildConfig;
use crate::config::{
    FeaturesConfig, LintConfig, PreprocessorConfig, WorkspaceConfig, default_root_extensions,
};
use crate::dotnet_config::DotnetConfig;
use crate::encoding::SourceEncoding;
use crate::exclude::Excludes;
use crate::run_config::RunConfig;

use super::paths::is_dlc_path;
use super::{Entry, GENERATED_BYTES_MAX, Origin, Plan};

const COMMENT_BYTES_MAX: usize = 200;

/// Render `plan` into the exact UTF-8 text of `oxabl.toml`.
pub fn render(plan: &Plan) -> String {
    assert!(!plan.name.is_empty());
    assert!(!plan.name.chars().any(char::is_control));

    let mut out = String::with_capacity(2048);
    write_header(&mut out, &plan.origin);
    out.push('\n');
    write_workspace_block(&mut out, &plan.name);
    out.push('\n');
    write_sources_block(&mut out, plan);
    out.push('\n');
    write_schema_block(&mut out, plan);
    out.push('\n');
    write_preprocessor_block(&mut out, plan);
    out.push('\n');
    write_build_template(&mut out, plan);

    assert!(out.ends_with('\n'));
    out
}

/// Verify that `text` parses back to `plan` with no leaked keys, no host paths,
/// and no non-default hidden sections.
pub fn verify(text: &str, plan: &Plan) -> Result<(), String> {
    if !text.ends_with('\n') {
        return Err("missing trailing newline".to_string());
    }
    if text.contains('\r') {
        return Err("contains CR line endings".to_string());
    }
    if u64::try_from(text.len()).unwrap_or(u64::MAX) > GENERATED_BYTES_MAX {
        return Err("exceeds maximum generated size".to_string());
    }
    let config = WorkspaceConfig::from_toml(text)?;
    let table: toml::Table = text
        .parse()
        .map_err(|error| format!("failed to parse TOML table: {error}"))?;
    verify_key_set(&table, plan)?;
    verify_values(&config, plan)?;
    verify_defaults(&config)?;
    verify_stated(&config, plan)?;
    Excludes::new(&config.workspace.sources.exclude)?;
    verify_portability(&config)?;
    Ok(())
}

/// Format `value` as a TOML basic string literal.
pub fn toml_string(value: &str) -> String {
    let mut out = String::with_capacity(value.len().saturating_add(2));
    out.push('"');
    for ch in value.chars() {
        match ch {
            '\\' => out.push_str("\\\\"),
            '"' => out.push_str("\\\""),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 || c == '\x7F' => {
                use std::fmt::Write as _;
                let code = u32::from(c);
                let written = write!(out, "\\u{code:04X}");
                assert!(written.is_ok());
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// Sanitize text for a TOML comment: replace control characters with `?` and
/// truncate at 200 bytes on a character boundary.
pub fn comment_text(value: &str) -> String {
    let mut out = String::new();
    for ch in value.chars() {
        let next = if ch.is_control() { '?' } else { ch };
        if out.len() + next.len_utf8() > COMMENT_BYTES_MAX {
            break;
        }
        out.push(next);
    }
    assert!(!out.chars().any(char::is_control));
    out
}

fn write_header(out: &mut String, origin: &Origin) {
    let source_label = match origin {
        Origin::ProjectJson { file, profile } => {
            format!(
                "{} (profile \"{}\")",
                comment_text(file),
                comment_text(profile)
            )
        }
        Origin::PropathXml { file } => comment_text(file),
        Origin::Scan => "a scan of the directory".to_string(),
    };
    out.push_str("# oxabl.toml: written by `oxabl init` from ");
    out.push_str(&source_label);
    out.push_str(".\n");
    out.push_str("# Review it, then commit it. Paths are relative to this file.\n");
    out.push_str(
        "# Keys: https://docs.oxabl.org/toolchain/configure/oxabl-toml/ \
         (`oxabl schema` prints the JSON Schema).\n",
    );
}

fn write_workspace_block(out: &mut String, name: &str) {
    out.push_str("[workspace]\n");
    out.push_str("name = ");
    out.push_str(&toml_string(name));
    out.push('\n');
}

fn write_sources_block(out: &mut String, plan: &Plan) {
    out.push_str("[workspace.sources]\n");
    if !plan.directories.is_empty() {
        out.push_str(
            "# Directories that hold compile units (.p, .w, .cls, .v). \
             Without the key: all of them.\n",
        );
        write_entry_array(out, "directories", &plan.directories, None);
    }
    let include_comment = match plan.origin {
        Origin::Scan => {
            "# Guessed from the directory layout. This is the PROPATH: \
             check it and its order.\n"
        }
        Origin::ProjectJson { .. } | Origin::PropathXml { .. } => {
            "# The PROPATH, in search order.\n"
        }
    };
    out.push_str(include_comment);
    let has_active_dlc = plan
        .include_paths
        .iter()
        .any(|entry| entry.active && is_dlc_path(&entry.value));
    let dlc_hint = if has_active_dlc {
        None
    } else {
        Some(Entry {
            value: "$DLC".to_string(),
            active: false,
            remark: Some("the OpenEdge installation: resolves {src/...} includes".to_string()),
        })
    };
    write_entry_array(out, "include_paths", &plan.include_paths, dlc_hint.as_ref());
    if let Some(extensions) = &plan.root_extensions {
        write_string_array(out, "root_extensions", extensions);
    }
    if !plan.exclude.is_empty() {
        write_string_array(out, "exclude", &plan.exclude);
    }
    if let Some(encoding) = plan.encoding {
        out.push_str("encoding = ");
        out.push_str(&toml_string(encoding.name()));
        out.push('\n');
    }
    out.push_str(
        "# \"$DLC/...\" entries resolve under the OpenEdge installation of each machine.\n",
    );
    out.push_str("# Set OXABL_DLC_SOURCES there. Do not commit a path of one machine.\n");
    out.push_str("# dlc = \"/usr/dlc\"\n");
}

fn write_schema_block(out: &mut String, plan: &Plan) {
    let files = &plan.schema_files;
    if files.is_empty() {
        assert!(plan.schema_databases.is_empty());
        out.push_str("# [workspace.schema]\n");
        out.push_str("# files = [\"schema/mydb.df\"]\n");
        return;
    }
    out.push_str("[workspace.schema]\n");
    out.push_str("# One .df dump for each database. The file name is the logical database name.\n");
    write_entry_array(out, "files", files, None);
    if plan.schema_databases.is_empty() {
        return;
    }
    out.push_str("\n# The database of a file whose name without .df is not its logical name.\n");
    out.push_str("[workspace.schema.database]\n");
    for (file, names) in &plan.schema_databases {
        out.push_str(&toml_string(file));
        out.push_str(" = ");
        match names.as_slice() {
            [name] => out.push_str(&toml_string(name)),
            _ => {
                let quoted: Vec<String> = names.iter().map(|name| toml_string(name)).collect();
                out.push('[');
                out.push_str(&quoted.join(", "));
                out.push(']');
            }
        }
        out.push('\n');
    }
}

fn write_preprocessor_block(out: &mut String, plan: &Plan) {
    let env = &plan.preprocessor;
    if !has_active_preprocessor(plan) {
        let hint = env.proversion_hint.as_deref().unwrap_or("12.8");
        out.push_str("# [workspace.preprocessor]\n");
        out.push_str("# proversion = ");
        out.push_str(&toml_string(hint));
        out.push_str("  # set the OpenEdge version the code compiles with\n");
        return;
    }
    out.push_str("[workspace.preprocessor]\n");
    if let Some(version) = &env.proversion {
        assert!(!version.chars().any(char::is_control));
        out.push_str("# The OpenEdge version the code compiles with: what PROVERSION gives.\n");
        out.push_str("proversion = ");
        out.push_str(&toml_string(version));
        if let Some(remark) = &env.proversion_remark {
            out.push_str("  # ");
            out.push_str(&comment_text(remark));
        }
        out.push('\n');
    } else {
        let hint = env.proversion_hint.as_deref().unwrap_or("12.8");
        out.push_str("# proversion = ");
        out.push_str(&toml_string(hint));
        out.push_str("  # set the version the code compiles with\n");
    }
    write_preprocessor_environment_keys(out, plan);
    if let Some(databases) = &env.databases {
        out.push_str("# Logical database names, in the order of connection.\n");
        write_string_array(out, "databases", databases);
    }
    if let Some(names) = &env.databases_hint {
        let quoted: Vec<String> = names.iter().map(|name| toml_string(name)).collect();
        out.push_str("# Two or more logical databases: put them in the order of connection.\n");
        out.push_str("# databases = [");
        out.push_str(&quoted.join(", "));
        out.push_str("]  # in connection order\n");
    }
    write_aliases(out, &env.aliases);
}

fn write_aliases(out: &mut String, aliases: &[(String, String)]) {
    if aliases.is_empty() {
        return;
    }
    out.push_str("# The aliases that a session creates before it compiles.\n");
    out.push_str("aliases = { ");
    for (at, (alias, database)) in aliases.iter().enumerate() {
        if at > 0 {
            out.push_str(", ");
        }
        out.push_str(&toml_key(alias));
        out.push_str(" = ");
        out.push_str(&toml_string(database));
    }
    out.push_str(" }\n");
}

fn toml_key(key: &str) -> String {
    let bare = |c: char| c.is_ascii_alphanumeric() || matches!(c, '_' | '-');
    if !key.is_empty() && key.chars().all(bare) {
        key.to_string()
    } else {
        toml_string(key)
    }
}

fn write_preprocessor_environment_keys(out: &mut String, plan: &Plan) {
    let env = &plan.preprocessor;
    if let Some(opsys) = env.opsys {
        assert!(!opsys.chars().any(char::is_control));
        out.push_str("opsys = ");
        out.push_str(&toml_string(opsys));
        if env.opsys_from_graphical {
            out.push_str("  # from graphicalMode");
        }
        out.push('\n');
    }
    if let Some(window_system) = &env.window_system {
        assert!(!window_system.chars().any(char::is_control));
        out.push_str("window-system = ");
        out.push_str(&toml_string(window_system));
        if env.window_system_from_graphical {
            out.push_str("  # from graphicalMode");
        }
        out.push('\n');
    }
    if let Some(batch_mode) = env.batch_mode {
        out.push_str("batch-mode = ");
        out.push_str(if batch_mode { "true" } else { "false" });
        out.push('\n');
    }
    if let Some(arch) = env.process_architecture {
        use std::fmt::Write as _;
        let written = writeln!(out, "process-architecture = {arch}");
        assert!(written.is_ok());
    }
}

fn write_build_template(out: &mut String, plan: &Plan) {
    let build = &plan.build;
    out.push_str("# To compile with `oxabl build`, remove the '#' and check each line.\n");
    out.push_str("# oxabl owns the output directory: it must be empty at the first build.\n");
    out.push_str("# The databases connect through the .pf of the worker command.\n");
    out.push_str("# [build]\n");
    if build.beside_source {
        out.push_str("# rcode = \"beside-source\"\n");
    } else {
        let output = build.output.as_deref().unwrap_or("build/rcode");
        out.push_str("# output = ");
        out.push_str(&toml_string(output));
        out.push('\n');
    }
    if let Some(xref) = &build.xref {
        out.push_str("#\n");
        out.push_str("# [build.outputs]\n");
        out.push_str("# xref = ");
        out.push_str(&toml_string(xref));
        out.push('\n');
    }
    if !build.libraries.is_empty() {
        out.push_str("#\n");
        out.push_str("# [build.libraries]\n");
        for (name, path) in &build.libraries {
            out.push_str("# ");
            out.push_str(name);
            out.push_str(" = ");
            out.push_str(&toml_string(path));
            out.push('\n');
        }
    }
    out.push_str("#\n");
    out.push_str("# [build.workers]\n");
    out.push_str(
        "# command = [\"_progres\", \"-b\", \"-q\", \"-pf\", \"build.pf\", \"-p\", \"{program}\"]\n",
    );
    if let Some(count) = build.worker_count {
        use std::fmt::Write as _;
        let written = writeln!(out, "# count = {count}");
        assert!(written.is_ok());
    }
}

fn write_entry_array(out: &mut String, key: &str, entries: &[Entry], trailing: Option<&Entry>) {
    out.push_str(key);
    out.push_str(" = [\n");
    for entry in entries.iter().chain(trailing) {
        if entry.active {
            assert!(!entry.value.chars().any(char::is_control));
            out.push_str("    ");
            out.push_str(&toml_string(&entry.value));
            out.push(',');
        } else {
            out.push_str("    # ");
            out.push_str(&toml_string(&entry.value));
            out.push(',');
        }
        if let Some(remark) = &entry.remark {
            out.push_str("  # ");
            out.push_str(&comment_text(remark));
        }
        out.push('\n');
    }
    out.push_str("]\n");
}

fn write_string_array(out: &mut String, key: &str, items: &[String]) {
    out.push_str(key);
    out.push_str(" = [\n");
    for item in items {
        assert!(!item.chars().any(char::is_control));
        out.push_str("    ");
        out.push_str(&toml_string(item));
        out.push_str(",\n");
    }
    out.push_str("]\n");
}

fn has_active_preprocessor(plan: &Plan) -> bool {
    let env = &plan.preprocessor;
    env.proversion.is_some()
        || env.opsys.is_some()
        || env.window_system.is_some()
        || env.batch_mode.is_some()
        || env.process_architecture.is_some()
        || env.databases.is_some()
        || env.databases_hint.is_some()
        || !env.aliases.is_empty()
}

fn verify_key_set(table: &toml::Table, plan: &Plan) -> Result<(), String> {
    check_exact_keys("top level", table, &["workspace"])?;
    let workspace = table
        .get("workspace")
        .and_then(toml::Value::as_table)
        .ok_or_else(|| "[workspace] is not a table".to_string())?;
    let mut expected_workspace = vec!["name", "sources"];
    if !plan.schema_files.is_empty() {
        expected_workspace.push("schema");
    }
    if has_active_preprocessor(plan) {
        expected_workspace.push("preprocessor");
    }
    check_exact_keys("[workspace]", workspace, &expected_workspace)?;

    let sources = workspace
        .get("sources")
        .and_then(toml::Value::as_table)
        .ok_or_else(|| "[workspace.sources] is not a table".to_string())?;
    let mut expected_sources = vec!["include_paths"];
    if !plan.directories.is_empty() {
        expected_sources.push("directories");
    }
    if plan.root_extensions.is_some() {
        expected_sources.push("root_extensions");
    }
    if !plan.exclude.is_empty() {
        expected_sources.push("exclude");
    }
    if plan.encoding.is_some() {
        expected_sources.push("encoding");
    }
    check_exact_keys("[workspace.sources]", sources, &expected_sources)?;

    if !plan.schema_files.is_empty() {
        let schema = workspace
            .get("schema")
            .and_then(toml::Value::as_table)
            .ok_or_else(|| "[workspace.schema] is not a table".to_string())?;
        let mut expected_schema = vec!["files"];
        if !plan.schema_databases.is_empty() {
            expected_schema.push("database");
        }
        check_exact_keys("[workspace.schema]", schema, &expected_schema)?;
    }
    if has_active_preprocessor(plan) {
        let preproc = workspace
            .get("preprocessor")
            .and_then(toml::Value::as_table)
            .ok_or_else(|| "[workspace.preprocessor] is not a table".to_string())?;
        verify_preprocessor_keys(preproc, plan)?;
    }
    Ok(())
}

fn verify_preprocessor_keys(table: &toml::Table, plan: &Plan) -> Result<(), String> {
    let env = &plan.preprocessor;
    let mut expected = Vec::new();
    if env.proversion.is_some() {
        expected.push("proversion");
    }
    if env.opsys.is_some() {
        expected.push("opsys");
    }
    if env.window_system.is_some() {
        expected.push("window-system");
    }
    if env.batch_mode.is_some() {
        expected.push("batch-mode");
    }
    if env.process_architecture.is_some() {
        expected.push("process-architecture");
    }
    if !env.aliases.is_empty() {
        expected.push("aliases");
    }
    if env.databases.is_some() {
        expected.push("databases");
    }
    check_exact_keys("[workspace.preprocessor]", table, &expected)
}

fn check_exact_keys(section: &str, table: &toml::Table, expected: &[&str]) -> Result<(), String> {
    let actual: BTreeSet<&str> = table.keys().map(String::as_str).collect();
    let wanted: BTreeSet<&str> = expected.iter().copied().collect();
    if actual != wanted {
        return Err(format!(
            "{section} keys mismatch: got {actual:?}, expected {wanted:?}"
        ));
    }
    Ok(())
}

fn verify_values(config: &WorkspaceConfig, plan: &Plan) -> Result<(), String> {
    if config.workspace.name != plan.name {
        return Err("workspace.name mismatch".to_string());
    }
    let dirs = active_paths(&plan.directories);
    if config.workspace.sources.directories != dirs {
        return Err("workspace.sources.directories mismatch".to_string());
    }
    let includes = active_paths(&plan.include_paths);
    if config.workspace.sources.include_paths != includes {
        return Err("workspace.sources.include_paths mismatch".to_string());
    }
    let schemas = active_paths(&plan.schema_files);
    if config.workspace.schema.files != schemas {
        return Err("workspace.schema.files mismatch".to_string());
    }
    let databases: BTreeMap<&str, Vec<&str>> = (config.workspace.schema.database.iter())
        .map(|(file, names)| {
            let names = names.names().iter().map(String::as_str).collect();
            (file.as_str(), names)
        })
        .collect();
    let expected_databases: BTreeMap<&str, Vec<&str>> = (plan.schema_databases.iter())
        .map(|(file, names)| (file.as_str(), names.iter().map(String::as_str).collect()))
        .collect();
    if databases != expected_databases {
        return Err("workspace.schema.database mismatch".to_string());
    }
    if config.workspace.sources.exclude != plan.exclude {
        return Err("workspace.sources.exclude mismatch".to_string());
    }
    let expected_encoding = plan.encoding.unwrap_or(SourceEncoding::Utf8);
    if config.workspace.sources.encoding != expected_encoding {
        return Err("workspace.sources.encoding mismatch".to_string());
    }
    let expected_ext = plan
        .root_extensions
        .clone()
        .unwrap_or_else(default_root_extensions);
    if config.workspace.sources.root_extensions != expected_ext {
        return Err("workspace.sources.root_extensions mismatch".to_string());
    }
    verify_preprocessor_values(&config.workspace.preprocessor, plan)
}

fn verify_preprocessor_values(actual: &PreprocessorConfig, plan: &Plan) -> Result<(), String> {
    let defaults = PreprocessorConfig::default();
    let env = &plan.preprocessor;
    if actual.proversion != env.proversion {
        return Err("workspace.preprocessor.proversion mismatch".to_string());
    }
    if actual.databases != env.databases {
        return Err("workspace.preprocessor.databases mismatch".to_string());
    }
    let aliases: BTreeMap<&str, &str> = (env.aliases.iter())
        .map(|(alias, database)| (alias.as_str(), database.as_str()))
        .collect();
    let actual_aliases =
        (actual.aliases.iter()).map(|(alias, database)| (alias.as_str(), database.as_str()));
    if !actual_aliases.eq(aliases) {
        return Err("workspace.preprocessor.aliases mismatch".to_string());
    }
    let expected_opsys = env.opsys.unwrap_or(&defaults.opsys);
    if actual.opsys != expected_opsys {
        return Err("workspace.preprocessor.opsys mismatch".to_string());
    }
    let expected_ws = env
        .window_system
        .as_deref()
        .unwrap_or(&defaults.window_system);
    if actual.window_system != expected_ws {
        return Err("workspace.preprocessor.window-system mismatch".to_string());
    }
    let expected_batch = env.batch_mode.unwrap_or(defaults.batch_mode);
    if actual.batch_mode != expected_batch {
        return Err("workspace.preprocessor.batch-mode mismatch".to_string());
    }
    let expected_arch = env
        .process_architecture
        .unwrap_or(defaults.process_architecture);
    if actual.process_architecture != expected_arch {
        return Err("workspace.preprocessor.process-architecture mismatch".to_string());
    }
    Ok(())
}

fn verify_defaults(config: &WorkspaceConfig) -> Result<(), String> {
    let sources = &config.workspace.sources;
    if sources.dlc.is_some() {
        return Err("workspace.sources.dlc must not be set".to_string());
    }
    if sources.fallback_encoding.is_some() {
        return Err("workspace.sources.fallback_encoding must not be set".to_string());
    }
    if !sources.root_relative_include_paths.is_empty() {
        return Err("workspace.sources.root_relative_include_paths must be empty".to_string());
    }
    if !config.workspace.libraries.is_empty() {
        return Err("workspace.libraries must be empty".to_string());
    }
    if config.build != BuildConfig::default() {
        return Err("build must remain at defaults".to_string());
    }
    if config.run != RunConfig::default() {
        return Err("run must remain at defaults".to_string());
    }
    if config.dotnet != DotnetConfig::default() {
        return Err("dotnet must remain at defaults".to_string());
    }
    if config.workspace.lint != LintConfig::default() {
        return Err("workspace.lint must remain at defaults".to_string());
    }
    if config.workspace.features != FeaturesConfig::default() {
        return Err("workspace.features must remain at defaults".to_string());
    }
    Ok(())
}

fn verify_stated(config: &WorkspaceConfig, plan: &Plan) -> Result<(), String> {
    let stated = config.workspace.preprocessor.stated;
    let env = &plan.preprocessor;
    if stated.opsys != env.opsys.is_some()
        || stated.window_system != env.window_system.is_some()
        || stated.batch_mode != env.batch_mode.is_some()
        || stated.process_architecture != env.process_architecture.is_some()
    {
        return Err("workspace.preprocessor stated flags mismatch".to_string());
    }
    Ok(())
}

fn verify_portability(config: &WorkspaceConfig) -> Result<(), String> {
    for dir in &config.workspace.sources.directories {
        check_portable_path("directories", dir, false)?;
    }
    for inc in &config.workspace.sources.include_paths {
        check_portable_path("include_paths", inc, true)?;
    }
    for schema in &config.workspace.schema.files {
        check_portable_path("schema.files", schema, true)?;
    }
    Ok(())
}

fn check_portable_path(label: &str, path: &std::path::Path, allow_dlc: bool) -> Result<(), String> {
    let text = path
        .to_str()
        .ok_or_else(|| format!("{label} path is not UTF-8"))?;
    if is_dlc_path(text) {
        if allow_dlc {
            return Ok(());
        }
        return Err(format!("{label} contains $DLC entry: {text}"));
    }
    if path.is_absolute()
        || text.starts_with('/')
        || (text.len() >= 2
            && text.as_bytes()[0].is_ascii_alphabetic()
            && text.as_bytes()[1] == b':')
    {
        return Err(format!(
            "{label} contains non-portable absolute path: {text}"
        ));
    }
    for part in text.split('/') {
        if part == ".." {
            return Err(format!("{label} contains parent traversal: {text}"));
        }
    }
    Ok(())
}

fn active_paths(entries: &[Entry]) -> Vec<PathBuf> {
    entries
        .iter()
        .filter(|entry| entry.active)
        .map(|entry| PathBuf::from(&entry.value))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::init::{BuildSuggestion, Environment};

    fn rich_plan() -> Plan {
        Plan {
            origin: Origin::ProjectJson {
                file: "openedge-project.json".to_string(),
                profile: "default".to_string(),
            },
            name: "sports".to_string(),
            directories: vec![
                Entry {
                    value: "src".to_string(),
                    active: true,
                    remark: None,
                },
                Entry {
                    value: "old".to_string(),
                    active: false,
                    remark: Some("not a directory".to_string()),
                },
            ],
            include_paths: vec![
                Entry {
                    value: "src".to_string(),
                    active: true,
                    remark: None,
                },
                Entry {
                    value: "/opt/shared".to_string(),
                    active: false,
                    remark: Some("a path outside the project".to_string()),
                },
            ],
            exclude: vec!["src/gen/**".to_string()],
            root_extensions: Some(vec!["p".to_string(), "cls".to_string()]),
            encoding: Some(SourceEncoding::Iso8859_1),
            schema_databases: Vec::new(),
            schema_files: vec![Entry {
                value: "dump/sp2k.df".to_string(),
                active: true,
                remark: None,
            }],
            preprocessor: Environment {
                databases_hint: None,
                aliases: Vec::new(),
                proversion: Some("12.8".to_string()),
                proversion_remark: None,
                proversion_hint: None,
                opsys: Some("WIN32"),
                opsys_from_graphical: true,
                window_system: Some("MS-WINDOWS".to_string()),
                window_system_from_graphical: true,
                batch_mode: Some(false),
                process_architecture: Some(64),
                databases: Some(vec!["sp2k".to_string()]),
            },
            build: BuildSuggestion {
                output: Some("build/r".to_string()),
                beside_source: false,
                xref: Some("build/xref".to_string()),
                worker_count: Some(4),
                libraries: vec![("util".to_string(), "/opt/libs/util.pl".to_string())],
            },
            report: Vec::new(),
        }
    }

    #[test]
    fn render_round_trips_and_is_deterministic() {
        let plan = rich_plan();
        let first = render(&plan);
        let second = render(&plan);
        assert_eq!(first, second);
        assert!(!first.contains('\r'));
        assert!(!first.contains('\t'));
        for line in first.lines() {
            assert_eq!(line, line.trim_end(), "trailing whitespace on: {line:?}");
        }
        verify(&first, &plan).unwrap();
    }

    #[test]
    fn verify_rejects_every_kind_of_damage() {
        let plan = rich_plan();
        let good = render(&plan);

        assert!(verify(&good.replace("include_paths", "include_pahts"), &plan).is_err());
        assert!(verify(&format!("{good}\n[build]\noutput = \"x\"\n"), &plan).is_err());
        assert!(
            verify(
                &good.replace("# dlc = \"/usr/dlc\"", "dlc = \"/usr/dlc\""),
                &plan
            )
            .is_err()
        );
        assert!(verify(&good.replace("\"src\",", "\"src\",\n    \"extra\","), &plan).is_err());
        assert!(verify(&good.replace("window-system", "window_system"), &plan).is_err());
        assert!(verify(good.trim_end_matches('\n'), &plan).is_err());

        let mut bad_plan = rich_plan();
        bad_plan.include_paths[0].value = "/abs/path".to_string();
        let bad_text = render(&bad_plan);
        assert!(verify(&bad_text, &bad_plan).is_err());
    }

    #[test]
    fn uncommented_templates_parse_as_valid_workspace_config() {
        let plan = rich_plan();
        let text = render(&plan);
        let build_idx = text.find("# [build]\n").unwrap();
        let uncommented_build: String = text[build_idx..]
            .lines()
            .map(|line| {
                if let Some(rest) = line.strip_prefix("# ") {
                    rest
                } else if line == "#" {
                    ""
                } else {
                    line
                }
            })
            .collect::<Vec<_>>()
            .join("\n");
        let combined = format!("[workspace]\nname = \"t\"\n\n{uncommented_build}\n");
        let parsed = WorkspaceConfig::from_toml(&combined).unwrap();
        assert_eq!(parsed.build.output, PathBuf::from("build/r"));
        assert_eq!(parsed.build.outputs.xref, PathBuf::from("build/xref"));
        assert_eq!(parsed.build.workers.count, Some(4));
        assert!(!parsed.build.workers.command.is_empty());
        assert_eq!(
            parsed.build.libraries.get("util").map(String::as_str),
            Some("/opt/libs/util.pl")
        );

        let minimal = Plan {
            origin: Origin::Scan,
            name: "t".to_string(),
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
        };
        let min_text = render(&minimal);
        verify(&min_text, &minimal).unwrap();
        let uncommented_schema =
            "[workspace]\nname = \"t\"\n[workspace.schema]\nfiles = [\"schema/mydb.df\"]\n";
        assert!(WorkspaceConfig::from_toml(uncommented_schema).is_ok());
        let uncommented_preproc =
            "[workspace]\nname = \"t\"\n[workspace.preprocessor]\nproversion = \"12.8\"\n";
        assert!(WorkspaceConfig::from_toml(uncommented_preproc).is_ok());
    }

    #[test]
    fn toml_string_and_comment_text_round_trip_edge_cases() {
        let cases = [
            "\"", "\\", r"C:\dir", "\t", "\n", "\0", "\x7F", "é", "🦀", "'''", "#", "",
        ];
        for sample in cases {
            let encoded = toml_string(sample);
            let doc = format!("v = {encoded}\n");
            let table: toml::Table = doc.parse().unwrap();
            assert_eq!(table["v"].as_str(), Some(sample));
        }

        let long_comment = format!("a\nb\tc{}", "é".repeat(150));
        let sanitized = comment_text(&long_comment);
        assert!(!sanitized.chars().any(char::is_control));
        assert!(sanitized.len() <= COMMENT_BYTES_MAX);
    }
}
