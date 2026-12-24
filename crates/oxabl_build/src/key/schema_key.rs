//! What a compile key holds of the database schema
//! (`docs/design/build-tool/compile-key.md`, "The schema section").

use oxabl_pipeline::{ConfigOverrides, ConfigWarning, SchemaLayout, resolve_from_config_deferred};
use oxabl_schema::{SCHEMA0010, SCHEMA0011};
use oxabl_workspace::SchemaKey;

use super::environment::Facts;
use crate::config::BuildWorkspace;

/// An environment where the schema campaign showed that the part of the schema
/// that a unit can name is enough.
struct Proven {
    /// The version in `$DLC/version`, whole.
    version: &'static str,
    opsys: &'static str,
    binary_format: &'static str,
    name: &'static str,
}

/// Add a row only after the campaign ran there (`docs/design/build-tool/compile-key.md`,
/// "A proven environment of the schema section").
const PROVEN: &[Proven] = &[Proven {
    version: "12.8.9",
    opsys: "UNIX",
    binary_format: "elf64-x86-64",
    name: "OpenEdge 12.8.9 on Linux x86-64",
}];

/// The code pages where no byte of a name has another reading: no double-byte
/// code page, and no byte above 127 that folds to an ASCII letter.
const CODE_PAGES: &[&str] = &["utf-8", "iso8859-1", "iso8859-15", "1252", "ibm850"];

/// The names of the environments where a key holds a part of the schema.
pub fn proven_environments() -> impl Iterator<Item = &'static str> {
    PROVEN.iter().map(|proven| proven.name)
}

/// Why the keys of the environment of `facts` hold the whole schema although the
/// project asks for a part of it; `None` when they do not.
pub fn whole_reason(setting: SchemaKey, facts: &Facts) -> Option<String> {
    if setting == SchemaKey::Whole {
        return None;
    }
    environment_doubt(facts).map(|doubt| format!("schema keys hold the whole schema: {doubt}"))
}

fn environment_doubt(facts: &Facts) -> Option<String> {
    let version = facts.get("dlc_version");
    let number = version
        .strip_prefix("OpenEdge Release ")
        .and_then(|rest| rest.split_whitespace().next())
        .unwrap_or_default();
    let (opsys, binary_format) = (facts.get("opsys"), facts.get("binary_format"));
    let proven = PROVEN.iter().any(|proven| {
        number == proven.version && opsys == proven.opsys && binary_format == proven.binary_format
    });
    if !proven {
        let format = match binary_format {
            "" => "another binary format",
            format => format,
        };
        return Some(format!(
            "a part of the schema is proven only on {}, and this is {} on {opsys} ({format})",
            proven_environments().collect::<Vec<_>>().join(", "),
            version.trim_end(),
        ));
    }
    for name in ["cpinternal", "cpstream"] {
        let page = facts.get(name);
        if !CODE_PAGES
            .iter()
            .any(|known| known.eq_ignore_ascii_case(page))
        {
            return Some(format!(
                "a part of the schema is proven only for the code pages {}, and -{name} is {page}",
                CODE_PAGES.join(", "),
            ));
        }
    }
    let other = facts
        .databases
        .iter()
        .find(|database| !database.dbtype.eq_ignore_ascii_case("PROGRESS"))?;
    Some(format!(
        "database {} is {}, and a part of the schema is proven only for PROGRESS",
        other.ldb, other.dbtype
    ))
}

/// [`whole_reason`] from the `.df` files: the project must describe each
/// connected database, and every file must load whole. This reads the files.
pub fn schema_file_reason(workspace: &BuildWorkspace, facts: &Facts) -> Option<String> {
    let settings = &workspace.settings;
    let overrides = ConfigOverrides {
        dlc_sources: settings.dlc.clone(),
        ..ConfigOverrides::from_environment()
    };
    let (mut pipeline, _) =
        resolve_from_config_deferred(&workspace.config, &settings.root, &overrides);
    let warnings = pipeline.load_schema(&workspace.config, &settings.root, &overrides);
    let listed = &workspace.config.workspace.preprocessor.databases;
    let described: Vec<String> = match &pipeline.schema_layout {
        SchemaLayout::Multi(multi) => multi
            .databases
            .iter()
            .filter(|database| !database.files.is_empty())
            .map(|database| database.name.clone())
            .collect(),
        SchemaLayout::Single => match listed.as_deref() {
            // All files describe the only database, whatever their names are.
            Some([only]) if !pipeline.schema_files.is_empty() => vec![only.clone()],
            _ => pipeline
                .schema_files
                .iter()
                .filter_map(|file| file.file_stem())
                .map(|stem| stem.to_string_lossy().into_owned())
                .collect(),
        },
    };
    file_doubt(&warnings, &described, facts)
        .map(|doubt| format!("schema keys hold the whole schema: {doubt}"))
}

fn file_doubt(warnings: &[ConfigWarning], described: &[String], facts: &Facts) -> Option<String> {
    for warning in warnings {
        match warning {
            // A duplicate is the normal merge of the files: each one loaded.
            ConfigWarning::Schema(diagnostic)
                if ![SCHEMA0010, SCHEMA0011].contains(&diagnostic.code.0) =>
            {
                return Some(format!("{}: {}", diagnostic.code.0, diagnostic.message));
            }
            ConfigWarning::SchemaPath(message) => return Some(message.clone()),
            _ => {}
        }
    }
    let missing = facts.databases.iter().find(|database| {
        !described
            .iter()
            .any(|name| name.eq_ignore_ascii_case(&database.ldb))
    })?;
    Some(format!(
        "no file of [workspace.schema] describes the database {}",
        missing.ldb
    ))
}

#[cfg(test)]
mod tests {
    use super::super::environment::{DatabaseInfo, FIELD_NAMES};
    use super::*;

    const RELEASE: &str = "OpenEdge Release 12.8.9 as of Mon Jan  1 00:00:00 EST 2026";

    fn facts(changed: &[(&str, &str)], databases: &[(&str, &str)]) -> Facts {
        let lines = FIELD_NAMES.iter().map(|name| {
            let proven = match *name {
                "dlc_version" => RELEASE,
                "opsys" => "UNIX",
                "binary_format" => "elf64-x86-64",
                "cpinternal" => "iso8859-1",
                "cpstream" => "UTF-8",
                _ => "",
            };
            let value = changed
                .iter()
                .find(|(changed, _)| changed == name)
                .map_or(proven, |(_, value)| value);
            (name.to_string(), value.to_string())
        });
        let databases = databases
            .iter()
            .zip(1..)
            .map(|((ldb, dbtype), number)| DatabaseInfo {
                number,
                ldb: ldb.to_string(),
                dbtype: dbtype.to_string(),
                aliases: Vec::new(),
            });
        Facts::new(lines.collect(), databases.collect()).unwrap()
    }

    #[test]
    fn only_a_proven_environment_holds_a_part_of_the_schema() {
        let proven = facts(&[], &[("sports", "PROGRESS")]);
        assert_eq!(whole_reason(SchemaKey::Unit, &proven), None);
        let other: [(&str, &str, &str); 7] = [
            ("dlc_version", "OpenEdge Release 12.8.10 as of", "12.8.10"),
            ("dlc_version", "OpenEdge Release 12.2", "12.2"),
            ("dlc_version", "", "proven only on"),
            ("opsys", "WIN32", "WIN32"),
            ("binary_format", "", "another binary format"),
            ("cpinternal", "shift-jis", "-cpinternal is shift-jis"),
            ("cpstream", "big-5", "-cpstream is big-5"),
        ];
        for (field, value, named) in other {
            let facts = facts(&[(field, value)], &[("sports", "PROGRESS")]);
            let reason = whole_reason(SchemaKey::Unit, &facts).unwrap_or_default();
            assert!(reason.contains(named), "{field}={value}: {reason}");
            assert_eq!(whole_reason(SchemaKey::Whole, &facts), None, "{field}");
        }
        let foreign = facts(&[], &[("sports", "PROGRESS"), ("orders", "ORACLE")]);
        let reason = whole_reason(SchemaKey::Unit, &foreign).unwrap_or_default();
        assert!(reason.contains("orders is ORACLE"), "{reason}");
    }

    #[test]
    fn every_database_needs_files_that_load_whole() {
        let connected = facts(&[], &[("sports", "PROGRESS"), ("orders", "PROGRESS")]);
        let both = ["Sports".to_string(), "orders".to_string()];
        assert_eq!(file_doubt(&[], &both, &connected), None);
        let reason = file_doubt(&[], &both[..1], &connected).unwrap_or_default();
        assert!(reason.contains("database orders"), "{reason}");
        let path = ConfigWarning::SchemaPath("`schema` matched no .df files".to_string());
        assert!(file_doubt(&[path], &both, &connected).is_some());
    }
}
