//! The databases that a project declares (`docs/design/multi-database.md`,
//! "The configuration").

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan};
use oxabl_schema::{SCHEMA0044, SCHEMA0045};
use oxabl_workspace::{PreprocessorConfig, is_logical_name};

/// The databases and aliases of `[workspace.preprocessor]` that oxabl can use.
/// The preprocessor, the worker's database check and the analysis identity read
/// the list as written.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct DeclaredDatabases {
    /// In connection order.
    pub(crate) names: Vec<String>,
    /// Each alias with the position of its database in `names`.
    pub(crate) aliases: Vec<(String, usize)>,
}

/// A warning about the configuration itself, which no file position holds.
pub(crate) fn config_diagnostic(code: &'static str, message: String) -> Diagnostic {
    let span = FileSpan {
        file: FileId::new(0),
        span: Span { start: 0, end: 0 },
    };
    Diagnostic::warning(code, message, span)
}

fn refused(name: &str, key: &str) -> Diagnostic {
    let mut diagnostic = config_diagnostic(
        SCHEMA0044,
        format!(
            "`{}` in [workspace.preprocessor] {key} is not a logical database name; it is ignored",
            name.escape_debug()
        ),
    );
    diagnostic.severity = oxabl_common::Severity::Error;
    diagnostic
}

fn position_of(names: &[String], wanted: &str) -> Option<usize> {
    names
        .iter()
        .position(|name| name.eq_ignore_ascii_case(wanted))
}

/// The usable names of `preprocessor`, and one diagnostic for each entry that
/// is dropped.
pub(crate) fn declared_databases(
    preprocessor: &PreprocessorConfig,
) -> (DeclaredDatabases, Vec<Diagnostic>) {
    let mut declared = DeclaredDatabases::default();
    let mut diagnostics = Vec::new();
    let mut ignore = |message: String| {
        diagnostics.push(config_diagnostic(SCHEMA0045, message));
    };
    let mut refusals = Vec::new();

    for name in preprocessor.databases.iter().flatten() {
        if !is_logical_name(name) {
            refusals.push(refused(name, "databases"));
        } else if position_of(&declared.names, name).is_some() {
            ignore(format!(
                "[workspace.preprocessor] databases lists `{name}` twice; the second entry is ignored"
            ));
        } else {
            declared.names.push(name.clone());
        }
    }

    for (alias, database) in &preprocessor.aliases {
        if let Some(name) = [alias, database].into_iter().find(|n| !is_logical_name(n)) {
            refusals.push(refused(name, "aliases"));
        } else if position_of(&declared.names, alias).is_some() {
            ignore(format!(
                "the alias `{alias}` is also a name of [workspace.preprocessor] databases; \
                 the alias is ignored"
            ));
        } else if declared
            .aliases
            .iter()
            .any(|(earlier, _)| earlier.eq_ignore_ascii_case(alias))
        {
            ignore(format!(
                "[workspace.preprocessor] aliases lists `{alias}` twice; the second entry is ignored"
            ));
        } else if let Some(position) = position_of(&declared.names, database) {
            declared.aliases.push((alias.clone(), position));
        } else {
            ignore(format!(
                "the alias `{alias}` names `{database}`, which is not a name of \
                 [workspace.preprocessor] databases; the alias is ignored"
            ));
        }
    }

    refusals.append(&mut diagnostics);
    (declared, refusals)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn declared(databases: &[&str], aliases: &[(&str, &str)]) -> (DeclaredDatabases, Vec<String>) {
        let preprocessor = PreprocessorConfig {
            databases: Some(databases.iter().map(|name| name.to_string()).collect()),
            aliases: aliases
                .iter()
                .map(|(alias, database)| (alias.to_string(), database.to_string()))
                .collect(),
            ..PreprocessorConfig::default()
        };
        let (declared, diagnostics) = declared_databases(&preprocessor);
        let codes = diagnostics.iter().map(|d| d.code.0.to_string()).collect();
        (declared, codes)
    }

    #[test]
    fn a_name_that_openedge_refuses_is_dropped() {
        let long = "a".repeat(33);
        for name in [
            "", "a/b", "../x", "1ab", "_ab", "a.b", "a{b", "a}b", "a\\b", "a b", "a\nb", &long,
        ] {
            let (declared, codes) = declared(&[name, "dbb"], &[]);
            assert_eq!(declared.names, ["dbb"], "{name:?}");
            assert_eq!(codes, [SCHEMA0044], "{name:?}");
        }
    }

    #[test]
    fn a_name_that_openedge_connects_is_kept_as_written() {
        let longest = "a".repeat(32);
        let names = [
            "a#b", "a$b", "a%b", "a&b", "a-b", "a_b", "Ledger", "a1", &longest,
        ];
        let (declared, codes) = declared(&names, &[]);
        assert_eq!(declared.names, names);
        assert_eq!(codes, Vec::<String>::new());
    }

    #[test]
    fn a_second_name_and_a_bad_alias_are_dropped() {
        let (kept, codes) = declared(&["ledger", "LEDGER", "stock"], &[]);
        assert_eq!(kept.names, ["ledger", "stock"]);
        assert_eq!(codes, [SCHEMA0045]);

        for alias in [("Ledger", "stock"), ("app", "zz")] {
            let (kept, codes) = declared(&["ledger", "stock"], &[alias]);
            assert_eq!(kept.aliases, [], "{alias:?}");
            assert_eq!(codes, [SCHEMA0045], "{alias:?}");
        }

        let (kept, codes) = declared(&["ledger"], &[("APP", "ledger"), ("app", "ledger")]);
        assert_eq!(kept.aliases, [("APP".to_string(), 0)]);
        assert_eq!(codes, [SCHEMA0045]);

        for alias in [("a.b", "ledger"), ("app", "a/b")] {
            let (kept, codes) = declared(&["ledger"], &[alias]);
            assert_eq!(kept.aliases, [], "{alias:?}");
            assert_eq!(codes, [SCHEMA0044], "{alias:?}");
        }
    }

    #[test]
    fn an_alias_names_its_database_with_case_ignored() {
        let (kept, codes) = declared(&["ledger", "stock"], &[("dictdb", "STOCK")]);
        assert_eq!(kept.aliases, [("dictdb".to_string(), 1)]);
        assert_eq!(codes, Vec::<String>::new());
    }
}
