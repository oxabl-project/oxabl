//! `oxabl db classify`: suggest entries of `[workspace.schema.classes]` from
//! the names and descriptions of the fields. A person confirms them, so the
//! command prints and writes nothing.

use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;
use std::process::ExitCode;

use oxabl_common::FieldClass;
use oxabl_pipeline::{ConfigOverrides, PipelineConfig};
use oxabl_schema::{Field, SchemaType};

#[derive(clap::Args)]
pub struct ClassifyArgs {
    /// A directory or file of the workspace.
    #[arg(default_value = ".")]
    path: PathBuf,
}

/// A word, or two words that stand next to each other, written as one.
const SIGNS: [(FieldClass, &[&str]); 4] = [
    (
        FieldClass::Pii,
        &[
            "address",
            "birth",
            "birthdate",
            "birthday",
            "dob",
            "email",
            "emailaddress",
            "emails",
            "firstname",
            "gender",
            "lastname",
            "mobile",
            "nationality",
            "passport",
            "phone",
            "postalcode",
            "postcode",
            "socialsecurity",
            "ssn",
            "surname",
            "taxid",
            "telephone",
            "zipcode",
        ],
    ),
    (
        FieldClass::Secret,
        &[
            "apikey",
            "encryptionkey",
            "privatekey",
            "secret",
            "secrets",
            "token",
        ],
    ),
    (
        FieldClass::Financial,
        &[
            "accountno",
            "accountnum",
            "accountnumber",
            "bankaccount",
            "cardno",
            "cardnum",
            "cardnumber",
            "creditcard",
            "creditlimit",
            "cvc",
            "cvv",
            "iban",
            // `routing` alone is a step of manufacturing as often as a bank.
            "bankrouting",
            "routingno",
            "routingnum",
            "routingnumber",
            "salary",
            "wage",
            "wages",
        ],
    ),
    (
        FieldClass::Credential,
        &[
            "credential",
            "credentials",
            "passcode",
            "passphrase",
            "password",
            "passwords",
            "passwd",
            "pin",
            "pincode",
            "pwd",
        ],
    ),
];

/// A name with one of these words is text about a value, or a setting.
const ABOUT: [&str; 17] = [
    "caption", "count", "error", "flag", "format", "hint", "label", "length", "max", "message",
    "min", "pattern", "policy", "prompt", "required", "title", "type",
];

pub fn run(args: &ClassifyArgs) -> ExitCode {
    let overrides = ConfigOverrides::from_environment();
    let (config, warnings) = PipelineConfig::resolve(&args.path, &overrides);
    if let Some(message) = crate::config_error(&warnings) {
        eprintln!("error: {message}");
        return ExitCode::from(2);
    }
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    if !config.schema_loaded {
        eprintln!("error: no schema is loaded: name `.df` files under [workspace.schema]");
        return ExitCode::from(2);
    }
    print!("{}", suggestions(&config));
    ExitCode::SUCCESS
}

fn suggestions(config: &PipelineConfig) -> String {
    let mut found: [Vec<(String, &str)>; 4] = Default::default();
    for (index, (class, signs)) in SIGNS.iter().enumerate() {
        found[index] = patterns_of(config, *class, signs);
    }

    if found.iter().all(Vec::is_empty) {
        return "# No unclassified field looks sensitive by its name or description.\n".to_string();
    }
    let mut text = "# Suggested from the names and descriptions of the fields. Check each \
                    one.\n[workspace.schema.classes]\n"
        .to_string();
    for ((class, _), fields) in SIGNS.iter().zip(found) {
        if fields.is_empty() {
            continue;
        }
        text.push_str(class.name());
        text.push_str(" = [\n");
        for (name, source) in fields {
            // A TOML basic string.
            let name = name.replace('\\', "\\\\").replace('"', "\\\"");
            text.push_str(&format!("  \"{name}\",  # {source}\n"));
        }
        text.push_str("]\n");
    }
    text
}

/// One `Table.Field` of the schema in one database that has it.
struct Holder<'a> {
    /// `Table.Field`, without the database.
    pattern: String,
    /// The table as output names it, with its database where there are two.
    table: &'a str,
    /// Where the sign was found, unless the field has the class already.
    sign: Option<&'static str>,
    classified: bool,
}

/// The patterns that give `class` to the fields that have one of `signs` and
/// not the class. A pattern names its database only where another database
/// holds the same table and field, and that one is not sensitive.
fn patterns_of(
    config: &PipelineConfig,
    class: FieldClass,
    signs: &[&str],
) -> Vec<(String, &'static str)> {
    let schema = &config.schema;
    let classified = config.lint_severities.field_classes();
    let mut holders = Vec::new();
    for (id, table) in schema.tables() {
        let label = schema.qualified_name(id);
        for field in &table.fields {
            let have = classified.of(label, &field.display_name).contains(class);
            holders.push(Holder {
                pattern: format!("{}.{}", table.display_name, field.display_name),
                table: label,
                sign: sign_of(field, signs).filter(|_| !have),
                classified: have,
            });
        }
    }
    // The sort is stable: the fields of a table keep their order.
    holders.sort_by_cached_key(|holder| {
        let table = holder
            .pattern
            .split_once('.')
            .map_or("", |(table, _)| table);
        table.to_string()
    });

    let mut every: BTreeMap<String, bool> = BTreeMap::new();
    for holder in &holders {
        *every
            .entry(holder.pattern.to_ascii_lowercase())
            .or_insert(true) &= holder.classified || holder.sign.is_some();
    }
    let mut written = BTreeSet::new();
    let mut patterns = Vec::new();
    for holder in holders {
        let Some(sign) = holder.sign else { continue };
        let pattern = match holder.table.rsplit_once('.') {
            Some((database, _)) if !every[&holder.pattern.to_ascii_lowercase()] => {
                format!("{database}.{}", holder.pattern)
            }
            _ => holder.pattern,
        };
        if written.insert(pattern.to_ascii_lowercase()) {
            patterns.push((pattern, sign));
        }
    }
    patterns
}

/// Where the sign was found: `name` or `description`.
fn sign_of(field: &Field, signs: &[&str]) -> Option<&'static str> {
    // A logical field says whether something holds, not what it is.
    if field.data_type == SchemaType::Logical {
        return None;
    }
    let name = words(&field.display_name);
    if name.iter().any(|word| ABOUT.contains(&word.as_str())) {
        return None;
    }
    if has_sign(&name, signs) {
        return Some("name");
    }
    let description = words(field.description.as_deref()?);
    has_sign(&description, signs).then_some("description")
}

fn has_sign(words: &[String], signs: &[&str]) -> bool {
    words.iter().any(|word| signs.contains(&word.as_str()))
        || words
            .windows(2)
            .any(|pair| signs.contains(&pair.concat().as_str()))
}

/// The words of a name or a text, in lower case. A word ends at a byte that is
/// not a letter and before a capital that follows a small letter, or that
/// starts a new word after capitals (`SSNValue`).
fn words(text: &str) -> Vec<String> {
    let chars: Vec<char> = text.chars().collect();
    let mut words = Vec::new();
    let mut word = String::new();
    for (i, &c) in chars.iter().enumerate() {
        if !c.is_alphabetic() {
            if !word.is_empty() {
                words.push(std::mem::take(&mut word));
            }
            continue;
        }
        let before = i.checked_sub(1).map(|p| chars[p]);
        let starts = c.is_uppercase()
            && (before.is_some_and(char::is_lowercase)
                || (before.is_some_and(char::is_uppercase)
                    && chars.get(i + 1).is_some_and(|n| n.is_lowercase())));
        if starts && !word.is_empty() {
            words.push(std::mem::take(&mut word));
        }
        word.extend(c.to_lowercase());
    }
    if !word.is_empty() {
        words.push(word);
    }
    words
}
