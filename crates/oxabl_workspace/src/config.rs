use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use oxabl_common::{FieldClass, LintLayer, LintSeverityMap, SecurityPolicy, Severity};
use oxabl_style::StyleGuide;
use schemars::JsonSchema;
use schemars::r#gen::SchemaGenerator;
use schemars::schema::{InstanceType, Metadata, Schema, SchemaObject};
use serde::{Deserialize, Serialize};

use crate::build_config::BuildConfig;
use crate::dotnet_config::DotnetConfig;
use crate::routes_config::RoutesConfig;
use crate::run_config::RunConfig;

/// Top-level configuration deserialized from `oxabl.toml`.
///
/// An unknown top-level table is an error, so a misspelled `[biuld]` is not a
/// silent no-op.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct WorkspaceConfig {
    pub workspace: WorkspaceSection,

    /// How `oxabl build` keeps state and compiles (`[build]`).
    #[serde(default)]
    pub build: BuildConfig,

    /// What differs when `oxabl run` starts a session for a person
    /// (`[run]`).
    #[serde(default)]
    pub run: RunConfig,

    /// Where the catalog of .NET types comes from (`[dotnet]`).
    #[serde(default)]
    pub dotnet: DotnetConfig,

    /// Where the API model finds the HTTP routes (`[routes]`).
    #[serde(default)]
    pub routes: RoutesConfig,
}

/// The `[workspace]` section of `oxabl.toml`.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct WorkspaceSection {
    /// Human-readable project name.
    pub name: String,

    /// Source file locations and include paths.
    #[serde(default)]
    pub sources: SourcesConfig,

    /// Package declarations for `$LIB:<name>` procedure libraries
    /// (`[workspace.libraries]`).
    #[serde(default)]
    pub libraries: BTreeMap<String, LibraryConfig>,

    /// Optional schema (`.df`) file declarations.
    #[serde(default)]
    pub schema: SchemaConfig,

    /// Lint rule groups, severities and per-directory overrides
    /// (`[workspace.lint]`).
    #[serde(default)]
    #[schemars(schema_with = "lint_config_schema")]
    pub lint: LintConfig,

    /// Formatter style rules (`[workspace.style]`).
    ///
    /// An optional `preset` key (`oestandards` or `consultingwerk`) seeds the
    /// guide, and every other key of the table overrides it. Without `preset`,
    /// a partial table fills unspecified fields from
    /// [`StyleGuide::default_base`], and an absent section yields
    /// `default_base()`. An unknown key or preset name is a hard parse error.
    #[serde(default, deserialize_with = "deserialize_style")]
    #[schemars(schema_with = "style_schema")]
    pub style: StyleGuide,

    /// The compile environment the preprocessor reports through its predefined
    /// names (`[workspace.preprocessor]`).
    #[serde(default)]
    pub preprocessor: PreprocessorConfig,

    /// Which oxabl features the project uses (`[workspace.features]`).
    #[serde(default)]
    pub features: FeaturesConfig,

    /// How `oxabl check` treats its `--baseline` file
    /// (`[workspace.baseline]`).
    #[serde(default)]
    pub baseline: BaselineConfig,

    /// What `oxabl unused` leaves out (`[workspace.unused]`).
    #[serde(default)]
    pub unused: UnusedConfig,
}

/// The `[workspace.unused]` table: the entry points that something outside the
/// workspace calls. `oxabl unused` does not report them. The files that
/// `[build].entry_classes` lists are entry files too.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct UnusedConfig {
    /// Files whose routines and members are entry points, as globs relative to
    /// the workspace root, as `[workspace.sources].exclude`.
    pub entry_files: Vec<String>,
    /// Names of routines and members that are entry points, as globs, in any
    /// case, such as `local-*`.
    pub entry_names: Vec<String>,
}

/// The `[workspace.baseline]` table.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BaselineConfig {
    /// Fail an `oxabl check --baseline` run when the file holds an entry for a
    /// finding that is fixed, as `--ratchet` does. A run without `--baseline`
    /// ignores it. Default `false`.
    pub ratchet: bool,
}

/// The schema of `[workspace.style]`: the guide's own schema with the `preset`
/// key added, because `preset` is read before the guide and is not a field of
/// it.
fn style_schema(generator: &mut SchemaGenerator) -> Schema {
    let schema = generator.subschema_for::<StyleGuide>();
    let preset = Schema::Object(SchemaObject {
        metadata: Some(Box::new(Metadata {
            description: Some(
                "Start from a named preset; the other keys of the table override it.".into(),
            ),
            ..Metadata::default()
        })),
        instance_type: Some(InstanceType::String.into()),
        enum_values: Some(STYLE_PRESETS.iter().map(|n| (*n).into()).collect()),
        ..SchemaObject::default()
    });
    if let Some(Schema::Object(definition)) = generator.definitions_mut().get_mut("StyleGuide") {
        definition
            .object()
            .properties
            .insert("preset".into(), preset);
    }
    schema
}

/// Names of the presets `[workspace.style] preset` accepts.
const STYLE_PRESETS: [&str; 2] = ["oestandards", "consultingwerk"];

/// The presets that `[workspace.style] preset` names, as the typed parse reads
/// them, so that a wrong name is reported at its own line.
#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(rename_all = "lowercase")]
enum StylePreset {
    Oestandards,
    Consultingwerk,
}

/// Read `[workspace.style]` as a [`StyleGuide`], with every key checked and
/// reported at its own place in the file. The table may also hold a `preset`
/// key: it is checked here and left out of the guide, and
/// [`WorkspaceConfig::apply_style_preset`] applies it from the raw table.
fn deserialize_style<'de, D>(deserializer: D) -> Result<StyleGuide, D::Error>
where
    D: serde::Deserializer<'de>,
{
    deserializer.deserialize_map(StyleVisitor)
}

struct StyleVisitor;

impl<'de> serde::de::Visitor<'de> for StyleVisitor {
    type Value = StyleGuide;

    fn expecting(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.write_str("a table of style settings")
    }

    fn visit_map<A: serde::de::MapAccess<'de>>(self, map: A) -> Result<StyleGuide, A::Error> {
        StyleGuide::deserialize(serde::de::value::MapAccessDeserializer::new(
            WithoutPreset { inner: map },
        ))
    }
}

/// A map that hides the `preset` key from the guide's own parse. The key and
/// its value still go through the deserializer of the file, so an unknown name
/// or a value of the wrong type carries its place in the file, as every other
/// key of the table does.
struct WithoutPreset<A> {
    inner: A,
}

impl<'de, A: serde::de::MapAccess<'de>> serde::de::MapAccess<'de> for WithoutPreset<A> {
    type Error = A::Error;

    fn next_key_seed<K: serde::de::DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, A::Error> {
        let mut slot = Some(seed);
        loop {
            let mut is_preset = false;
            let key = self.inner.next_key_seed(KeyUnlessPreset {
                slot: &mut slot,
                is_preset: &mut is_preset,
            });
            if !is_preset {
                return key;
            }
            self.inner.next_value::<StylePreset>()?;
        }
    }

    fn next_value_seed<V: serde::de::DeserializeSeed<'de>>(
        &mut self,
        seed: V,
    ) -> Result<V::Value, A::Error> {
        self.inner.next_value_seed(seed)
    }
}

/// Gives a key to the guide's seed, except `preset`: that one is only noted,
/// and ends the key's parse with an error that the caller drops.
struct KeyUnlessPreset<'a, K> {
    slot: &'a mut Option<K>,
    is_preset: &'a mut bool,
}

impl<'de, K: serde::de::DeserializeSeed<'de>> serde::de::DeserializeSeed<'de>
    for KeyUnlessPreset<'_, K>
{
    type Value = K::Value;

    fn deserialize<D: serde::Deserializer<'de>>(self, d: D) -> Result<K::Value, D::Error> {
        d.deserialize_str(self)
    }
}

impl<'de, K: serde::de::DeserializeSeed<'de>> serde::de::Visitor<'de> for KeyUnlessPreset<'_, K> {
    type Value = K::Value;

    fn expecting(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.write_str("a key")
    }

    fn visit_str<E: serde::de::Error>(self, key: &str) -> Result<K::Value, E> {
        if key == "preset" {
            *self.is_preset = true;
            return Err(E::custom("preset"));
        }
        match self.slot.take() {
            Some(seed) => seed.deserialize(serde::de::value::StrDeserializer::<E>::new(key)),
            None => Err(E::custom("key read twice")),
        }
    }
}

/// The `[workspace.features]` table: switches for what oxabl does in a project.
///
/// Both default to `true`. An unknown key is a hard error, so a misspelled
/// switch does not leave a feature on.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize, JsonSchema, Hash)]
#[serde(default, deny_unknown_fields)]
pub struct FeaturesConfig {
    /// Every diagnostic oxabl reports for a source file (parse, preprocessor,
    /// semantic and lint findings), and the code lenses of the effect rules.
    /// In `oxabl check` this turns the diagnostics channel off. Default `true`.
    pub diagnostics: bool,

    /// Formatting, so also format on save. In `oxabl check` this turns the
    /// format-drift channel off, and `oxabl format` refuses to run. Default
    /// `true`.
    pub format: bool,
}

impl Default for FeaturesConfig {
    fn default() -> Self {
        FeaturesConfig {
            diagnostics: true,
            format: true,
        }
    }
}

impl FeaturesConfig {
    /// Both features off: what a client that cannot read `oxabl.toml` uses, so
    /// a project that turned a feature off never gets it back from a typo.
    pub const OFF: FeaturesConfig = FeaturesConfig {
        diagnostics: false,
        format: false,
    };
}

/// A user-facing severity level for a lint rule (`[workspace.lint]`).
///
/// `off` disables the rule; the other levels map 1:1 to
/// [`oxabl_common::Severity`] and hence to LSP `DiagnosticSeverity`. `warning`
/// is accepted as another spelling of `warn`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum LintSeverity {
    Off,
    Hint,
    Info,
    #[serde(alias = "warning")]
    Warn,
    Error,
}

impl LintSeverity {
    /// Lower to the application form: `None` for `off`, else the mapped
    /// [`Severity`].
    pub fn to_severity(self) -> Option<Severity> {
        match self {
            LintSeverity::Off => None,
            LintSeverity::Hint => Some(Severity::Hint),
            LintSeverity::Info => Some(Severity::Info),
            LintSeverity::Warn => Some(Severity::Warning),
            LintSeverity::Error => Some(Severity::Error),
        }
    }
}

impl JsonSchema for LintSeverity {
    fn schema_name() -> String {
        "LintSeverity".to_string()
    }

    // Hand-written so the `warning` alias is offered too; the derive lists
    // variant names only.
    fn json_schema(_: &mut SchemaGenerator) -> Schema {
        SchemaObject {
            metadata: Some(Box::new(Metadata {
                description: Some("Severity of a lint rule; `off` disables it.".to_string()),
                ..Default::default()
            })),
            instance_type: Some(InstanceType::String.into()),
            enum_values: Some(
                ["off", "hint", "info", "warn", "warning", "error"]
                    .into_iter()
                    .map(|v| serde_json::Value::String(v.to_string()))
                    .collect(),
            ),
            ..Default::default()
        }
        .into()
    }
}

/// The `[workspace.lint]` schema, with every key not otherwise declared typed
/// as a [`LintSeverity`].
///
/// The rule keys are a flattened map, and schemars 0.8 drops a flattened map's
/// `additionalProperties` when it merges it into the parent, so it is put back
/// on the two generated definitions here.
fn lint_config_schema(generator: &mut SchemaGenerator) -> Schema {
    let schema = generator.subschema_for::<LintConfig>();
    let severity = generator.subschema_for::<LintSeverity>();
    for name in ["LintConfig", "LintOverride"] {
        if let Some(Schema::Object(definition)) = generator.definitions_mut().get_mut(name) {
            definition.object().additional_properties = Some(Box::new(severity.clone()));
        }
    }
    schema
}

/// Rule and group settings shared by `[workspace.lint]` and each of its
/// `[[workspace.lint.overrides]]` entries.
///
/// Every key other than `enable`, `disable` (and `files` / `overrides`) names a
/// rule, by code (`LINT0002`, `CL001`) or kebab name (`unused-variable`),
/// case-insensitively. Names the rule registry does not know are reported as
/// config warnings by the pipeline, not rejected here.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, rename_all = "kebab-case")]
pub struct LintRuleSettings {
    /// Rule groups to turn on, for example `["strict.calls"]`. A dotted prefix
    /// selects every group under it: `"strict"` turns on every `strict.*` group.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub enable: Vec<String>,

    /// Rule groups to turn off. Applied after `enable` in the same table.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub disable: Vec<String>,

    /// Per-rule severity, keyed by code or kebab name. A severity turns the rule
    /// on even when its group is off; `off` turns it off.
    #[serde(flatten)]
    pub rules: BTreeMap<String, LintSeverity>,
}

impl LintRuleSettings {
    fn to_layer(&self) -> LintLayer {
        let mut layer = LintLayer::new();
        for group in &self.enable {
            layer.enable_group(group);
        }
        for group in &self.disable {
            layer.disable_group(group);
        }
        for (rule, severity) in &self.rules {
            layer.set_rule(rule, severity.to_severity());
        }
        layer
    }
}

/// One `[[workspace.lint.overrides]]` entry: settings for the files that match
/// `files`. An entry with no `files` applies to nothing.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, rename_all = "kebab-case")]
pub struct LintOverride {
    /// Glob patterns relative to the directory holding `oxabl.toml`, written
    /// with `/` and matched case-insensitively. `*` stays inside one directory,
    /// `**` crosses directories, and a pattern that matches a directory selects
    /// every file under it.
    pub files: Vec<String>,

    /// The settings for matching files.
    #[serde(flatten)]
    pub settings: LintRuleSettings,
}

/// The `[workspace.lint]` table: which rule groups run, per-rule severities,
/// and per-directory overrides.
///
/// Precedence, lowest first: each rule's default, then this table, then every
/// override whose `files` match, in file order — a later override wins over an
/// earlier one, so list broad patterns before narrow ones. Within one table a
/// rule's own setting beats a group toggle, and `disable` beats `enable`. A
/// group toggle turns rules on or off but keeps the severity an earlier table
/// chose.
///
/// A group toggle in an override replaces an explicit setting for a rule in
/// `[workspace.lint]` (an override is more specific than the global table),
/// but not one made by the same or an earlier override: overrides rank equal,
/// so a rule's own setting there stands against any later group toggle. A
/// later rule setting always wins. For example, with `CL001 = "off"` in
/// `[workspace.lint]`, an override that enables `strict.calls` turns `CL001`
/// on for its files; with `CL001 = "off"` in an override for `a/**`, a later
/// override for `**/*.p` that enables `strict.calls` leaves `CL001` off.
///
/// An override with no `files` patterns, or only invalid ones, applies to no
/// file and is reported as a warning.
///
/// The `default` group (the `LINT` rules) is always on: it cannot be toggled as
/// a group, but each of its rules can be set to `off`. The `strict.*`,
/// `schema`, `style` and `security` groups are off until enabled. `"strict"`
/// turns on only the `strict.*` groups.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, rename_all = "kebab-case")]
pub struct LintConfig {
    /// Global settings.
    #[serde(flatten)]
    pub settings: LintRuleSettings,

    /// Per-directory or per-file settings, applied in order after the global
    /// ones.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub overrides: Vec<LintOverride>,

    /// What the rules of the `security` group allow. One table for the whole
    /// workspace: an override cannot change it.
    #[serde(skip_serializing_if = "SecurityConfig::is_empty")]
    pub security: SecurityConfig,
}

/// The `[workspace.lint.security]` table. A list of files is a list of globs
/// with the syntax of the `files` of an override.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields, rename_all = "kebab-case")]
pub struct SecurityConfig {
    /// Files that may use `DISABLE TRIGGERS` (`triggers-disabled`).
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub disable_triggers: Vec<String>,
    /// For a table name or a pattern such as `Account*`, the files that may
    /// write it (`table-write-policy`). An empty list allows no file. With two
    /// or more databases a key may also be `db.table`, with a logical name or
    /// an alias; a key with no database names the table of each database.
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    pub writers: BTreeMap<String, Vec<String>>,
}

impl SecurityConfig {
    fn is_empty(&self) -> bool {
        self.disable_triggers.is_empty() && self.writers.is_empty()
    }
}

/// A problem in the `files` of a `[[workspace.lint.overrides]]` entry that makes
/// the entry, or one pattern of it, apply to nothing: a pattern that is not a
/// valid glob, or an entry with no pattern at all.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RejectedLintPattern {
    /// The `[workspace.lint.security]` key that holds the pattern, or `None`
    /// for a pattern of an override.
    pub security_key: Option<&'static str>,
    /// The pattern as written. Empty when the entry has no `files` patterns
    /// or the pattern is itself empty.
    pub pattern: String,
    /// Why it was rejected.
    pub reason: String,
}

impl LintConfig {
    /// Lower to the pipeline's [`LintSeverityMap`] with override patterns
    /// anchored at `root`, the directory holding `oxabl.toml`. Invalid patterns
    /// are dropped and returned. An entry with no `files` patterns applies to
    /// no file; it is dropped and returned with an empty `pattern`.
    pub fn to_severity_map_at(&self, root: &Path) -> (LintSeverityMap, Vec<RejectedLintPattern>) {
        let mut map = LintSeverityMap::new();
        *map.base_mut() = self.settings.to_layer();
        let mut rejected = Vec::new();
        for entry in &self.overrides {
            if entry.files.is_empty() {
                rejected.push(RejectedLintPattern {
                    security_key: None,
                    pattern: String::new(),
                    reason: "the override has no `files` patterns, so it applies to no file"
                        .to_string(),
                });
            }
            rejected.extend(
                map.add_scope(root, &entry.files, entry.settings.to_layer())
                    .into_iter()
                    .map(|(pattern, reason)| RejectedLintPattern {
                        security_key: None,
                        pattern,
                        reason,
                    }),
            );
        }
        let mut policy = SecurityPolicy::new(root);
        rejected.extend(
            policy
                .allow_disable_triggers(&self.security.disable_triggers)
                .into_iter()
                .map(|(pattern, reason)| RejectedLintPattern {
                    security_key: Some("disable-triggers"),
                    pattern,
                    reason,
                }),
        );
        for (table, files) in &self.security.writers {
            rejected.extend(policy.allow_writers(table, files).into_iter().map(
                |(pattern, reason)| RejectedLintPattern {
                    security_key: Some("writers"),
                    pattern,
                    reason,
                },
            ));
        }
        // An empty policy stays the default one, so that a configuration with
        // no security keys is the same value wherever its root is.
        if !policy.is_empty() {
            map.set_security_policy(policy);
        }
        (map, rejected)
    }

    /// [`to_severity_map_at`](Self::to_severity_map_at) with no root: override
    /// patterns match the path exactly as a caller passes it.
    pub fn to_severity_map(&self) -> LintSeverityMap {
        self.to_severity_map_at(Path::new("")).0
    }

    /// Set one rule by code or kebab name in the global settings.
    pub fn set_rule(&mut self, rule: &str, severity: LintSeverity) {
        self.settings.rules.insert(rule.to_string(), severity);
    }

    /// Every rule selector written anywhere in the table, in file order.
    pub fn rule_selectors(&self) -> impl Iterator<Item = &str> {
        std::iter::once(&self.settings)
            .chain(self.overrides.iter().map(|o| &o.settings))
            .flat_map(|s| s.rules.keys().map(String::as_str))
    }

    /// Every group selector written anywhere in the table (`enable` and
    /// `disable`), in file order.
    pub fn group_selectors(&self) -> impl Iterator<Item = &str> {
        std::iter::once(&self.settings)
            .chain(self.overrides.iter().map(|o| &o.settings))
            .flat_map(|s| s.enable.iter().chain(&s.disable).map(String::as_str))
    }
}

/// The `[workspace.preprocessor]` table: the compile environment behind the
/// AVM's predefined preprocessor names.
///
/// The AVM answers `{&OPSYS}`, `{&WINDOW-SYSTEM}`, `{&BATCH-MODE}`,
/// `{&PROCESS-ARCHITECTURE}` and `{&PROVERSION}` from the machine it compiles
/// on. A static analyzer has no such machine, so the environment is stated here
/// and every `&IF` over one of these names is decided against it. The defaults
/// describe a 64-bit Unix batch compile with a character (TTY) UI; set the keys
/// to describe the environment your code is really compiled in. The editor
/// dims an inactive branch only on a key that is set.
///
/// `{&FILE-NAME}`, `{&LINE-NUMBER}` and `{&SEQUENCE}` are computed from the
/// source and take no configuration.
///
/// The `DBTYPE`, `CONNECTED` and `LDBNAME` functions of an `&IF` ask which
/// databases are connected, which only a compile knows. `databases` states them;
/// without it the `[workspace.schema]` file names stand in, as a partial list.
///
/// Container-level `#[serde(default)]` lets a partial table fall back per key,
/// and `deny_unknown_fields` makes a misspelled key a hard error rather than a
/// silently wrong branch.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize, JsonSchema, Hash)]
#[serde(default, deny_unknown_fields, rename_all = "kebab-case")]
pub struct PreprocessorConfig {
    /// Value of `{&OPSYS}`: `UNIX` or `WIN32`. Default `UNIX`.
    pub opsys: String,

    /// Value of `{&WINDOW-SYSTEM}`: `TTY` or `MS-WINDOWS`. Default `TTY`.
    pub window_system: String,

    /// Whether the compile is a batch compile; `{&BATCH-MODE}` expands to `yes`
    /// or `no`. Default `true`.
    pub batch_mode: bool,

    /// Value of `{&PROCESS-ARCHITECTURE}`: `32` or `64`. Default `64`.
    pub process_architecture: u32,

    /// Value of `{&PROVERSION}` and of the `PROVERSION` function, for example
    /// `"12.8"`. There is no default: the version is not something a tool can
    /// guess. While it is unset, an `&IF` condition that reads either form
    /// raises `PREPROC009` instead of silently deciding against an empty string.
    pub proversion: Option<String>,

    /// The logical names of the databases connected when the code compiles, in
    /// the order of connection. The `DBTYPE`, `CONNECTED` and `LDBNAME` functions
    /// of an `&IF` answer from this list, so `DBTYPE("ledger") NE ?` is true when
    /// `ledger` is listed. The list is complete: a name that is not in it is not
    /// connected, so `DBTYPE` answers `?` and `CONNECTED` answers false. Use `[]`
    /// for a compile with no database connected. `DICTDB`, the alias the AVM gives
    /// the first connected database, answers as the first name in the list.
    ///
    /// When the key is absent, the `[workspace.schema]` files name the databases:
    /// the file name without `.df` is the logical name, so `schema/ledger.df`
    /// connects `ledger`. A file name can differ from the logical name, and the
    /// files are in the order of `[workspace.schema]`, not of connection. So this
    /// list is not complete and not ordered: a name that is not in it raises
    /// `PREPROC010` instead of deciding that the database is absent, and so do
    /// `LDBNAME("DICTDB")` and `DBTYPE("DICTDB")`. `CONNECTED("DICTDB")` is true
    /// when the list is not empty. Set the key when a logical name
    /// differs from its file name. While neither a list nor a schema is given, an
    /// `&IF` that calls one of these functions raises `PREPROC010` instead of
    /// deciding on a guess.
    pub databases: Option<Vec<String>>,

    /// The logical names that the `[workspace.schema]` files stand for, which the
    /// database functions use when `databases` is absent. Set when the workspace
    /// is resolved, never from `oxabl.toml`.
    #[serde(skip)]
    #[schemars(skip)]
    pub inferred_databases: Option<Vec<String>>,

    /// The `DBTYPE` of a connected database, by logical name, for example
    /// `{ ledger = "ORACLE" }`. A database that is not named here is `PROGRESS`.
    pub database_types: BTreeMap<String, String>,

    /// The aliases that a session creates before it compiles, each with the
    /// logical name of its database, for example `{ app = "ledger" }`.
    /// `LDBNAME`, `DBTYPE` and `CONNECTED` of an alias answer for its database.
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    pub aliases: BTreeMap<String, String>,

    /// Which of the keys with a default the configuration sets. Set when
    /// `oxabl.toml` is read, never from a key of its own.
    #[serde(skip)]
    #[schemars(skip)]
    pub stated: StatedEnvironment,
}

/// The keys of [`PreprocessorConfig`] with a default that the configuration
/// sets. A default describes a common compile, not the one of this project, so
/// a client that shows a branch as decided asks this first.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub struct StatedEnvironment {
    pub opsys: bool,
    pub window_system: bool,
    pub batch_mode: bool,
    pub process_architecture: bool,
}

impl StatedEnvironment {
    /// The keys that `table`, a `[workspace.preprocessor]` table, sets.
    pub fn of(table: &toml::Table) -> StatedEnvironment {
        StatedEnvironment {
            opsys: table.contains_key("opsys"),
            window_system: table.contains_key("window-system"),
            batch_mode: table.contains_key("batch-mode"),
            process_architecture: table.contains_key("process-architecture"),
        }
    }
}

impl Default for PreprocessorConfig {
    fn default() -> Self {
        PreprocessorConfig {
            opsys: "UNIX".to_string(),
            window_system: "TTY".to_string(),
            batch_mode: true,
            process_architecture: 64,
            proversion: None,
            databases: None,
            inferred_databases: None,
            database_types: BTreeMap::new(),
            aliases: BTreeMap::new(),
            stated: StatedEnvironment::default(),
        }
    }
}

/// The packages a `$LIB:<name>` procedure library supplies
/// (`[workspace.libraries]`).
///
/// Declaring a library here states that every class in the library lives
/// under one of `packages`, with no root-level classes. A procedure-only
/// library declares `packages = []`.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct LibraryConfig {
    /// Class package prefixes held by this library (for example `["acme"]`
    /// or `["OpenEdge.Net"]`). A trailing `.` is optional. An empty or
    /// blank entry keeps the library unlisted (fail closed).
    pub packages: Vec<String>,
}

/// The `[workspace.sources]` section.
#[derive(Debug, Clone, Deserialize, Serialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct SourcesConfig {
    /// Directories to walk for ABL *root* files — `.p`, `.w`, `.cls`, and `.v`,
    /// matched case-insensitively. `.i` is deliberately not among them: an
    /// include fragment is never a root, and `is_root_file` is the one policy
    /// that decides.
    #[serde(default)]
    pub directories: Vec<PathBuf>,

    /// Include search paths, searched in order (PROPATH equivalent).
    ///
    /// An entry that starts with `$DLC/` (or is `$DLC`) names a directory under
    /// [`dlc`](Self::dlc). An entry `$LIB:<name>` names a procedure library of
    /// `[build.libraries]`; it holds r-code, so the analysis does not search it.
    /// `[workspace.libraries]` declares the class packages such a library holds.
    #[serde(default)]
    pub include_paths: Vec<PathBuf>,

    /// The host directory that holds the sources of the OpenEdge
    /// installation the workers use: the include files below it (an entry
    /// `$DLC/...` of `include_paths`), and the class files of the `OpenEdge.*`
    /// and `Ccs.*` types at `<package path>.cls`, which go to definition, the
    /// hover and the type hierarchy read for a built-in type. Machine-specific,
    /// so usually set through `OXABL_DLC_SOURCES`, which overrides it. Without
    /// either, the includes under a `$DLC/` entry do not resolve and a built-in
    /// type has no location.
    #[serde(default)]
    pub dlc: Option<PathBuf>,

    /// Search paths resolved against the directory of each root file and
    /// searched before `include_paths`, in order. Default empty.
    ///
    /// For a shop that compiles each program with its own directory, or fixed
    /// subdirectories of it, first on the PROPATH: `[".", "rf"]` searches
    /// `<dir>` and `<dir>/rf` for a root in `<dir>`. Includes, classes and `RUN`
    /// targets are all searched this way; an indexed class or program reads its
    /// own includes with the paths of its own directory.
    #[serde(default)]
    pub root_relative_include_paths: Vec<PathBuf>,

    /// Extensions tried, in order, for a `RUN` target written without one
    /// (`RUN post-order`), written without the dot. Default `["p", "w"]`.
    ///
    /// A leading dot is ignored, and an entry that is empty or holds a path
    /// separator is dropped with a warning. Each extension is tried as written and
    /// then in lower case, against the name as written and then folded.
    ///
    /// The first extension that finds a file wins. A list that omits an
    /// extension never links a bare name to such a file; an empty list links no
    /// bare name at all.
    #[serde(default = "default_run_extensions")]
    pub run_extensions: Vec<String>,

    /// When a class or `RUN` target is not found under the spelling the source
    /// used or its lower-case fold, look for a file whose path matches ignoring
    /// case. Default `false`.
    ///
    /// Meant for a case-sensitive filesystem holding a tree written for a
    /// case-insensitive one (`RUN Sub/Prog.p` stored as `sub/prog.p`). It lists
    /// directories on every miss, so it costs more than the default lookup. Two
    /// distinct matches still leave the name unresolved.
    #[serde(default)]
    pub case_insensitive_lookup: bool,

    /// The character encoding of source files: `"utf-8"` (the default) or a
    /// single-byte code page such as `"windows-1252"`, `"iso-8859-1"` or
    /// `"ibm866"`. An alias (`"utf8"`, `"latin1"`, `"cp1252"`) and the spelling
    /// of OpenEdge (`"1252"`, `"ISO8859-1"`, `"IBM866"`, `"ROMAN-8"`) are
    /// accepted too; case, `-`, `_`, spaces, tabs and line breaks do not count.
    ///
    /// It applies to every file read from disk: roots, include files, classes and
    /// `.df` schema files, and `oxabl format` writes a file back in the same
    /// encoding. A UTF-8 byte order mark always means UTF-8 and is removed,
    /// whatever this says. `"utf-8"` rejects a file with invalid UTF-8; see
    /// `fallback_encoding`.
    #[serde(default)]
    pub encoding: crate::SourceEncoding,

    /// The encoding to use for a file that is not valid UTF-8. Unset by default,
    /// so such a file cannot be read.
    ///
    /// For a tree that mixes UTF-8 files and single-byte ones. It only matters
    /// when `encoding` is `"utf-8"`: a single-byte encoding decodes every file.
    #[serde(default)]
    pub fallback_encoding: Option<crate::SourceEncoding>,

    /// Extensions that make a file an ABL *root* when a directory is walked,
    /// written without the dot and matched case-insensitively. Default
    /// `["p", "w", "cls", "v"]`.
    ///
    /// Use it for shop conventions such as `.pp` or `.cgi`. It decides which files
    /// `oxabl check` and the other directory walks pick up; a file named on the
    /// command line is always accepted. A leading dot is ignored. An entry that is
    /// empty, holds a path separator, or is `i` is dropped with a warning: an
    /// include fragment is never a root. The list replaces the default, so keep
    /// the defaults you still need.
    #[serde(default = "default_root_extensions")]
    pub root_extensions: Vec<String>,

    /// Glob patterns, relative to the directory holding `oxabl.toml`, of files
    /// and directories that no workspace walk reads. Default empty.
    ///
    /// Write them with `/`. `*` stays inside one directory, `**` crosses
    /// directories, and a pattern that matches a directory excludes every file
    /// under it. A directory is not entered at all. `oxabl check`,
    /// `oxabl check --watch`, `oxabl format`, the language server, the class
    /// listing and `oxabl build` all apply the list, so generated `.cls`
    /// templates can be kept out of the workspace while they stay on disk. A
    /// file named on the command line is still read.
    #[serde(default)]
    pub exclude: Vec<String>,

    /// Directories that hold delivered r-code: r-code with no source by
    /// design. Relative to the directory holding `oxabl.toml`, with no globs;
    /// `$DLC` and `$DLC/...` name directories under [`dlc`](Self::dlc).
    /// Default empty.
    ///
    /// The lint rules of the group `rcode` judge no r-code below them, and
    /// `oxabl clean` removes nothing below them. The directory of `dlc` is
    /// always one.
    #[serde(default)]
    pub rcode_only: Vec<PathBuf>,
}

impl SourcesConfig {
    /// How file bytes become text under this section's `encoding` and
    /// `fallback_encoding`.
    pub fn decoding(&self) -> crate::SourceDecoding {
        crate::SourceDecoding::new(self.encoding, self.fallback_encoding)
    }
}

/// The extensions that make a walked file an ABL root.
pub fn default_root_extensions() -> Vec<String> {
    crate::ROOT_EXTENSIONS
        .iter()
        .map(|ext| (*ext).to_string())
        .collect()
}

/// The extensions an extensionless `RUN` target is tried with.
pub fn default_run_extensions() -> Vec<String> {
    vec!["p".to_string(), "w".to_string()]
}

/// The usable entries of a `run_extensions` list, and the ones that were not.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RunExtensions {
    /// Entries in configured order, without a leading dot, each once.
    pub extensions: Vec<String>,
    /// Entries dropped because no file name can end in them: empty, or holding a
    /// path separator. As written.
    pub rejected: Vec<String>,
}

/// One `run_extensions` entry as a file extension, or `None` when no file name
/// can end in it.
///
/// Surrounding whitespace and a leading dot are stripped (` .p ` means `p`).
/// Case is kept: the lookup tries the configured spelling and the lower-case one.
pub fn normalize_run_extension(entry: &str) -> Option<&str> {
    let extension = entry.trim().trim_start_matches('.');
    (!extension.is_empty() && !extension.contains(['/', '\\'])).then_some(extension)
}

/// Normalize a `run_extensions` list as the search needs it: each entry through
/// [`normalize_run_extension`], repeats dropped.
pub fn normalize_run_extensions(entries: &[String]) -> RunExtensions {
    let mut extensions: Vec<String> = Vec::new();
    let mut rejected = Vec::new();
    for entry in entries {
        match normalize_run_extension(entry) {
            None => rejected.push(entry.clone()),
            Some(extension) if !extensions.iter().any(|seen| seen == extension) => {
                extensions.push(extension.to_string());
            }
            Some(_) => {}
        }
    }
    RunExtensions {
        extensions,
        rejected,
    }
}

/// Normalize a `root_extensions` list: each entry through
/// [`normalize_run_extension`], repeats (ignoring case) dropped, and `i` rejected
/// because an include fragment is never a root.
pub fn normalize_root_extensions(entries: &[String]) -> RunExtensions {
    let mut extensions: Vec<String> = Vec::new();
    let mut rejected = Vec::new();
    for entry in entries {
        match normalize_run_extension(entry) {
            Some(extension) if !extension.eq_ignore_ascii_case("i") => {
                if !extensions
                    .iter()
                    .any(|seen| seen.eq_ignore_ascii_case(extension))
                {
                    extensions.push(extension.to_string());
                }
            }
            _ => rejected.push(entry.clone()),
        }
    }
    RunExtensions {
        extensions,
        rejected,
    }
}

impl Default for SourcesConfig {
    fn default() -> Self {
        SourcesConfig {
            directories: Vec::new(),
            include_paths: Vec::new(),
            dlc: None,
            root_relative_include_paths: Vec::new(),
            run_extensions: default_run_extensions(),
            case_insensitive_lookup: false,
            encoding: crate::SourceEncoding::default(),
            fallback_encoding: None,
            root_extensions: default_root_extensions(),
            exclude: Vec::new(),
            rcode_only: Vec::new(),
        }
    }
}

/// The longest logical name or alias that OpenEdge takes, in characters.
pub const LOGICAL_NAME_MAX: usize = 32;

/// Whether `name` can be the logical name or an alias of a database. OpenEdge
/// refuses an empty name, one over [`LOGICAL_NAME_MAX`] characters, one that
/// does not start with a letter, and `.`, `/`, `{` and `}`. A `\`, white space
/// or a control character would break a path or a line of the worker protocol.
pub fn is_logical_name(name: &str) -> bool {
    name.chars().next().is_some_and(char::is_alphabetic)
        && name.chars().count() <= LOGICAL_NAME_MAX
        && !name.chars().any(|c| {
            matches!(c, '.' | '/' | '\\' | '{' | '}') || c.is_whitespace() || c.is_control()
        })
}

/// The `[workspace.schema]` section.
#[derive(Debug, Clone, Default, Deserialize, Serialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct SchemaConfig {
    /// Paths to `.df` schema dump files.
    #[serde(default)]
    pub files: Vec<PathBuf>,
    /// The delta file that a rename of a table or a field appends its `RENAME`
    /// directive to. It must be one of `files`. Without it, a rename changes the
    /// `ADD` directives in place. A project with two or more databases may give a
    /// list with one file for each database.
    #[serde(default)]
    pub delta: Option<SchemaDelta>,
    /// The database of a file or folder of `files`, keyed by its path as written
    /// there, for a file whose name without `.df` is not the logical name of its
    /// database. A list gives one schema to two or more databases.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub database: BTreeMap<String, DatabaseNames>,
    /// The fields that hold sensitive data, for the rules of the `security`
    /// group: a table of classes, or the path of a TOML file that holds one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub classes: Option<ClassesConfig>,
}

/// `[workspace.schema].delta`: one delta file, or a list of them.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(untagged)]
pub enum SchemaDelta {
    One(PathBuf),
    Many(Vec<PathBuf>),
}

impl SchemaDelta {
    pub fn paths(&self) -> &[PathBuf] {
        match self {
            SchemaDelta::One(path) => std::slice::from_ref(path),
            SchemaDelta::Many(paths) => paths,
        }
    }

    /// The delta of a project with one name space. A list of two or more names
    /// none, because a choice among them could be wrong.
    pub fn single(&self) -> Option<&Path> {
        match self.paths() {
            [path] => Some(path),
            _ => None,
        }
    }
}

/// A value of `[workspace.schema.database]`: a name of
/// `[workspace.preprocessor] databases`, or a list of them.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(untagged)]
pub enum DatabaseNames {
    One(String),
    Many(Vec<String>),
}

impl DatabaseNames {
    pub fn names(&self) -> &[String] {
        match self {
            DatabaseNames::One(name) => std::slice::from_ref(name),
            DatabaseNames::Many(names) => names,
        }
    }
}

/// `[workspace.schema].classes`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(untagged)]
pub enum ClassesConfig {
    /// A TOML file with the keys of the table, relative to `oxabl.toml`.
    File(PathBuf),
    Inline(ClassPatterns),
}

// Not derived: an untagged enum would report a wrong class as "no variant
// matched", with no place and no name.
impl<'de> Deserialize<'de> for ClassesConfig {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct Visit;
        impl<'de> serde::de::Visitor<'de> for Visit {
            type Value = ClassesConfig;

            fn expecting(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                f.write_str("a table of classes or the path of a file")
            }

            fn visit_str<E: serde::de::Error>(self, path: &str) -> Result<Self::Value, E> {
                Ok(ClassesConfig::File(PathBuf::from(path)))
            }

            fn visit_map<A: serde::de::MapAccess<'de>>(
                self,
                map: A,
            ) -> Result<Self::Value, A::Error> {
                ClassPatterns::deserialize(serde::de::value::MapAccessDeserializer::new(map))
                    .map(ClassesConfig::Inline)
            }
        }
        deserializer.deserialize_any(Visit)
    }
}

/// For each class, the `Table.Field` patterns of its fields. Each part is a
/// name or a pattern such as `*Card*`, and letter case does not matter.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct ClassPatterns {
    /// Data about a person.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub pii: Vec<String>,
    /// Values that must stay secret, such as keys and tokens.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub secret: Vec<String>,
    /// Money, accounts and payment cards.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub financial: Vec<String>,
    /// Values that sign someone in, such as passwords.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub credential: Vec<String>,
}

impl ClassPatterns {
    /// Parse the text of a classes file. The error gives the place and the kind
    /// and quotes nothing: the path can name any file, so its text can be secret.
    pub fn from_toml(text: &str) -> Result<Self, String> {
        toml::from_str(text).map_err(|error| classes_error(text, &error))
    }

    /// Every pattern with its class.
    pub fn entries(&self) -> impl Iterator<Item = (FieldClass, &str)> {
        [
            (FieldClass::Pii, &self.pii),
            (FieldClass::Secret, &self.secret),
            (FieldClass::Financial, &self.financial),
            (FieldClass::Credential, &self.credential),
        ]
        .into_iter()
        .flat_map(|(class, patterns)| patterns.iter().map(move |p| (class, p.as_str())))
    }
}

fn classes_error(text: &str, error: &toml::de::Error) -> String {
    // Only the start of the message is read: the rest can hold text of the file.
    let message = error.message();
    let kind = if message.starts_with("unknown field") {
        "unknown key: the keys are `pii`, `secret`, `financial` and `credential`"
    } else if message.starts_with("invalid type") {
        "a key takes a list of field patterns"
    } else {
        "not valid TOML"
    };
    let Some(span) = error.span() else {
        return kind.to_string();
    };
    let before = &text.as_bytes()[..span.start.min(text.len())];
    let line = before.iter().filter(|byte| **byte == b'\n').count() + 1;
    let line_start = before.iter().rposition(|byte| *byte == b'\n');
    let column = before.len() - line_start.map_or(0, |at| at + 1) + 1;
    format!("line {line}, column {column}: {kind}")
}

impl WorkspaceConfig {
    /// The configuration of a project with no `oxabl.toml` — every section at its
    /// documented default, and an empty name.
    ///
    /// Exists so a caller that resolves configuration from a parsed value can
    /// take the same derivation path whether or not a config file was found: the
    /// "no config" and "malformed config" cases become *this value* rather than a
    /// second, separately-maintained set of fallbacks. `name` is required by the
    /// deserializer (a real config must name its project) and is empty here
    /// because there is no project file to name one.
    pub fn defaults() -> Self {
        WorkspaceConfig {
            workspace: WorkspaceSection {
                name: String::new(),
                sources: SourcesConfig::default(),
                libraries: BTreeMap::new(),
                schema: SchemaConfig::default(),
                lint: LintConfig::default(),
                style: StyleGuide::default_base(),
                preprocessor: PreprocessorConfig::default(),
                features: FeaturesConfig::default(),
                baseline: BaselineConfig::default(),
                unused: UnusedConfig::default(),
            },
            build: BuildConfig::default(),
            run: RunConfig::default(),
            dotnet: DotnetConfig::default(),
            routes: RoutesConfig::default(),
        }
    }

    /// Parse an `oxabl.toml` string into a [`WorkspaceConfig`].
    ///
    /// Returns a human-readable error string on parse failure rather than
    /// panicking, so callers can surface it as a diagnostic.
    pub fn from_toml(source: &str) -> Result<Self, String> {
        let mut config: Self =
            toml::from_str(source).map_err(|e| format!("failed to parse oxabl.toml: {e}"))?;
        if let Ok(table) = source.parse::<toml::Table>() {
            config.note_stated(&table);
            config.apply_style_preset(&table)?;
        }
        Ok(config)
    }

    /// Start `[workspace.style]` from its `preset`, and lay over it only the
    /// keys that the raw table states. The typed parse has checked the name and
    /// every key, but its per-field defaults cannot tell a key the file set
    /// from one it left out.
    pub fn apply_style_preset(&mut self, root: &toml::Table) -> Result<(), String> {
        let Some(style) = root
            .get("workspace")
            .and_then(|w| w.get("style"))
            .and_then(toml::Value::as_table)
        else {
            return Ok(());
        };
        let Some(base) = style
            .get("preset")
            .and_then(toml::Value::as_str)
            .and_then(StyleGuide::from_preset_name)
        else {
            return Ok(());
        };
        // `None` fields (`global_prefix`, `interface_prefix`) are left out of the
        // table and read back as `None`.
        let mut merged =
            toml::Table::try_from(&base).map_err(|e| format!("failed to parse oxabl.toml: {e}"))?;
        merged.extend(
            style
                .iter()
                .filter(|(key, _)| *key != "preset")
                .map(|(k, v)| (k.clone(), v.clone())),
        );
        self.workspace.style = StyleGuide::deserialize(toml::Value::Table(merged))
            .map_err(|e| format!("failed to parse oxabl.toml: {e}"))?;
        Ok(())
    }

    /// Record which `[workspace.preprocessor]` keys `root`, the whole
    /// configuration table this was parsed from, sets.
    pub fn note_stated(&mut self, root: &toml::Table) {
        let table = root
            .get("workspace")
            .and_then(|w| w.get("preprocessor"))
            .and_then(toml::Value::as_table);
        self.workspace.preprocessor.stated = table.map(StatedEnvironment::of).unwrap_or_default();
    }

    /// Read and parse `oxabl.toml` from a project root directory.
    pub fn from_path(root: &Path) -> Result<Self, String> {
        let config_path = root.join("oxabl.toml");
        let source = std::fs::read_to_string(&config_path)
            .map_err(|e| format!("failed to read {}: {e}", config_path.display()))?;
        Self::from_toml(&source)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ConventionKind, HttpMethod};
    use oxabl_common::LintRuleRef;

    fn style_of(table: &str) -> Result<StyleGuide, String> {
        let source = format!("[workspace]\nname = \"t\"\n[workspace.style]\n{table}");
        WorkspaceConfig::from_toml(&source).map(|config| config.workspace.style)
    }

    #[test]
    fn style_preset_seeds_fields_the_table_does_not_set() {
        let guide = style_of("preset = \"oestandards\"\nindent_size = 2\n").unwrap();
        let preset = StyleGuide::oestandards();
        assert_eq!(guide.indent_size, 2);
        assert_eq!(guide.global_prefix, Some('g'));
        assert_eq!(guide.end_with_type, preset.end_with_type);
        assert_eq!(
            guide.procedure_structure_order,
            preset.procedure_structure_order
        );

        let guide = style_of("preset = \"consultingwerk\"\n").unwrap();
        assert_eq!(guide.interface_prefix, Some('I'));
        assert!(guide.using_sort);
    }

    #[test]
    fn style_without_preset_is_default_base() {
        let guide = style_of("indent_size = 2\n").unwrap();
        let base = StyleGuide::default_base();
        assert_eq!(guide.indent_size, 2);
        assert_eq!(guide.end_with_type, base.end_with_type);
        assert_eq!(guide.global_prefix, None);
    }

    #[test]
    fn style_preset_names_are_those_of_from_preset_name() {
        for name in STYLE_PRESETS {
            assert!(StyleGuide::from_preset_name(name).is_some(), "{name}");
        }
    }

    #[test]
    fn style_unknown_preset_or_key_is_an_error() {
        let error = style_of("preset = \"nope\"\n").unwrap_err();
        assert!(
            error.contains("nope")
                && error.contains("oestandards")
                && error.contains("consultingwerk")
        );
        assert!(style_of("preset = 3\n").is_err());
        assert!(style_of("preset = \"oestandards\"\nindent_sise = 2\n").is_err());
        assert!(style_of("preset = \"oestandards\"\nindent_size = \"x\"\n").is_err());
    }

    #[test]
    fn routes_table_reads_its_places_and_conventions() {
        let toml = r#"
[workspace]
name = "p"

[routes]
handlers = ["web"]
instances = ["pas/dev"]
properties = ["conf/openedge.properties"]

[[routes.convention]]
class = "app.api.{name}Handler"
uri = "/api/{name}/{id}"
methods = ["PUT", "GET", "PUT"]

[[routes.convention]]
program = "web/{file_path}.p"
uri = "/legacy/{file_path}"
"#;
        let routes = WorkspaceConfig::from_toml(toml).unwrap().routes;
        assert_eq!(routes.handlers, [PathBuf::from("web")]);
        assert_eq!(routes.instances, [PathBuf::from("pas/dev")]);
        assert_eq!(
            routes.properties,
            [PathBuf::from("conf/openedge.properties")]
        );
        let [class, program] = routes.convention.as_slice() else {
            panic!("{routes:?}");
        };
        assert_eq!(class.kind(), ConventionKind::Class);
        assert_eq!(class.methods(), [HttpMethod::Get, HttpMethod::Put]);
        assert_eq!(class.capture("App.Api.OrderHandler"), Some("Order"));
        assert_eq!(class.capture("app.api.sub.OrderHandler"), None);
        assert_eq!(class.capture("app.api.Handler"), None);
        assert_eq!(class.uri("Order"), "/api/Order/{id}");
        assert_eq!(program.kind(), ConventionKind::Program);
        assert_eq!(program.capture("web/a/b.p"), Some("a/b"));
        assert_eq!(program.capture("lib/a.p"), None);
        assert_eq!(program.capture("web/a.w"), None);
    }

    #[test]
    fn a_route_convention_that_is_not_understood_is_an_error_with_its_place() {
        for (table, says) in [
            (
                "class = \"a.{n}\"\nprogram = \"{n}.p\"\nuri = \"/{n}\"",
                "one of them",
            ),
            ("uri = \"/{n}\"", "one of them"),
            ("class = \"a.*\"\nuri = \"/{n}\"", "not understood"),
            ("class = \"a.{n}*\"\nuri = \"/{n}\"", "not understood"),
            ("class = \"a.{n}{m}\"\nuri = \"/{n}\"", "not understood"),
            ("class = \"a.{}\"\nuri = \"/{n}\"", "not understood"),
            ("class = \"a.{n-m}\"\nuri = \"/{n-m}\"", "not understood"),
            ("class = \"a.{n}\"\nuri = \"/x\"", "once"),
            ("class = \"a.{n}\"\nuri = \"/{n}/{n}\"", "once"),
            ("class = \"a.{n}\"\nuri = \"x/{n}\"", "start with `/`"),
            (
                "class = \"a.{n}\"\nuri = \"/{n}\"\nmethods = [\"get\"]",
                "get",
            ),
            ("class = \"a.{n}\"\nuri = \"/{n}\"\nverbs = []", "verbs"),
        ] {
            let toml = format!("[workspace]\nname = \"p\"\n\n[[routes.convention]]\n{table}\n");
            let error = WorkspaceConfig::from_toml(&toml).unwrap_err();
            assert!(error.contains(says), "{table}: {error}");
            assert!(error.contains("line "), "{table}: {error}");
        }
    }

    #[test]
    fn dotnet_table_is_optional_and_absent_means_nothing_is_configured() {
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        assert_eq!(config.dotnet, DotnetConfig::default());
        assert_eq!(config.dotnet.catalog, None);
        assert_eq!(config.dotnet.assemblies, None);
        assert!(config.dotnet.assembly_dirs.is_empty());
        assert_eq!(WorkspaceConfig::defaults().dotnet, DotnetConfig::default());
    }

    #[test]
    fn dotnet_table_reads_its_three_keys() {
        let toml = r#"
[workspace]
name = "p"

[dotnet]
catalog = ".oxabl/dotnet-catalog.json"
assemblies = "assemblies.xml"
assembly_dirs = ["lib/assemblies", "/opt/vendor"]
"#;
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert_eq!(
            config.dotnet.catalog,
            Some(PathBuf::from(".oxabl/dotnet-catalog.json"))
        );
        assert_eq!(
            config.dotnet.assemblies,
            Some(PathBuf::from("assemblies.xml"))
        );
        assert_eq!(
            config.dotnet.assembly_dirs,
            [
                PathBuf::from("lib/assemblies"),
                PathBuf::from("/opt/vendor")
            ]
        );
    }

    #[test]
    fn dotnet_table_refuses_an_unknown_key_and_leaves_other_sections_alone() {
        let misspelled = "[workspace]\nname = \"p\"\n[dotnet]\ncatalogue = \"x\"\n";
        let error = WorkspaceConfig::from_toml(misspelled).unwrap_err();
        assert!(error.contains("catalogue"), "{error}");
        let without = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n[build]\n").unwrap();
        let with_empty =
            WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n[build]\n[dotnet]\n").unwrap();
        assert_eq!(without.dotnet, with_empty.dotnet);
        assert_eq!(without.workspace.name, with_empty.workspace.name);
    }

    #[test]
    fn parse_minimal_config() {
        let toml = r#"
[workspace]
name = "my-project"
"#;
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert_eq!(config.workspace.name, "my-project");
        assert!(config.workspace.sources.directories.is_empty());
        assert!(config.workspace.sources.include_paths.is_empty());
        assert!(config.workspace.schema.files.is_empty());
    }

    #[test]
    fn parse_full_config() {
        let toml = r#"
[workspace]
name = "sports2000"

[workspace.sources]
directories = ["src/", "procedures/"]
include_paths = ["src/include/", "/shared/abl/"]

[workspace.schema]
files = ["schema/sports2000.df"]
"#;
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert_eq!(config.workspace.name, "sports2000");
        assert_eq!(config.workspace.sources.directories.len(), 2);
        assert_eq!(config.workspace.sources.include_paths.len(), 2);
        assert_eq!(config.workspace.schema.files.len(), 1);
        assert_eq!(
            config.workspace.schema.files[0],
            PathBuf::from("schema/sports2000.df")
        );
    }

    #[test]
    fn the_keys_of_two_databases_take_a_name_or_a_list() {
        let toml = r#"
[workspace]
name = "p"

[workspace.schema]
files = ["db/dba.df", "db/shared.df"]
delta = ["db/dba-changes.df", "db/dbb-changes.df"]

[workspace.schema.database]
"db/dba.df" = "dba"
"db/shared.df" = ["dba", "dbb"]

[workspace.preprocessor]
databases = ["dba", "dbb"]
aliases = { app = "dba" }
"#;
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        let schema = &config.workspace.schema;
        let delta = schema.delta.as_ref().unwrap();
        assert_eq!(delta.paths().len(), 2);
        assert_eq!(delta.single(), None);
        assert_eq!(schema.database["db/dba.df"].names(), ["dba"]);
        assert_eq!(schema.database["db/shared.df"].names(), ["dba", "dbb"]);
        assert_eq!(config.workspace.preprocessor.aliases["app"], "dba");

        let one = SchemaDelta::Many(vec![PathBuf::from("d.df")]);
        assert_eq!(one.single(), Some(Path::new("d.df")));
    }

    #[test]
    fn a_project_that_sets_no_new_key_serializes_as_before() {
        let toml = r#"
[workspace]
name = "p"

[workspace.schema]
files = ["a.df"]
delta = "a.df"
"#;
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        let schema = toml::Value::try_from(&config.workspace.schema).unwrap();
        let keys: Vec<&String> = schema.as_table().unwrap().keys().collect();
        assert_eq!(keys, ["delta", "files"]);
        assert_eq!(schema["delta"].as_str(), Some("a.df"));
        let preprocessor = toml::Value::try_from(&config.workspace.preprocessor).unwrap();
        assert!(!preprocessor.as_table().unwrap().contains_key("aliases"));
    }

    #[test]
    fn the_delta_of_the_schema_is_a_path_and_is_absent_by_default() {
        let toml = r#"
[workspace]
name = "p"

[workspace.schema]
files = ["schema/base.df", "schema/delta.df"]
delta = "schema/delta.df"
"#;
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert_eq!(
            config.workspace.schema.delta,
            Some(SchemaDelta::One(PathBuf::from("schema/delta.df")))
        );
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        assert_eq!(config.workspace.schema.delta, None);
        // The key is spelled `delta`: another spelling is an unknown key.
        let wrong = "[workspace]\nname = \"p\"\n[workspace.schema]\ndeltas = \"x.df\"\n";
        assert!(WorkspaceConfig::from_toml(wrong).is_err());
    }

    #[test]
    fn libraries_declare_the_packages_of_each_lib_entry() {
        let toml = r#"
[workspace]
name = "p"

[workspace.libraries]
vendor = { packages = ["vendor", "Vendor.Extra."] }
"OpenEdge.Net" = { packages = ["OpenEdge.Net."] }
procs = { packages = [] }
"#;
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        let libraries = &config.workspace.libraries;
        assert_eq!(libraries.len(), 3);
        assert_eq!(libraries["vendor"].packages, ["vendor", "Vendor.Extra."]);
        assert_eq!(libraries["OpenEdge.Net"].packages, ["OpenEdge.Net."]);
        assert!(libraries["procs"].packages.is_empty());
    }

    #[test]
    fn libraries_default_to_an_empty_map() {
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        assert!(config.workspace.libraries.is_empty());
    }

    #[test]
    fn a_library_entry_rejects_an_unknown_key() {
        let toml = "[workspace]\nname = \"p\"\n[workspace.libraries]\n\
                    vendor = { packages = [], path = \"x\" }\n";
        assert!(WorkspaceConfig::from_toml(toml).is_err());
    }

    #[test]
    fn preprocessor_table_defaults_to_a_unix_tty_batch_compile() {
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        let pp = &config.workspace.preprocessor;
        assert_eq!(pp.opsys, "UNIX");
        assert_eq!(pp.window_system, "TTY");
        assert!(pp.batch_mode);
        assert_eq!(pp.process_architecture, 64);
        assert_eq!(pp.proversion, None);
        assert_eq!(pp.databases, None);
        assert_eq!(pp.inferred_databases, None);
        assert!(pp.database_types.is_empty());
    }

    /// The names a schema file stands for are set by the resolver, so a key for
    /// them is a misspelling like any other.
    #[test]
    fn the_inferred_databases_are_not_a_config_key() {
        for key in ["inferred-databases", "inferred_databases"] {
            let toml =
                format!("[workspace]\nname = \"p\"\n[workspace.preprocessor]\n{key} = [\"a\"]\n");
            assert!(WorkspaceConfig::from_toml(&toml).is_err(), "{key}");
        }
    }

    #[test]
    fn preprocessor_table_lists_the_connected_databases() {
        let toml = r#"
[workspace]
name = "p"

[workspace.preprocessor]
databases = ["ledger", "stock"]
database-types = { stock = "ORACLE" }
"#;
        let pp = WorkspaceConfig::from_toml(toml)
            .unwrap()
            .workspace
            .preprocessor;
        assert_eq!(
            pp.databases.as_deref(),
            Some(&["ledger".into(), "stock".into()][..])
        );
        assert_eq!(pp.database_types["stock"], "ORACLE");

        let toml = "[workspace]\nname = \"p\"\n[workspace.preprocessor]\ndatabases = []\n";
        let pp = WorkspaceConfig::from_toml(toml)
            .unwrap()
            .workspace
            .preprocessor;
        assert_eq!(pp.databases.as_deref(), Some(&[][..]));
    }

    #[test]
    fn preprocessor_table_overrides_per_key() {
        let toml = r#"
[workspace]
name = "p"

[workspace.preprocessor]
opsys = "WIN32"
batch-mode = false
proversion = "12.8"
"#;
        let pp = WorkspaceConfig::from_toml(toml)
            .unwrap()
            .workspace
            .preprocessor;
        assert_eq!(pp.opsys, "WIN32");
        assert_eq!(pp.window_system, "TTY");
        assert!(!pp.batch_mode);
        assert_eq!(pp.proversion.as_deref(), Some("12.8"));
    }

    #[test]
    fn encoding_defaults_to_utf8_and_names_a_single_byte_one() {
        use crate::SourceEncoding;
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        let sources = config.workspace.sources;
        assert_eq!(sources.encoding, SourceEncoding::Utf8);
        assert_eq!(sources.fallback_encoding, None);

        let toml = "[workspace]\nname = \"p\"\n[workspace.sources]\n\
                    encoding = \"windows-1252\"\nfallback_encoding = \"iso-8859-1\"\n";
        let sources = WorkspaceConfig::from_toml(toml).unwrap().workspace.sources;
        assert_eq!(sources.encoding, SourceEncoding::Windows1252);
        assert_eq!(sources.fallback_encoding, Some(SourceEncoding::Iso8859_1));

        let bad = "[workspace]\nname = \"p\"\n[workspace.sources]\nencoding = \"ebcdic\"\n";
        let error = WorkspaceConfig::from_toml(bad).unwrap_err();
        assert!(error.contains("unknown encoding `ebcdic`"), "{error}");
        assert!(error.contains("`ibm866`"), "{error}");

        let cyrillic = "[workspace]\nname = \"p\"\n[workspace.sources]\nencoding = \"cp866\"\n";
        let sources = WorkspaceConfig::from_toml(cyrillic)
            .unwrap()
            .workspace
            .sources;
        assert_eq!(sources.encoding, SourceEncoding::Ibm866);

        for spelling in ["IBM866", "866", "Cp-866", " ibm_866 "] {
            let toml = format!(
                "[workspace]\nname = \"p\"\n[workspace.sources]\nencoding = \"{spelling}\"\n\
                 fallback_encoding = \"1251\"\n"
            );
            let sources = WorkspaceConfig::from_toml(&toml).unwrap().workspace.sources;
            assert_eq!(sources.encoding, SourceEncoding::Ibm866, "{spelling}");
            assert_eq!(
                sources.fallback_encoding,
                Some(SourceEncoding::Windows1251),
                "{spelling}"
            );
        }
    }

    #[test]
    fn case_insensitive_lookup_defaults_off_and_can_be_enabled() {
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        assert!(!config.workspace.sources.case_insensitive_lookup);
        let toml =
            "[workspace]\nname = \"p\"\n[workspace.sources]\ncase_insensitive_lookup = true\n";
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert!(config.workspace.sources.case_insensitive_lookup);
    }

    #[test]
    fn preprocessor_table_rejects_unknown_keys() {
        let toml = "[workspace]\nname = \"p\"\n[workspace.preprocessor]\nopsis = \"UNIX\"\n";
        assert!(WorkspaceConfig::from_toml(toml).is_err());
    }

    #[test]
    fn run_extensions_default_to_p_then_w_and_override_as_a_list() {
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        assert_eq!(config.workspace.sources.run_extensions, ["p", "w"]);

        let toml = "[workspace]\nname = \"p\"\n[workspace.sources]\nrun_extensions = [\"w\", \"p\", \"pp\"]\n";
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert_eq!(config.workspace.sources.run_extensions, ["w", "p", "pp"]);
    }

    #[test]
    fn run_extensions_lose_a_leading_dot_and_repeats() {
        let entries = |list: &[&str]| list.iter().map(|e| e.to_string()).collect::<Vec<_>>();
        let normalized = normalize_run_extensions(&entries(&[".p", "w", "p", " .W "]));
        assert_eq!(normalized.extensions, ["p", "w", "W"]);
        assert!(normalized.rejected.is_empty());
    }

    #[test]
    fn run_extensions_reject_what_no_file_name_ends_in() {
        let entries = |list: &[&str]| list.iter().map(|e| e.to_string()).collect::<Vec<_>>();
        let normalized = normalize_run_extensions(&entries(&["", ".", "a/b", "a\\b", "p"]));
        assert_eq!(normalized.extensions, ["p"]);
        assert_eq!(normalized.rejected, ["", ".", "a/b", "a\\b"]);
    }

    fn lint_of(toml: &str) -> LintConfig {
        WorkspaceConfig::from_toml(&format!("[workspace]\nname = \"p\"\n{toml}"))
            .unwrap()
            .workspace
            .lint
    }

    fn rule<'a>(code: &'a str, name: &'a str, group: Option<&'a str>) -> LintRuleRef<'a> {
        LintRuleRef {
            code,
            name,
            group,
            enabled_by_default: group.is_none(),
            default_severity: Severity::Warning,
        }
    }

    #[test]
    fn lint_table_defaults_to_nothing_configured() {
        let lint = lint_of("");
        assert_eq!(lint, LintConfig::default());
        assert!(lint.to_severity_map().is_empty());
    }

    #[test]
    fn lint_table_keeps_the_original_kebab_keys() {
        let lint = lint_of(
            "[workspace.lint]\nundefined-symbol = \"warn\"\nunused-variable = \"off\"\n\
             block-var-used-outside = \"warning\"\n",
        );
        let map = lint.to_severity_map();
        assert_eq!(map.get("undefined-symbol"), Some(Some(Severity::Warning)));
        assert_eq!(map.get("unused-variable"), Some(None));
        assert_eq!(
            map.get("block-var-used-outside"),
            Some(Some(Severity::Warning)),
            "`warning` spells `warn`"
        );
        assert_eq!(
            map.severity_for(&rule("LINT0002", "unused-variable", None)),
            None
        );
    }

    #[test]
    fn lint_table_takes_codes_and_group_lists() {
        let lint = lint_of(
            "[workspace.lint]\nenable = [\"strict.calls\"]\ndisable = [\"strict.nulls\"]\n\
             CL005 = \"error\"\n",
        );
        assert_eq!(lint.settings.enable, ["strict.calls"]);
        assert_eq!(lint.settings.disable, ["strict.nulls"]);
        let map = lint.to_severity_map();
        assert_eq!(
            map.severity_for(&rule("CL001", "run-value", Some("strict.calls"))),
            Some(Severity::Warning)
        );
        assert_eq!(
            map.severity_for(&rule("CL005", "shared-state", Some("strict.other"))),
            Some(Severity::Error)
        );
        assert_eq!(
            map.severity_for(&rule("NL001", "x", Some("strict.nulls"))),
            None
        );
    }

    #[test]
    fn an_unknown_rule_name_parses_and_is_left_to_the_pipeline_to_report() {
        let lint = lint_of("[workspace.lint]\nfuture-rule = \"off\"\n");
        assert_eq!(lint.rule_selectors().collect::<Vec<_>>(), ["future-rule"]);
    }

    #[test]
    fn a_rule_key_must_hold_a_severity() {
        let toml = "[workspace]\nname = \"p\"\n[workspace.lint]\nunused-variable = \"loud\"\n";
        assert!(WorkspaceConfig::from_toml(toml).is_err());
        let toml = "[workspace]\nname = \"p\"\n[workspace.lint]\nenable = \"strict\"\n";
        assert!(
            WorkspaceConfig::from_toml(toml).is_err(),
            "enable is a list"
        );
    }

    #[test]
    fn lint_overrides_apply_per_directory_in_file_order() {
        let lint = lint_of(
            r#"
[workspace.lint]
enable = ["strict"]
unused-variable = "info"

[[workspace.lint.overrides]]
files = ["legacy/**", "old.p"]
disable = ["strict"]
LINT0002 = "off"

[[workspace.lint.overrides]]
files = ["legacy/kept"]
enable = ["strict.calls"]
"#,
        );
        assert_eq!(lint.overrides.len(), 2);
        assert_eq!(lint.overrides[0].files, ["legacy/**", "old.p"]);
        assert_eq!(
            lint.group_selectors().collect::<Vec<_>>(),
            ["strict", "strict", "strict.calls"]
        );

        let (map, rejected) = lint.to_severity_map_at(Path::new("/ws"));
        assert!(rejected.is_empty());
        let unused = rule("LINT0002", "unused-variable", None);
        let calls = rule("CL001", "run-value", Some("strict.calls"));

        let src = map.for_path(Path::new("/ws/src/a.p"));
        assert_eq!(src.severity_for(&unused), Some(Severity::Info));
        assert_eq!(src.severity_for(&calls), Some(Severity::Warning));

        for file in ["/ws/legacy/a.p", "/ws/old.p"] {
            let legacy = map.for_path(Path::new(file));
            assert_eq!(legacy.severity_for(&unused), None, "{file}");
            assert_eq!(legacy.severity_for(&calls), None, "{file}");
        }

        let kept = map.for_path(Path::new("/ws/legacy/kept/a.p"));
        assert_eq!(kept.severity_for(&calls), Some(Severity::Warning));
        assert_eq!(kept.severity_for(&unused), None);
    }

    #[test]
    fn an_invalid_override_pattern_is_returned() {
        let lint = lint_of(
            "[[workspace.lint.overrides]]\nfiles = [\"a/[\", \"b/**\"]\nLINT0002 = \"off\"\n",
        );
        let (_, rejected) = lint.to_severity_map_at(Path::new("/ws"));
        assert_eq!(rejected.len(), 1);
        assert_eq!(rejected[0].pattern, "a/[");
    }

    #[test]
    fn the_security_table_becomes_the_policy_anchored_at_the_root() {
        let lint = lint_of("[workspace.lint.security]\ndisable-triggers = [\"load/**\"]\n");
        assert!(lint.settings.rules.is_empty(), "not read as a rule setting");
        let (map, rejected) = lint.to_severity_map_at(Path::new("/ws"));
        assert!(rejected.is_empty(), "{rejected:?}");
        assert!(!map.is_empty());
        let resolved = map.for_path(Path::new("/ws/src/a.p"));
        let policy = resolved.security_policy();
        assert!(policy.may_disable_triggers(Some(Path::new("/ws/load/a.p"))));
        assert!(!policy.may_disable_triggers(Some(Path::new("/ws/src/a.p"))));
        assert!(!policy.may_disable_triggers(None));
    }

    #[test]
    fn an_invalid_security_pattern_is_returned_with_its_key() {
        let lint = lint_of("[workspace.lint.security]\ndisable-triggers = [\"a/[\"]\n");
        let (_, rejected) = lint.to_severity_map_at(Path::new("/ws"));
        assert_eq!(rejected.len(), 1);
        assert_eq!(rejected[0].pattern, "a/[");
        assert_eq!(rejected[0].security_key, Some("disable-triggers"));
    }

    #[test]
    fn an_unknown_security_key_is_an_error() {
        let toml = "[workspace]\nname = \"p\"\n[workspace.lint.security]\ndisable-trigger = []\n";
        let err = WorkspaceConfig::from_toml(toml).unwrap_err();
        assert!(err.contains("disable-trigger"), "{err}");
    }

    #[test]
    fn an_override_with_no_files_is_returned() {
        for toml in [
            "[[workspace.lint.overrides]]\nLINT0002 = \"off\"\n",
            "[[workspace.lint.overrides]]\nfiles = []\nLINT0002 = \"off\"\n",
        ] {
            let (map, rejected) = lint_of(toml).to_severity_map_at(Path::new("/ws"));
            assert_eq!(rejected.len(), 1, "{toml}");
            assert!(rejected[0].pattern.is_empty());
            assert!(rejected[0].reason.contains("no `files`"), "{rejected:?}");
            let unused = rule("LINT0002", "unused-variable", None);
            let resolved = map.for_path(Path::new("/ws/a.p"));
            assert_eq!(resolved.severity_for(&unused), Some(Severity::Warning));
        }
    }

    #[test]
    fn parse_error_produces_readable_message() {
        let bad_toml = "this is not valid toml {{{";
        let err = WorkspaceConfig::from_toml(bad_toml).unwrap_err();
        assert!(err.contains("failed to parse oxabl.toml"));
    }

    #[test]
    fn missing_workspace_section_errors() {
        let toml = r#"
[other]
name = "bad"
"#;
        let err = WorkspaceConfig::from_toml(toml).unwrap_err();
        assert!(err.contains("failed to parse oxabl.toml"));
    }

    #[test]
    fn missing_name_errors() {
        let toml = r#"
[workspace]
"#;
        let err = WorkspaceConfig::from_toml(toml).unwrap_err();
        assert!(err.contains("failed to parse oxabl.toml"));
    }

    #[test]
    fn root_extensions_default_and_override() {
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        assert_eq!(
            config.workspace.sources.root_extensions,
            ["p", "w", "cls", "v"]
        );

        let toml =
            "[workspace]\nname = \"p\"\n[workspace.sources]\nroot_extensions = [\"p\", \".pp\"]\n";
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert_eq!(config.workspace.sources.root_extensions, ["p", ".pp"]);
    }

    #[test]
    fn root_extensions_are_normalized_and_include_is_rejected() {
        let list: Vec<String> = [".pp", "PP", "i", ".I", "", "a/b"]
            .iter()
            .map(|e| e.to_string())
            .collect();
        let normalized = normalize_root_extensions(&list);
        assert_eq!(normalized.extensions, ["pp"]);
        assert_eq!(normalized.rejected, ["i", ".I", "", "a/b"]);
    }

    #[test]
    fn root_relative_include_paths_default_empty_and_parse_as_a_list() {
        let config = WorkspaceConfig::from_toml("[workspace]\nname = \"p\"\n").unwrap();
        assert!(
            config
                .workspace
                .sources
                .root_relative_include_paths
                .is_empty()
        );
        let toml = "[workspace]\nname = \"p\"\n[workspace.sources]\nroot_relative_include_paths = [\".\", \"rf\"]\n";
        let config = WorkspaceConfig::from_toml(toml).unwrap();
        assert_eq!(
            config.workspace.sources.root_relative_include_paths,
            [PathBuf::from("."), PathBuf::from("rf")]
        );
    }
}
