//! The `[build]` tables of `oxabl.toml`: where `oxabl build` keeps its state and
//! outputs, how it compiles, and how it starts workers.
//!
//! Every table denies unknown keys, so a misspelling is an error and never a
//! silent default.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::time::Duration;

use schemars::JsonSchema;
use schemars::r#gen::SchemaGenerator;
use schemars::schema::{InstanceType, Metadata, NumberValidation, Schema, SchemaObject};
use serde::{Deserialize, Deserializer, Serialize, Serializer};

/// The `[build]` table.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BuildConfig {
    /// R-code output directory, under the workspace root. Required to compile
    /// when `rcode` is `directory`; must be empty when it is `beside-source`.
    pub output: PathBuf,

    /// Where the r-code of a unit goes.
    pub rcode: RcodePlace,

    /// State directory, under the workspace root. Default `.oxabl/build`.
    pub state: PathBuf,

    /// Host directory that holds `state.db` alone, for a root on a network file
    /// system. Empty keeps it in `state`.
    pub store: PathBuf,

    /// Glob patterns, relative to the root, of files that are not compile
    /// units. `**` crosses directories; a pattern that matches a directory
    /// excludes every file under it. `[workspace.sources].exclude` applies to
    /// the build as well.
    pub exclude: Vec<String>,

    /// Classes that the runtime loads from its configuration (for example
    /// PASOE web handlers), so that no code names them: root-relative paths
    /// of `.cls` files, written with `/`, exact (no glob). A listed class
    /// with no package, in a directory that is not on the PROPATH, compiles by
    /// its file name with its own directory first on its PROPATH. The list is
    /// the word that nothing names the class; the build fails on an entry
    /// that cannot compile this way, and on a reference that contradicts it.
    pub entry_classes: Vec<String>,

    /// Procedure libraries outside the root and outside `$DLC`: a logical name
    /// and the path of the library as the worker sees it.
    pub libraries: BTreeMap<String, String>,

    /// Class name prefix to the library entries that supply it.
    pub external_packages: BTreeMap<String, Vec<String>>,

    /// The files each encrypted file reads, by the root-relative path of the
    /// encrypted file. An empty list says it reads none. The build trusts
    /// this list, so it keys the unit by those files only, in place of every
    /// file on the PROPATH.
    pub encrypted_reads: BTreeMap<String, Vec<String>>,

    /// What a compile key holds of a class that a unit only uses.
    pub class_key: ClassKey,

    /// What a compile key holds of the database schema.
    pub schema_key: SchemaKey,

    /// Directories for the optional compiler outputs.
    pub outputs: BuildOutputs,

    /// Options of the `COMPILE` statement.
    pub compile: BuildCompile,

    /// How workers start.
    pub workers: BuildWorkers,

    /// The scratch database that `oxabl build --check-delta` loads a delta
    /// into, and the worker that connects it.
    pub scratch: BuildScratch,

    /// Verification of what a compile read.
    pub verify: BuildVerify,

    /// The compile caches.
    pub cache: BuildCache,
}

impl Default for BuildConfig {
    fn default() -> Self {
        BuildConfig {
            output: PathBuf::new(),
            rcode: RcodePlace::Directory,
            state: PathBuf::from(".oxabl/build"),
            store: PathBuf::new(),
            exclude: Vec::new(),
            entry_classes: Vec::new(),
            libraries: BTreeMap::new(),
            external_packages: BTreeMap::from([
                ("OpenEdge.".to_string(), vec!["$DLC".to_string()]),
                ("Progress.".to_string(), vec!["$DLC".to_string()]),
            ]),
            encrypted_reads: BTreeMap::new(),
            class_key: ClassKey::Signature,
            schema_key: SchemaKey::Unit,
            outputs: BuildOutputs::default(),
            compile: BuildCompile::default(),
            workers: BuildWorkers::default(),
            scratch: BuildScratch::default(),
            verify: BuildVerify::default(),
            cache: BuildCache::default(),
        }
    }
}

impl BuildConfig {
    /// A directory setting, or `None` when it is empty.
    pub fn directory(path: &Path) -> Option<&Path> {
        (!path.as_os_str().is_empty()).then_some(path)
    }
}

/// Where `oxabl build` puts the r-code of a unit.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(rename_all = "kebab-case")]
pub enum RcodePlace {
    /// Below `[build].output`, a directory that oxabl owns.
    #[default]
    Directory,
    /// Beside the source of the unit: `a/x.p` gives `a/x.r`.
    BesideSource,
}

/// What a compile key holds of a class that a unit only uses.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum ClassKey {
    /// The signature of the class: an edit of a method body, a comment or the
    /// layout compiles the class and not its users. Only in an environment
    /// where this is proven; elsewhere the key holds the source.
    #[default]
    Signature,
    /// The bytes of the source.
    Source,
}

/// What a compile key holds of the database schema.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum SchemaKey {
    /// The tables and sequences that the unit can name: a change of another
    /// table does not compile the unit. Only in an environment where this is
    /// proven; elsewhere the key holds the whole schema.
    #[default]
    Unit,
    /// The whole schema of each connected database.
    Whole,
}

/// The form of the cross-reference output.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum XrefFormat {
    /// `XREF-XML`.
    #[default]
    Xml,
    /// `XREF`.
    Text,
}

/// The `[build.outputs]` table. An empty directory turns the output off.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BuildOutputs {
    pub xref: PathBuf,
    pub xref_format: XrefFormat,
    pub debug_list: PathBuf,
    pub listing: PathBuf,
}

/// The `[build.compile]` table.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BuildCompile {
    pub min_size: bool,
    pub generate_md5: bool,
    pub stream_io: bool,
    pub v6frame: bool,
    pub attr_space: bool,
    pub languages: Vec<String>,
    pub options: Vec<String>,
}

/// The `[build.workers]` table.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BuildWorkers {
    /// The argument list that starts one worker. Empty means unset.
    pub command: Vec<String>,

    /// The workspace root as the worker sees it. Default: the host root.
    pub root: Option<String>,

    /// Number of workers. Default: the CPU count, at most 8.
    pub count: Option<u32>,

    /// Time for one handshake. Default `60s`.
    pub start_timeout: TimeSpan,

    /// Time for one unit. Default `10m`.
    pub unit_timeout: TimeSpan,

    /// Time for busy workers after a cancel. Default `30s`.
    pub cancel_grace: TimeSpan,

    /// Extra environment variables for the command. Never a secret.
    pub env: BTreeMap<String, String>,

    /// An ABL program that each worker runs once, after it starts and before
    /// its first compile, to set up the session: a `CREATE ALIAS`, for
    /// example. Relative to the worker root, ASCII. A failing program, or one
    /// that prints an error message, fails the worker. A program that is not a
    /// source file below the root gives no compile key. Default: none.
    pub startup: Option<String>,
}

impl Default for BuildWorkers {
    fn default() -> Self {
        BuildWorkers {
            command: Vec::new(),
            root: None,
            count: None,
            start_timeout: TimeSpan(Duration::from_secs(60)),
            unit_timeout: TimeSpan(Duration::from_secs(10 * 60)),
            cancel_grace: TimeSpan(Duration::from_secs(30)),
            env: BTreeMap::new(),
            startup: None,
        }
    }
}

/// The `[build.scratch]` table: how to make a throwaway database and how to
/// start a worker that connects only that database, or one for each database
/// of a project whose schema files divide into databases. A load of a `.df`
/// file runs in such a worker and nowhere else. Both keys are required to use it:
/// oxabl guesses neither from `[build.workers].command`. Unix only.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BuildScratch {
    /// The argument list that makes an empty database at `{db}`, for example
    /// `["prodb", "{db}", "empty"]`. `{db}` is the path of the database
    /// without `.db`, in a new directory below the build state directory.
    /// With two or more databases it runs once for each, and `{ldb}` is the
    /// logical name. Empty means unset.
    pub create: Vec<String>,

    /// The argument list that starts one worker that connects the scratch
    /// databases and no other database, in single-user mode. Placeholders:
    /// `{db}`, `{root}` and `{program}`, as for `[build.workers].command`.
    /// With two or more databases, `{db:<name>}` is the database `<name>`, in
    /// place of `{db}`. Empty means unset.
    pub command: Vec<String>,
}

/// The `[build.verify]` table.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BuildVerify {
    /// Read the compiler's own list of opened files and check it. Without it no
    /// cache write happens.
    pub reads: bool,

    /// The next schema check starts no sooner than this many times the
    /// duration of the last imaging of the databases, so that the checks cost
    /// about `1 / (budget + 1)` of the build. `0` starts one whenever a set
    /// waits. Default 30.
    pub imaging_budget: u32,

    /// The share of the units that a class signature keeps which the build
    /// compiles and compares with their r-code, rounded up to whole units.
    /// `0` turns the check off; a `ci` build may not set less than the
    /// default. Default 0.02.
    pub sample: SampleRate,

    /// Ignored since `imaging_budget`; kept so that old files still load.
    pub batch_units: Option<u32>,

    /// Ignored since `imaging_budget`; kept so that old files still load.
    pub batch_interval: Option<TimeSpan>,
}

impl Default for BuildVerify {
    fn default() -> Self {
        BuildVerify {
            reads: true,
            imaging_budget: 30,
            sample: SampleRate::DEFAULT,
            batch_units: None,
            batch_interval: None,
        }
    }
}

/// The `[build.cache]` table.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct BuildCache {
    /// Both caches. Default `true`.
    pub enabled: bool,

    /// Use the remote cache. Default: whether `.oxabl/cache.toml` exists.
    pub remote: Option<bool>,

    /// A fetch with no progress for this long ends. Default `30s`.
    pub idle_timeout: TimeSpan,

    /// Host path of the shared local cache. Empty means the user cache
    /// directory.
    pub local: PathBuf,

    /// The per-job local cache directory of the `ci` and `read-only` modes.
    pub local_job_dir: PathBuf,

    /// Eviction limit of the local cache. Default `20GiB`.
    pub local_max_size: Size,
}

impl Default for BuildCache {
    fn default() -> Self {
        BuildCache {
            enabled: true,
            remote: None,
            idle_timeout: TimeSpan(Duration::from_secs(30)),
            local: PathBuf::new(),
            local_job_dir: PathBuf::new(),
            local_max_size: Size(20 << 30),
        }
    }
}

/// A duration written as an integer and a unit: `"90s"`, `"10m"`, `"1h"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TimeSpan(pub Duration);

/// A share of a set, a number from 0 to 1, held in millionths.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct SampleRate(u32);

/// The millionths of a whole.
const MILLION: u32 = 1_000_000;

impl SampleRate {
    /// 0.02.
    pub const DEFAULT: SampleRate = SampleRate(MILLION / 50);

    /// From a number from 0 to 1; a number between two millionths counts as
    /// the larger one, so that a rate above 0 never becomes 0.
    pub fn new(rate: f64) -> Result<SampleRate, String> {
        if !(0.0..=1.0).contains(&rate) {
            return Err(format!("`{rate}` is not a number from 0 to 1"));
        }
        // The smallest count of millionths that is not below the rate, found
        // by halving: no cast from a float.
        let wanted = rate * f64::from(MILLION);
        let (mut low, mut high) = (0, MILLION);
        while low < high {
            let middle = low + (high - low) / 2;
            if f64::from(middle) < wanted {
                low = middle + 1;
            } else {
                high = middle;
            }
        }
        Ok(SampleRate(low))
    }

    pub fn as_f64(self) -> f64 {
        f64::from(self.0) / f64::from(MILLION)
    }

    /// How many of `count` to take, rounded up.
    pub fn of(self, count: usize) -> usize {
        let taken = (count as u64 * u64::from(self.0)).div_ceil(u64::from(MILLION));
        // At most `count`, because the rate is at most 1.
        usize::try_from(taken).unwrap_or(count)
    }
}

/// A size written as an integer and a unit: `"512MiB"`, `"20GiB"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Size(pub u64);

/// Split `text` into its leading integer and the unit after it.
fn number_and_unit(text: &str) -> Result<(u64, &str), String> {
    let split = text
        .find(|c: char| !c.is_ascii_digit())
        .ok_or_else(|| format!("`{text}` has no unit"))?;
    let number = text[..split]
        .parse()
        .map_err(|_| format!("`{text}` does not start with an integer"))?;
    Ok((number, text[split..].trim()))
}

impl TimeSpan {
    /// Parse `"90s"`, `"10m"` or `"1h"`.
    pub fn parse(text: &str) -> Result<Self, String> {
        let (number, unit) = number_and_unit(text.trim())?;
        let seconds = match unit {
            "s" => 1,
            "m" => 60,
            "h" => 3600,
            _ => return Err(format!("`{text}`: the unit must be s, m or h")),
        };
        number
            .checked_mul(seconds)
            .map(|seconds| TimeSpan(Duration::from_secs(seconds)))
            .ok_or_else(|| format!("`{text}` is too large"))
    }

    /// The text that [`TimeSpan::parse`] reads back, in the largest whole unit.
    pub fn to_text(self) -> String {
        let seconds = self.0.as_secs();
        match seconds {
            s if s != 0 && s.is_multiple_of(3600) => format!("{}h", s / 3600),
            s if s != 0 && s.is_multiple_of(60) => format!("{}m", s / 60),
            s => format!("{s}s"),
        }
    }
}

impl Size {
    /// Parse `"512MiB"`, `"20GiB"` (`KiB`, `MiB`, `GiB`, `TiB`).
    pub fn parse(text: &str) -> Result<Self, String> {
        let (number, unit) = number_and_unit(text.trim())?;
        let shift = match unit {
            "KiB" => 10,
            "MiB" => 20,
            "GiB" => 30,
            "TiB" => 40,
            _ => return Err(format!("`{text}`: the unit must be KiB, MiB, GiB or TiB")),
        };
        number
            .checked_mul(1 << shift)
            .map(Size)
            .ok_or_else(|| format!("`{text}` is too large"))
    }

    /// The text that [`Size::parse`] reads back, in the largest whole unit.
    pub fn to_text(self) -> String {
        for (shift, unit) in [(40, "TiB"), (30, "GiB"), (20, "MiB"), (10, "KiB")] {
            if self.0 != 0 && self.0.is_multiple_of(1 << shift) {
                return format!("{}{unit}", self.0 >> shift);
            }
        }
        format!("{}KiB", self.0.div_ceil(1 << 10))
    }
}

impl Serialize for TimeSpan {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&self.to_text())
    }
}

impl Serialize for SampleRate {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_f64(self.as_f64())
    }
}

impl<'de> Deserialize<'de> for SampleRate {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let rate = f64::deserialize(deserializer)?;
        SampleRate::new(rate).map_err(serde::de::Error::custom)
    }
}

impl JsonSchema for SampleRate {
    fn schema_name() -> String {
        "SampleRate".to_string()
    }

    fn json_schema(_: &mut SchemaGenerator) -> Schema {
        SchemaObject {
            metadata: Some(Box::new(Metadata {
                description: Some("A number from 0 to 1.".to_string()),
                examples: vec![serde_json::json!(0.02)],
                ..Default::default()
            })),
            instance_type: Some(InstanceType::Number.into()),
            number: Some(Box::new(NumberValidation {
                minimum: Some(0.0),
                maximum: Some(1.0),
                ..Default::default()
            })),
            ..Default::default()
        }
        .into()
    }
}

impl Serialize for Size {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&self.to_text())
    }
}

impl<'de> Deserialize<'de> for TimeSpan {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let text = String::deserialize(deserializer)?;
        TimeSpan::parse(&text).map_err(serde::de::Error::custom)
    }
}

impl<'de> Deserialize<'de> for Size {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let text = String::deserialize(deserializer)?;
        Size::parse(&text).map_err(serde::de::Error::custom)
    }
}

fn text_schema(description: &str, example: &str) -> Schema {
    SchemaObject {
        metadata: Some(Box::new(Metadata {
            description: Some(description.to_string()),
            examples: vec![serde_json::Value::String(example.to_string())],
            ..Default::default()
        })),
        instance_type: Some(InstanceType::String.into()),
        ..Default::default()
    }
    .into()
}

impl JsonSchema for TimeSpan {
    fn schema_name() -> String {
        "TimeSpan".to_string()
    }

    fn json_schema(_: &mut SchemaGenerator) -> Schema {
        text_schema("An integer and a unit: `s`, `m` or `h`.", "90s")
    }
}

impl JsonSchema for Size {
    fn schema_name() -> String {
        "Size".to_string()
    }

    fn json_schema(_: &mut SchemaGenerator) -> Schema {
        text_schema(
            "An integer and a unit: `KiB`, `MiB`, `GiB` or `TiB`.",
            "20GiB",
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_sample_rate_rounds_up_and_refuses_a_number_outside_zero_to_one() {
        let taken = |count| SampleRate::DEFAULT.of(count);
        assert_eq!([0, 1, 5, 50, 51].map(taken), [0, 1, 1, 1, 2]);
        let tiny = SampleRate::new(1e-9).expect("a rate");
        assert_eq!(tiny.of(10), 1, "a rate above 0 takes a unit");
        assert_eq!(SampleRate::new(1.0).expect("a rate").of(7), 7);
        assert_eq!(SampleRate::new(0.0).expect("a rate").of(7), 0);
        for outside in [-0.1, 1.1, f64::NAN, f64::INFINITY] {
            assert!(SampleRate::new(outside).is_err(), "{outside}");
        }
    }
}
