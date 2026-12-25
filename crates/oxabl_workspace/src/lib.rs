mod bounded_file;
mod build_config;
mod cached;
mod code_page_tables;
mod config;
mod discovery;
mod dotnet_config;
mod encoding;
mod encrypted;
mod exclude;
mod file_system;
mod include_paths;
pub mod init;
mod observations;
mod observing;
pub mod openedge_properties;
mod relations_file;
mod routes_config;
mod run_config;
mod workspace;

pub use bounded_file::{open_for_check, read_bytes};
pub use build_config::{
    BuildCache, BuildCompile, BuildConfig, BuildOutputs, BuildScratch, BuildVerify, BuildWorkers,
    ClassKey, RcodePlace, SampleRate, SchemaKey, Size, TimeSpan, XrefFormat,
};
pub use cached::CachedFileSystem;
pub use config::{
    BaselineConfig, ClassPatterns, ClassesConfig, DatabaseNames, FeaturesConfig, LOGICAL_NAME_MAX,
    LibraryConfig, LintConfig, LintOverride, LintRuleSettings, LintSeverity, PreprocessorConfig,
    RejectedLintPattern, RunExtensions, SchemaConfig, SchemaDelta, SecurityConfig,
    StatedEnvironment, UnusedConfig, WorkspaceConfig, default_root_extensions,
    default_run_extensions, is_logical_name, normalize_root_extensions, normalize_run_extension,
    normalize_run_extensions,
};
pub use discovery::{
    DiscoveredPath, ROOT_EXTENSIONS, discover_path, discover_path_in, discover_path_in_detailed,
    discover_path_in_detailed_excluding, discover_path_in_excluding, is_include_fragment,
    is_root_file, is_root_file_in, walk_directory, walk_directory_excluding, walk_directory_in,
    walk_directory_in_excluding, walk_include_fragments, walk_include_fragments_excluding,
};
pub use dotnet_config::DotnetConfig;
pub use encoding::{DecodedSource, InvalidUtf8, SourceDecoding, SourceEncoding};
pub use encrypted::{
    ENCRYPTED_CODE, EncryptedSource, HEAD_LEN as ENCRYPTED_HEAD_LEN,
    include_note as encrypted_include_note, is_encrypted, looks_encrypted, may_be_encrypted,
    read_head as read_encrypted_head,
};
pub use exclude::{Excludes, relative_path as relative_glob_path};
pub use file_system::{
    DirEntry, EncodedFileSystem, FileSystem, InMemoryFileSystem, RealFileSystem,
};
pub use include_paths::{
    DLC_SOURCES_VARIABLE, IncludeEntry, dlc_sources, dlc_sources_from_environment,
    find_workspace_root, include_entry,
};
pub use observations::{Observations, Observed, unobserved};
pub use observing::ObservingFileSystem;
pub use relations_file::{RELATIONS_FILE, RelationEntry, RelationsFile, parse_relations_file};
pub use routes_config::{ConventionKind, HttpMethod, RouteConvention, RoutesConfig};
pub use run_config::{RunConfig, RunMode};
pub use workspace::Workspace;
