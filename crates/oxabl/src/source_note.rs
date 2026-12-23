//! What a command says of the configuration when a file is not UTF-8.

use std::path::Path;
use std::sync::Arc;

use oxabl_pipeline::PipelineConfig;
use oxabl_workspace::EncodedFileSystem;

use crate::display_path::normalize;
use crate::project::search_start;

/// The filesystem of a command that was given `path` and resolved `config`
/// from it: a read that is not UTF-8 says which `oxabl.toml` applied.
pub(crate) fn file_system(config: &PipelineConfig, path: &Path) -> EncodedFileSystem {
    config.file_system().with_utf8_note(note(config, path))
}

fn note(config: &PipelineConfig, path: &Path) -> Arc<str> {
    let Some(root) = &config.config_root else {
        return format!(
            "no oxabl.toml was found at or above `{}`, so UTF-8 was used",
            search_start(path).display()
        )
        .into();
    };
    let decoding = config.decoding;
    let fallback = decoding.fallback.map_or_else(String::new, |fallback| {
        format!(" and `fallback_encoding = \"{}\"`", fallback.name())
    });
    format!(
        "`{}` applied, with `encoding = \"{}\"`{fallback}",
        normalize(&root.join("oxabl.toml")).display(),
        decoding.encoding.name()
    )
    .into()
}
