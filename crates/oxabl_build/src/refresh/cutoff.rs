//! Early cutoff: a stored analysis that read a file whose bytes changed and
//! whose token hash did not still holds, when nothing else it read could make
//! the old and the new text read differently (`docs/design/build-tool/store.md`,
//! "Token hashes").

use rustc_hash::FxHashSet;

use oxabl_workspace::PreprocessorConfig;

use super::files::{Current, Files};
use super::intern::Interner;
use crate::kinds::ObservationKind;
use crate::store::Analysis;

/// The changed files of one refresh whose token hash did not change, and what
/// an analysis that read one must satisfy to be kept.
pub struct Cutoff {
    /// The files whose bytes changed and whose text has the token hash it had.
    pub token_equal: FxHashSet<u32>,
    /// The canonical paths of `token_equal`.
    token_equal_names: FxHashSet<String>,
    /// The tracked files whose name `{&FILE-NAME}` could not expand into
    /// neutral text: a quote or a `~` in its canonical path. The name is the
    /// one an include reference or a `RUN` wrote, which names the same file.
    awkward_paths: FxHashSet<u32>,
    /// Whether the predefined names of `[workspace.preprocessor]` expand to
    /// neutral text.
    environment_neutral: bool,
}

impl Cutoff {
    pub fn new(files: &Files, interner: &Interner, preprocessor: &PreprocessorConfig) -> Self {
        let token_equal = token_equal(files);
        if token_equal.is_empty() {
            return Cutoff {
                token_equal,
                token_equal_names: FxHashSet::default(),
                awkward_paths: FxHashSet::default(),
                environment_neutral: false,
            };
        }
        let name_of = |id: u32| interner.name_of(id).unwrap_or_default();
        let token_equal_names = token_equal.iter().map(|id| name_of(*id)).collect();
        let awkward_paths = files
            .ids()
            .filter(|id| name_of(*id).contains(['"', '\'', '~']))
            .collect();
        Cutoff {
            token_equal,
            token_equal_names,
            awkward_paths,
            environment_neutral: environment_is_neutral(preprocessor),
        }
    }

    /// Whether `analysis`, which read a file of `token_equal`, still holds for
    /// the new text of that file. Every file it read must have a token hash,
    /// since one without could make the text around a dropped comment read
    /// differently (a define with an open quote), and no place it holds may be
    /// in a file whose lines moved.
    pub fn holds(&self, analysis: &Analysis, files: &Files) -> bool {
        if !self.environment_neutral {
            return false;
        }
        for observation in &analysis.observations {
            if observation.kind != ObservationKind::Read {
                continue;
            }
            let Some(tracked) = files.get(observation.path) else {
                return false;
            };
            if !matches!(
                tracked.current,
                Current::Present {
                    tokens: Some(_),
                    ..
                }
            ) {
                return false;
            }
            if self.awkward_paths.contains(&observation.path) {
                return false;
            }
        }
        analysis
            .unmodelled_sites
            .iter()
            .all(|site| !self.token_equal_names.contains(&site.path))
    }
}

/// The changed files whose old and new token hashes are equal.
fn token_equal(files: &Files) -> FxHashSet<u32> {
    files
        .changed
        .iter()
        .copied()
        .filter(|id| {
            let Some(tracked) = files.get(*id) else {
                return false;
            };
            let Some(old) = tracked.old.as_ref() else {
                return false;
            };
            match (old.present, old.tokens, tracked.current) {
                (
                    true,
                    Some(before),
                    Current::Present {
                        tokens: Some(now), ..
                    },
                ) => before == now,
                _ => false,
            }
        })
        .collect()
}

/// Whether each predefined name the configuration gives a value expands to
/// text that cannot open a comment or a string or escape a byte.
fn environment_is_neutral(preprocessor: &PreprocessorConfig) -> bool {
    let neutral = |value: &str| {
        value
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, ' ' | '.' | '-' | '_'))
    };
    neutral(&preprocessor.opsys)
        && neutral(&preprocessor.window_system)
        && preprocessor.proversion.as_deref().is_none_or(neutral)
}
