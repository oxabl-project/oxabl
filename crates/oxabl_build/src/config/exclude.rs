//! The exclude globs of `oxabl build`.
//!
//! The matcher lives in `oxabl_workspace`, because `[workspace.sources].exclude`
//! and `[build].exclude` have the same meaning and the analysis walks apply the
//! first one. This re-export keeps the build configuration's name for it.

pub use oxabl_workspace::Excludes;
