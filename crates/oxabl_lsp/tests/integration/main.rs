//! Consolidated integration tests for `oxabl_lsp`.
//!
//! Grouping independent integration test modules into a single test binary
//! avoids linking dozens of nearly identical executables per test run.

#[path = "../support/mod.rs"]
mod support;
#[path = "../support/wait.rs"]
mod wait;

mod bound_root;
mod cancellation_e2e;
mod code_lens_e2e;
mod config_anchor_e2e;
mod config_e2e;
mod cross_file_invalidation;
mod debounce_e2e;
mod document_symbol_e2e;
mod features_e2e;
mod file_uri;
mod formatting_e2e;
mod inactive_regions_panic;
mod lifecycle;
mod panic_containment;
mod parity_lsp;
mod publish;
mod related_canonical;
mod watcher_e2e;
