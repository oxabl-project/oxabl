//! Consolidated integration tests for `oxabl_formatter`.
//!
//! Grouping independent integration test modules into a single test binary
//! avoids linking dozens of nearly identical executables per test run.

mod attachment;
mod compiler_forms;
mod formatting;
mod idempotency;
mod keyword_fix;
mod keyword_names;
mod layout_indent;
mod punctuation;
mod range;
mod safe_default;
mod signature_params;
mod stable_findings;
mod tab_literals;
