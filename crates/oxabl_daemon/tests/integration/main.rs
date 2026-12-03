//! Consolidated integration tests for `oxabl_daemon`.
//!
//! Grouping independent integration test modules into a single test binary
//! avoids linking dozens of nearly identical executables per test run.

mod cancellation;
mod context_canonical;
mod dst;
mod incremental_graph;
mod methods;
mod parity_daemon;
mod rename_index;
mod threading;
mod tools;
