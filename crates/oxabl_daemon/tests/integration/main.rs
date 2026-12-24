//! Consolidated integration tests for `oxabl_daemon`.
//!
//! Grouping independent integration test modules into a single test binary
//! avoids linking dozens of nearly identical executables per test run.

#[path = "../common/mod.rs"]
mod common;

mod cancellation;
mod context_canonical;
#[cfg(windows)]
mod daemon_stop;
mod df_lens_counts;
mod df_references;
mod dst;
mod incremental_graph;
mod ipc;
mod methods;
mod parity_daemon;
mod pass_cost;
mod pass_schema_hash;
mod references_cost;
mod relations;
mod rename_index;
mod schema_tree;
mod threading;
mod tools;
mod transaction_blocks;
mod usage;
mod what_if;
