//! Consolidated `build_tests` integration tests for `oxabl`.
//!
//! Grouping independent integration test modules into one binary avoids linking
//! dozens of nearly identical executables on every test run.

#[path = "../build_support/mod.rs"]
mod build_support;
#[path = "../common/mod.rs"]
mod common;
#[path = "../common/rename_shapes.rs"]
mod rename_shapes;

mod build_beside_source;
mod build_beside_source_cache;
mod build_beside_source_owned;
mod build_cache_fetch_batch_api;
mod build_cache_hook_api;
mod build_cache_local;
mod build_cache_local_api;
mod build_cache_local_index;
mod build_cache_seam_api;
mod build_cache_trust;
mod build_cache_verify;
mod build_class_cycles;
mod build_class_keys;
mod build_class_rcode;
mod build_class_resolution;
mod build_class_signature;
mod build_compile_basic;
mod build_compile_cancel;
mod build_compile_classes;
mod build_compile_faults;
mod build_compile_messages;
mod build_compile_named;
mod build_compile_results;
mod build_config;
mod build_encrypted;
mod build_gitignore;
mod build_key_inherited;
mod build_key_inherited_record;
mod build_key_inputs;
mod build_key_rules;
mod build_key_vectors;
mod build_log;
mod build_observed;
mod build_overlay;
mod build_own_directory;
mod build_package_root;
mod build_plan_aliases;
mod build_plan_condition_forms;
mod build_plan_cutoff;
mod build_plan_dead_branch;
mod build_plan_json;
mod build_plan_layout;
mod build_plan_macro_include;
mod build_plan_named;
mod build_plan_never_compiled;
mod build_plan_parity;
mod build_plan_race;
mod build_plan_refresh;
mod build_plan_since;
mod build_pool_api;
mod build_probe_cli;
mod build_queue_api;
mod build_rcode_oracle;
#[cfg(not(feature = "remote-cache"))]
mod build_remote_absent;
mod build_rename;
mod build_run_cli;
mod build_runtime_fake;
mod build_sample_check;
mod build_schema_key;
mod build_schema_reuse;
mod build_startup;
mod build_store;
mod build_store_identity;
mod build_store_words;
mod build_view_cli;
mod build_wrapper;
mod build_yield;
#[cfg(unix)]
mod check_delta;
#[cfg(unix)]
mod db_up;
#[cfg(windows)]
mod db_up_windows;
mod schema_drift;
#[cfg(unix)]
mod schema_scratch;
mod schema_workers;
