//! Switches that only a build with the test-only `test-panics` feature reads.

/// Whether `OXABL_TEST_MULTI_DATABASE=1` asks for multi-database mode. Always
/// `false` without the feature, so a release binary cannot turn the mode on.
pub fn multi_database_gate() -> bool {
    #[cfg(feature = "test-panics")]
    return std::env::var_os("OXABL_TEST_MULTI_DATABASE").is_some_and(|value| value == "1");
    #[cfg(not(feature = "test-panics"))]
    false
}
