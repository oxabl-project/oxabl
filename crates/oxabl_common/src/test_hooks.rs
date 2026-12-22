//! Switches that only a build with the test-only `test-panics` feature reads.

/// Whether `OXABL_TEST_MULTI_DATABASE=1` asks for multi-database mode. Always
/// `false` without the feature, so a release binary cannot turn the mode on.
pub fn multi_database_gate() -> bool {
    #[cfg(feature = "test-panics")]
    return std::env::var_os("OXABL_TEST_MULTI_DATABASE").is_some_and(|value| value == "1");
    #[cfg(not(feature = "test-panics"))]
    false
}

/// Fails a test build when a lookup that reads a schema of one database is
/// asked about a schema of two or more (`multi`). The lookup answers `None`
/// there, which a caller can read as "no such table". A release build answers
/// `None` and goes on.
#[track_caller]
pub fn refuse_multi(multi: bool) {
    #[cfg(feature = "test-panics")]
    assert!(
        !multi,
        "a lookup of one database read a schema of two or more databases"
    );
    #[cfg(not(feature = "test-panics"))]
    let _ = multi;
}
