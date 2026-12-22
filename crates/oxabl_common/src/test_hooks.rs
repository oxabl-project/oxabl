//! Switches that only a build with the test-only `test-panics` feature reads.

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
