//! Switches that only a test build reads.

/// Fails a test build when a lookup that reads a schema of one database is
/// asked about a schema of two or more (`multi`). The lookup answers `None`
/// there, which a caller can read as "no such table". A release build answers
/// `None` and goes on. The feature `refuse-multi` turns it on, which
/// `test-panics` holds: a crate that needs this check only takes the small one,
/// because its benches would run the counters of the other.
#[track_caller]
pub fn refuse_multi(multi: bool) {
    #[cfg(feature = "refuse-multi")]
    assert!(
        !multi,
        "a lookup of one database read a schema of two or more databases"
    );
    #[cfg(not(feature = "refuse-multi"))]
    let _ = multi;
}
