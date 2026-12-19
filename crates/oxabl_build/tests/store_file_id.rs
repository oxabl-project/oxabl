//! The store keeps the whole 128-bit file id of NTFS and ReFS: a file id that
//! differs in its high half only is another file, and each row that holds an id
//! gives both halves back.

use oxabl_build::store::{
    BinaryRow, Changes, FileRow, ListingRow, OutputRow, ResultBatch, ResultRow, Store,
};
use tempfile::TempDir;

const HIGH: u64 = 0xFEDC_BA98_7654_3210;
const LOW: u64 = 0x0123_4567_89AB_CDEF;

fn file_row() -> FileRow {
    FileRow {
        present: true,
        size: 12,
        mtime_ns: 3,
        ctime_ns: 4,
        ino: LOW,
        ino_high: HIGH,
        dev: 0xAAAA_BBBB_CCCC_DDDD,
        hash: Some([7; 32]),
        tokens: Some([8; 32]),
        observed_ns: 5,
        changed_gen: 1,
        tracked_by: 1,
    }
}

fn listing_row() -> ListingRow {
    ListingRow {
        mtime_ns: 3,
        ctime_ns: 4,
        ino: LOW,
        ino_high: HIGH,
        observed_ns: 5,
        digest: [9; 32],
        changed_gen: 1,
    }
}

fn binary_row() -> BinaryRow {
    BinaryRow {
        path: "oxabl".to_string(),
        size: 1,
        mtime_ns: 2,
        ctime_ns: 3,
        ino: LOW,
        ino_high: HIGH,
        dev: 6,
        observed_ns: 7,
        hash: [8; 32],
    }
}

#[test]
fn the_rows_of_a_refresh_keep_both_halves_of_a_file_id() {
    let dir = TempDir::new().unwrap();
    let mut store = Store::open_writer(dir.path()).unwrap().store;
    store
        .commit(&Changes {
            new_paths: vec![(1, "a.p".to_string()), (2, "src".to_string())],
            files: vec![(1, file_row())],
            listings: vec![(2, listing_row())],
            binary: Some(binary_row()),
            generation: Some(1),
            ..Changes::default()
        })
        .unwrap();
    store.close().unwrap();

    let mut store = Store::open_writer(dir.path()).unwrap().store;
    let loaded = store.read().unwrap().load().unwrap();
    assert_eq!(loaded.files, vec![(1, file_row())]);
    assert_eq!(loaded.listings, vec![(2, listing_row())]);
    assert_eq!(loaded.binary, Some(binary_row()));
}

#[test]
fn an_output_row_keeps_both_halves_of_a_file_id() {
    let dir = TempDir::new().unwrap();
    let mut store = Store::open_writer(dir.path()).unwrap().store;
    store
        .commit(&Changes {
            new_paths: vec![(1, "a.p".to_string())],
            ..Changes::default()
        })
        .unwrap();
    let output = OutputRow {
        path: "a.r".to_string(),
        size: 1,
        mtime_ns: 2,
        ctime_ns: 3,
        ino: LOW,
        ino_high: HIGH,
        hash: [4; 32],
        observed_ns: 5,
    };
    let result = ResultRow {
        status: 1,
        key: None,
        components: None,
        compiled_gen: 1,
        origin: 0,
        duration_ms: 0,
        finished_at: 0,
        note: None,
        messages: Vec::new(),
    };
    store
        .commit_results(&ResultBatch {
            upserts: vec![(1, result, vec![output.clone()])],
            ..ResultBatch::default()
        })
        .unwrap();
    let results = store.read().unwrap().results().unwrap();
    assert_eq!(results.outputs[&1], vec![output]);
}

#[test]
fn a_binary_row_round_trips_and_a_cut_row_is_no_row() {
    let encoded = binary_row().encode();
    assert_eq!(BinaryRow::decode(&encoded), Some(binary_row()));
    assert_eq!(BinaryRow::decode(&encoded[..87]), None);
}
