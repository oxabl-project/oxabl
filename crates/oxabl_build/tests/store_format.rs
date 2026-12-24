//! A change to the form of the store on disk needs a new `STORE_FORMAT`.
//!
//! A store whose `user_version` is `STORE_FORMAT` is read as it is. When the
//! tables or a stored encoding change and the number does not, the new code
//! reads an old store as its own and fails on it. Each format has a row in
//! [`FORMATS`] with the fingerprint of its tables and of its encodings, and the
//! row of `STORE_FORMAT` must be the fingerprint of the current code.

use oxabl_build::kinds::{EdgeKind, ObservationKind, degraded_reason, unresolved_reason};
use oxabl_build::schema_use::{FileWords, ValueEnds, WholeSchema};
use oxabl_build::signature::NoSignature;
use oxabl_build::store::{
    self, Analysis, BinaryRow, Edge, Observation, ObservedClosure, STORE_FORMAT, Store,
    UnmodelledPlace, Unresolved,
};
use oxabl_build::worker::compile::CompilerMessage;
use rusqlite::Connection;
use tempfile::TempDir;

struct Format {
    format: i32,
    /// The fingerprint of the tables and indexes.
    tables: &'static str,
    /// The fingerprint of the blobs and stored codes. Empty for a format that
    /// is older than this test.
    encodings: &'static str,
}

/// One row for each format, oldest first. A row never changes: a new form of
/// the store is a new `STORE_FORMAT` and a new row.
const FORMATS: &[Format] = &[
    Format {
        format: 5,
        tables: "30bb31c8fd9dae7e3e3b61c98d88708ffb3426026fe076cf1a0a62e1ace27cb5",
        encodings: "",
    },
    Format {
        format: 6,
        tables: "85810db72fc5c5db85632f0b1a7d53714cffaccbe4d513c8187b8426a776eb4a",
        encodings: "d948b4ba4030784af77b000a2d1d592d75c500c4c08248aec72bdcf1b6e33005",
    },
    Format {
        format: 7,
        tables: "fa961bebb1b3daf169b0faca6ccd69b07589dc1a74161eb5be95afdd40098aa5",
        encodings: "70b6388cc929a4bbf3946864edd6d34517390a7727932d9ddb5ef805c6819bec",
    },
    Format {
        format: 8,
        tables: "4aebabe5eb7610b7418abc99715aa2c1cb72fc6f7fa8b8e2e2c7bc392141e5b5",
        encodings: "70b6388cc929a4bbf3946864edd6d34517390a7727932d9ddb5ef805c6819bec",
    },
    Format {
        format: 9,
        tables: "d9e6612ff0f0c06813240a0b0bb34a1cb249359297c41ab1029d88653d64c1e2",
        encodings: "2a0da20c3eb06aa11fb32795ac9c08db6ea930012242d28c94c43665bc3a557d",
    },
    Format {
        format: 10,
        tables: "76438060e781e94fafa6ea2be2c67952c1011f37f9c2798f7e3bca82df6371ae",
        encodings: "e6b27a9b2d259b78fd60822430be0d698e357cda82c5ee2df55fb9de3b85c571",
    },
];

const FORMAT_5_TABLES: &str = include_str!("fixtures/store/format-5.sql");

/// The tables and indexes of `connection`, each statement with its runs of
/// white space made one space.
fn tables_fingerprint(connection: &Connection) -> String {
    let mut statement = connection
        .prepare(
            "SELECT type, name, tbl_name, sql FROM sqlite_master
             WHERE name NOT LIKE 'sqlite_%' ORDER BY type, name",
        )
        .unwrap();
    let rows = statement
        .query_map([], |row| {
            let sql: Option<String> = row.get(3)?;
            Ok(format!(
                "{} {} {} {}\n",
                row.get::<_, String>(0)?,
                row.get::<_, String>(1)?,
                row.get::<_, String>(2)?,
                sql.unwrap_or_default()
                    .split_whitespace()
                    .collect::<Vec<_>>()
                    .join(" "),
            ))
        })
        .unwrap();
    let mut hasher = blake3::Hasher::new();
    for row in rows {
        hasher.update(row.unwrap().as_bytes());
    }
    hasher.finalize().to_hex().to_string()
}

fn current_tables() -> String {
    let dir = TempDir::new().unwrap();
    Store::open_writer(dir.path())
        .unwrap()
        .store
        .close()
        .unwrap();
    let connection = Connection::open(Store::path_in(dir.path())).unwrap();
    tables_fingerprint(&connection)
}

/// Each stored encoding of one fixed value, and each stored code.
fn current_encodings() -> String {
    let edges: Vec<Edge> = (0..=u8::MAX)
        .filter_map(EdgeKind::from_code)
        .enumerate()
        .map(|(index, kind)| Edge {
            kind,
            target: 3 + index as u32,
            name: kind.carries_name().then(|| format!("name{index}")),
        })
        .collect();
    let observations: Vec<Observation> = (0..=u8::MAX)
        .filter_map(ObservationKind::from_code)
        .enumerate()
        .map(|(index, kind)| Observation {
            kind,
            path: 40 + index as u32,
        })
        .collect();
    let analysis = Analysis {
        analysed_gen: 7,
        content_hash: [1; 32],
        completeness: vec![
            degraded_reason::PARSE_RECOVERED,
            degraded_reason::UNRESOLVED_INCLUDE,
            degraded_reason::UNREADABLE_INCLUDE,
            degraded_reason::PREPROCESSOR_LOSS,
            degraded_reason::UNMODELLED_STATEMENT,
            degraded_reason::ANALYSIS_FAILED,
        ],
        unmodelled_sites: vec![UnmodelledPlace {
            path: "src/a.p".to_string(),
            line: 12,
            column: 5,
        }],
        edges,
        unresolved: [
            unresolved_reason::ABSENT_FROM_WORKSPACE,
            unresolved_reason::PRESENT_BUT_UNUSABLE,
            unresolved_reason::UNKNOWABLE,
            unresolved_reason::EXTERNAL,
            unresolved_reason::COMPUTED_NAME,
        ]
        .into_iter()
        .map(|reason| Unresolved {
            kind: EdgeKind::Program,
            name: format!("r{reason}.p"),
            reason,
        })
        .collect(),
        observations,
        signature: Some(Ok([9; 32])),
        signature_words: Some(vec![1, 2]),
    };
    let refused: Vec<u8> = (0..=u8::MAX)
        .filter_map(NoSignature::from_code)
        .flat_map(|why| {
            let without = Analysis {
                signature: Some(Err(why)),
                ..analysis.clone()
            };
            without.encode().signature.unwrap()
        })
        .collect();
    let found = FileWords {
        words: ["order".to_string(), "cust".to_string()].into(),
        parts: ["num".to_string()].into(),
        value_ends: Some(ValueEnds {
            names: ["name".to_string()].into(),
            from_a_reference: true,
        }),
        references: true,
    };
    let words: Vec<u8> = (0..=u8::MAX)
        .filter_map(WholeSchema::from_code)
        .map(Err)
        .chain([Ok(FileWords::default()), Ok(found)])
        .flat_map(|words| {
            let encoded = store::encode_words(&words);
            assert_eq!(store::decode_words(&encoded).unwrap(), words);
            encoded
        })
        .collect();
    let analysis = analysis.encode();
    let closure = store::encode_observed(&ObservedClosure {
        files: vec!["src/a.p".to_string()],
        absent: vec!["inc/b.i".to_string()],
        classes: vec!["src/C.cls".to_string()],
    });
    let binary = BinaryRow {
        path: "bin/oxabl".to_string(),
        size: 1,
        mtime_ns: 2,
        ctime_ns: 3,
        ino: 4,
        ino_high: 5,
        dev: 6,
        observed_ns: 7,
        hash: [8; 32],
    }
    .encode();
    let messages = store::encode_messages(&[CompilerMessage {
        kind: "warning".to_string(),
        number: "214".to_string(),
        file: "src/a.p".to_string(),
        row: "3".to_string(),
        column: "1".to_string(),
        text: "a text".to_string(),
    }]);
    let codes = [
        store::SUCCESS,
        store::FAILED,
        store::COMPILED,
        store::LOCAL_CACHE,
        store::REMOTE_CACHE,
    ];
    let mut hasher = blake3::Hasher::new();
    for blob in [
        &analysis.completeness[..],
        &analysis.unmodelled_sites,
        &analysis.edges,
        &analysis.unresolved,
        &analysis.observations,
        analysis.signature.as_deref().unwrap(),
        &refused,
        analysis.signature_words.as_deref().unwrap(),
        &words,
        &closure,
        &binary,
        &messages,
        &codes,
        &(store::SECTIONS as u64).to_le_bytes(),
    ] {
        hasher.update(&(blob.len() as u64).to_le_bytes());
        hasher.update(blob);
    }
    hasher.finalize().to_hex().to_string()
}

#[test]
fn the_store_format_names_the_current_form_of_the_store() {
    let tables = current_tables();
    let encodings = current_encodings();
    let last = FORMATS.last().unwrap();
    let advice = format!(
        "the build store changed: give it a new format. Set STORE_FORMAT in \
         crates/oxabl_build/src/store/ddl.rs to {next}, add the row \
         `Format {{ format: {next}, tables: \"{tables}\", encodings: \"{encodings}\" }}` \
         to FORMATS, and write in docs/design/build-tool/store.md what format {next} \
         changes. Never change the row of a format that a release has written.",
        next = last.format + 1,
    );
    assert_eq!(
        last.format, STORE_FORMAT,
        "STORE_FORMAT is {STORE_FORMAT} and the last row of FORMATS is format {}: add the row \
         `Format {{ format: {STORE_FORMAT}, tables: \"{tables}\", encodings: \"{encodings}\" }}` \
         and never remove a row",
        last.format,
    );
    assert_eq!(last.tables, tables, "the tables changed; {advice}");
    assert_eq!(last.encodings, encodings, "an encoding changed; {advice}");
}

#[test]
fn the_formats_are_listed_once_and_in_order() {
    for pair in FORMATS.windows(2) {
        assert!(
            pair[0].format < pair[1].format,
            "format {} comes after format {}",
            pair[1].format,
            pair[0].format
        );
    }
}

/// The fingerprint of format 5 is that of the tables of oxabl 9.0.0, so the
/// row of a released format cannot move to the current tables.
#[test]
fn format_5_is_the_store_of_oxabl_9() {
    let connection = Connection::open_in_memory().unwrap();
    connection.execute_batch(FORMAT_5_TABLES).unwrap();
    let row = FORMATS.iter().find(|row| row.format == 5).unwrap();
    assert_eq!(row.tables, tables_fingerprint(&connection));
    assert_ne!(
        row.tables,
        current_tables(),
        "format 5 has the tables of the current format"
    );
}
