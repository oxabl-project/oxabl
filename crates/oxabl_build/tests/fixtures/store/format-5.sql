-- The tables of the build store of format 5, as oxabl 9.0.0 created them.
-- A released format never changes. tests/store_format.rs and
-- crates/oxabl/tests/build_tests/build_store.rs read this file.
CREATE TABLE meta (
    key   TEXT PRIMARY KEY,
    value BLOB NOT NULL
) WITHOUT ROWID;

CREATE TABLE paths (
    id   INTEGER PRIMARY KEY,
    path TEXT NOT NULL UNIQUE
);

CREATE TABLE files (
    path_id     INTEGER PRIMARY KEY REFERENCES paths(id),
    present     INTEGER NOT NULL,
    size        INTEGER,
    mtime_ns    INTEGER,
    ctime_ns    INTEGER,
    ino         INTEGER,
    dev         INTEGER,
    hash        BLOB,
    observed_ns INTEGER NOT NULL,
    changed_gen INTEGER NOT NULL,
    tracked_by  INTEGER NOT NULL
);

CREATE TABLE listings (
    path_id     INTEGER PRIMARY KEY REFERENCES paths(id),
    mtime_ns    INTEGER NOT NULL,
    ctime_ns    INTEGER NOT NULL,
    ino         INTEGER NOT NULL,
    observed_ns INTEGER NOT NULL,
    digest      BLOB NOT NULL,
    changed_gen INTEGER NOT NULL
);

CREATE TABLE analyses (
    path_id      INTEGER PRIMARY KEY REFERENCES paths(id),
    analysed_gen INTEGER NOT NULL,
    content_hash BLOB NOT NULL,
    completeness BLOB NOT NULL,
    unmodelled   BLOB NOT NULL,
    edges        BLOB NOT NULL,
    unresolved   BLOB NOT NULL,
    observations BLOB NOT NULL
);

CREATE TABLE results (
    unit_id      INTEGER PRIMARY KEY REFERENCES paths(id),
    status       INTEGER NOT NULL,
    key          BLOB,
    components   BLOB NOT NULL,
    compiled_gen INTEGER NOT NULL,
    origin       INTEGER NOT NULL,
    duration_ms  INTEGER NOT NULL,
    finished_at  INTEGER NOT NULL,
    note         TEXT
);

CREATE TABLE outputs (
    unit_id  INTEGER NOT NULL REFERENCES paths(id),
    path     TEXT NOT NULL,
    size     INTEGER NOT NULL,
    mtime_ns INTEGER NOT NULL,
    ctime_ns INTEGER NOT NULL,
    ino      INTEGER NOT NULL,
    hash     BLOB NOT NULL,
    observed_ns INTEGER NOT NULL,
    PRIMARY KEY (unit_id, path)
) WITHOUT ROWID;

CREATE UNIQUE INDEX outputs_by_path ON outputs(path);

CREATE TABLE observed (
    unit_id INTEGER PRIMARY KEY REFERENCES paths(id),
    closure BLOB NOT NULL
);

CREATE TABLE environments (
    identity   BLOB PRIMARY KEY,
    record     TEXT NOT NULL,
    first_seen INTEGER NOT NULL
) WITHOUT ROWID;
