//! The store holds what each file of a closure shows about schema names, by
//! the content that was read, so a compile key can take it without a read.

use crate::build_support;

use build_support::Workspace;
use oxabl_build::schema_use::FileWords;
use oxabl_build::store::decode_words;
use rusqlite::Connection;

fn workspace() -> Workspace {
    let workspace = Workspace::with_sources("include_paths = [\"inc\"]");
    workspace.write(
        "inc/a.i",
        "DEFINE VARIABLE fromInclude AS INTEGER NO-UNDO.\n",
    );
    workspace.write("src/one.p", "{a.i}\nMESSAGE \"one\".\n");
    workspace.write(
        "src/Held.cls",
        "CLASS Held:\n  DEFINE PUBLIC VARIABLE declared AS INTEGER NO-UNDO.\n  METHOD PUBLIC VOID Go():\n    MESSAGE onlyInTheBody.\n  END METHOD.\nEND CLASS.\n",
    );
    workspace
}

fn connection(workspace: &Workspace) -> Connection {
    Connection::open(workspace.state_dir().join("state.db")).unwrap()
}

fn count(workspace: &Workspace, query: &str) -> i64 {
    connection(workspace)
        .query_row(query, [], |row| row.get(0))
        .unwrap()
}

/// The stored words of the file at `path`, as the file is now.
fn words_of(workspace: &Workspace, path: &str) -> FileWords {
    let bytes: Vec<u8> = connection(workspace)
        .query_row(
            "SELECT words FROM file_words JOIN files USING (hash)
             JOIN paths ON paths.id = files.path_id WHERE paths.path = ?1",
            [path],
            |row| row.get(0),
        )
        .unwrap();
    decode_words(&bytes).unwrap().unwrap()
}

/// Every content that a file has holds words, and no other content does.
fn words_are_current(workspace: &Workspace) {
    let missing = "SELECT COUNT(*) FROM files
                   WHERE hash IS NOT NULL AND hash NOT IN (SELECT hash FROM file_words)";
    assert_eq!(count(workspace, missing), 0);
    let left = "SELECT COUNT(*) FROM file_words
                WHERE hash NOT IN (SELECT hash FROM files WHERE hash IS NOT NULL)";
    assert_eq!(count(workspace, left), 0);
}

#[test]
fn the_words_of_each_file_follow_its_content() {
    let workspace = workspace();
    workspace.plan().succeeded();
    words_are_current(&workspace);
    assert!(
        words_of(&workspace, "inc/a.i")
            .words
            .contains("frominclude")
    );
    assert!(words_of(&workspace, "src/one.p").references);

    // A change of a comment keeps the analysis and still changes the words.
    workspace.write(
        "inc/a.i",
        "DEFINE VARIABLE fromInclude AS INTEGER NO-UNDO. /* c */\n",
    );
    workspace.plan().succeeded();
    words_are_current(&workspace);

    workspace.write("inc/a.i", "DEFINE VARIABLE renamed AS INTEGER NO-UNDO.\n");
    workspace.plan().succeeded();
    words_are_current(&workspace);
    assert!(words_of(&workspace, "inc/a.i").words.contains("renamed"));
}

#[test]
fn a_new_analysis_identity_takes_the_words_again() {
    let workspace = workspace();
    workspace.plan().succeeded();
    connection(&workspace)
        .execute("UPDATE file_words SET words = x'00'", [])
        .unwrap();
    workspace.write("src/two.p", "MESSAGE \"two\".\n");
    workspace.write(
        "oxabl.toml",
        "[workspace]\nname = \"t\"\n[workspace.sources]\ndirectories = [\"src\"]\ninclude_paths = [\"inc\", \"src\"]\n",
    );
    workspace.plan().succeeded();
    words_are_current(&workspace);
    assert!(
        words_of(&workspace, "inc/a.i")
            .words
            .contains("frominclude")
    );
}

#[test]
fn a_class_holds_the_words_of_its_signature() {
    let workspace = workspace();
    workspace.plan().succeeded();
    let bytes: Vec<u8> = connection(&workspace)
        .query_row(
            "SELECT signature_words FROM analyses JOIN paths ON paths.id = analyses.path_id
             WHERE paths.path = 'src/Held.cls'",
            [],
            |row| row.get(0),
        )
        .unwrap();
    let words = decode_words(&bytes).unwrap().unwrap().words;
    assert!(words.contains("declared"), "{words:?}");
    assert!(!words.contains("onlyinthebody"), "{words:?}");
    assert!(
        words_of(&workspace, "src/Held.cls")
            .words
            .contains("onlyinthebody")
    );
}
