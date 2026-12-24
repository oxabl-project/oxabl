//! `apimodel/workspace`: the model of a workspace held in memory, on one
//! thread so that the measured work does not depend on the machine.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use criterion::{Criterion, criterion_group, criterion_main};
use oxabl_apimodel::{Input, build};
use oxabl_schema::Schema;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig};

const CLASS_COUNT: usize = 100;
const METHOD_COUNT: usize = 10;

fn class(n: usize) -> String {
    let mut text = format!(
        "@Tag(name = \"c{n}\").\nCLASS acme.C{n} INHERITS acme.C{base} IMPLEMENTS acme.IRuns:\n  \
         {{acme/state.i mState}}\n  DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO GET. SET.\n",
        base = (n + 1) % CLASS_COUNT,
    );
    for m in 0..METHOD_COUNT {
        writeln!(
            text,
            "  METHOD PUBLIC VOID Run{m}(INPUT who AS CHARACTER, OUTPUT total AS DECIMAL):\n    \
             DEFINE VARIABLE i AS INTEGER NO-UNDO.\n    DO i = 1 TO 10: total = total + i. END.\n  \
             END METHOD."
        )
        .unwrap_or_else(|e| panic!("{e}"));
    }
    text.push_str("END CLASS.\n");
    text
}

fn workspace(c: &mut Criterion) {
    let root = Path::new("/w");
    let mut fs = InMemoryFileSystem::new();
    let mut files: Vec<PathBuf> = Vec::new();
    let mut add = |path: String, text: String| {
        let path = root.join(path);
        fs.insert(path.clone(), text);
        files.push(path);
    };
    add(
        "src/acme/state.i".to_string(),
        "DEFINE VARIABLE {1} AS CHARACTER NO-UNDO.\n".to_string(),
    );
    add(
        "src/acme/IRuns.cls".to_string(),
        "INTERFACE acme.IRuns:\nEND INTERFACE.\n".to_string(),
    );
    for n in 0..CLASS_COUNT {
        add(format!("src/acme/C{n}.cls"), class(n));
    }
    let include_paths = [root.join("src")];
    let predefined = PreprocessorConfig::default();
    let schema = Schema::empty();
    let input = Input {
        root,
        files: &files,
        fs: &fs,
        include_paths: &include_paths,
        root_relative_paths: &[],
        predefined: &predefined,
        schema: &schema,
        case_insensitive_lookup: false,
        threads: 1,
    };
    assert_eq!(build(&input).types.len(), CLASS_COUNT + 1);
    c.bench_function("apimodel/workspace", |b| {
        b.iter(|| build(std::hint::black_box(&input)));
    });
}

criterion_group!(benches, workspace);
criterion_main!(benches);
