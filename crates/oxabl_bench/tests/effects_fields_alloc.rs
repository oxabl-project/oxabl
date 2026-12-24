//! A run of `oxabl check` pays nothing for the field facts of the database
//! effects when no enabled rule reads them, and keeps nothing for each line of
//! a file it reaches.
//!
//! The field uses, the record uses, the joins and the fields of each effect
//! cost time in every file and, in the summaries that a run keeps for each
//! file it reaches, memory for the whole run. This test measures both on a
//! synthetic workspace where every statement names fields of a table:
//!
//! - the bytes that the summaries of a run keep for each file
//!   (`LintPipeline::build_run_effect_summaries`, what `oxabl check` builds),
//!   apart from the calls of each file, which its lint takes and frees, and
//! - the allocations of the lint run of one file for each field it names, with
//!   a strict rule that reads database effects enabled.
//!
//! The kept bytes are measured again with empty lines added to each file.
//!
//! These two are measured as a slope between two sizes, so the cost of the first
//! file and of the lazy statics is not counted. All input is synthetic.

use std::path::PathBuf;

use oxabl_bench::alloc::{Counting, measure, measure_here};
use oxabl_lint::CalleeSummaries;
use oxabl_pipeline::{LintPipeline, PipelineConfig};
use oxabl_schema::SchemaLoader;
use oxabl_workspace::InMemoryFileSystem;

#[global_allocator]
static ALLOCATOR: Counting = Counting;

const FEW_FILES: usize = 20;
const MANY_FILES: usize = 60;
const FEW_USES: usize = 50;
const MANY_USES: usize = 250;
const FIELDS: usize = 20;
/// Statements for each procedure of a generated file, so a file has several
/// units and several searches.
const STATEMENTS: usize = 12;

/// The bytes that the summaries keep for each file to the end of the run: the
/// units and their solved summaries, about 2,900. With the effects kept it is
/// 24,500, and with the field facts 48,500.
const MAX_RETAINED_BYTES_PER_FILE: f64 = 3_300.0;
/// The bytes of the calls of each file, which the summaries keep until the lint
/// of the file takes them. A file here has one call and four procedures.
const MAX_CALL_BYTES_PER_FILE: f64 = 1_500.0;
/// The empty lines that are added to each file.
const PADDING_LINES: usize = 4_000;
/// The bytes that the added lines may add to what is kept for each file. A
/// table of line starts for each file adds four for each line.
const MAX_BYTES_OF_PADDING_PER_FILE: f64 = 1_000.0;
/// The allocations of the lint run for each field that a file names. The
/// scope analysis, the semantic pass and the rules take 17; the field facts of
/// the effects add 15.
const MAX_ALLOCATIONS_PER_FIELD_USE: f64 = 20.0;

fn schema() -> oxabl_schema::Schema {
    let mut df = String::from("ADD TABLE \"item\"\n  AREA \"Data\"\n\n");
    for field in 0..FIELDS {
        df.push_str(&format!(
            "ADD FIELD \"f{field}\" OF \"item\" AS character\n  FORMAT \"x(8)\"\n\n"
        ));
    }
    df.push_str(
        "ADD INDEX \"i\" ON \"item\"\n  UNIQUE\n  PRIMARY\n  INDEX-FIELD \"f0\" ASCENDING\n\n.\n",
    );
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/s.df"), df);
    let (schema, problems) = SchemaLoader::load_files(&[PathBuf::from("/s.df")], &fs);
    assert!(problems.is_empty(), "{problems:?}");
    schema
}

fn config() -> PipelineConfig {
    let mut config = PipelineConfig {
        schema: schema(),
        schema_loaded: true,
        include_paths: vec![PathBuf::from("/w")],
        ..PipelineConfig::default()
    };
    config
        .lint_severities
        .base_mut()
        .enable_group("strict.transactions");
    config
        .lint_severities
        .base_mut()
        .enable_group("strict.access");
    config
}

/// A program that reads and writes fields of `item` in `STATEMENTS` places of
/// each of its procedures, and runs the next program.
fn program(at: usize, next: Option<usize>) -> String {
    let mut text = String::new();
    for procedure in 0..4 {
        text.push_str(&format!("PROCEDURE p{procedure}:\n"));
        for s in 0..STATEMENTS {
            let a = (s * 3) % FIELDS;
            let b = (s * 3 + 1) % FIELDS;
            text.push_str(&format!(
                "  FIND FIRST item WHERE item.f{a} = \"x\" AND item.f{b} = \"y\" NO-LOCK NO-ERROR.\n  item.f{a} = item.f{b}.\n"
            ));
        }
        text.push_str("END PROCEDURE.\n");
    }
    if let Some(next) = next {
        text.push_str(&format!("RUN p{next}.p.\n"));
    }
    let _ = at;
    text
}

fn workspace(files: usize, padding: usize) -> (InMemoryFileSystem, Vec<PathBuf>) {
    let mut fs = InMemoryFileSystem::new();
    let mut known = Vec::new();
    for at in 0..files {
        let path = PathBuf::from(format!("/w/p{at}.p"));
        fs.insert(
            path.clone(),
            program(at, (at + 1 < files).then_some(at + 1)) + &"\n".repeat(padding),
        );
        known.push(path);
    }
    (fs, known)
}

/// What the summaries of a run keep.
struct Kept {
    /// Bytes that are still held when each file has been linted.
    to_the_end: u64,
    /// Bytes of the calls, which the lint of each file takes.
    calls: u64,
    reached: usize,
}

fn retained(files: usize, padding: usize) -> Kept {
    let (fs, known) = workspace(files, padding);
    let config = config();
    let pipeline = LintPipeline::new(&config, &fs);
    // One build first, so the lazy statics are not counted.
    drop(pipeline.build_run_effect_summaries(&known, 1));
    // The build runs on a thread of its own, which `measure_here` leaves out.
    let (summaries, usage) = measure(|| pipeline.build_run_effect_summaries(&known, 1));
    let reached = known.iter().filter(|p| summaries.file(p).is_some()).count();
    let ((), taken) = measure(|| {
        for file in known.iter().filter_map(|p| summaries.file(p)) {
            drop(file.take_file_calls());
        }
    });
    drop(summaries);
    Kept {
        to_the_end: u64::try_from(usage.retained + taken.retained).unwrap_or(0),
        calls: u64::try_from(-taken.retained).unwrap_or(0),
        reached,
    }
}

/// A file that names `uses` fields of `item` (two for each statement).
fn named(uses: usize) -> String {
    let mut text = String::from("DO TRANSACTION:\n");
    for s in 0..uses / 2 {
        let a = s % FIELDS;
        let b = (s + 1) % FIELDS;
        text.push_str(&format!(
            "  FIND FIRST item WHERE item.f{a} = \"x\" EXCLUSIVE-LOCK NO-ERROR.\n  item.f{b} = \"y\".\n"
        ));
    }
    text.push_str("END.\n");
    text
}

fn allocations(uses: usize) -> u64 {
    let config = config();
    let fs = InMemoryFileSystem::new();
    let pipeline = LintPipeline::new(&config, &fs);
    let source = named(uses);
    // One run first, so the lazy statics and the rule registry are not
    // counted.
    drop(pipeline.run(&source));
    let (result, usage) = measure_here(|| pipeline.run(&source));
    assert!(!result.failed_run());
    usage.allocations
}

/// The counters are global, so the two measurements run in one test, one
/// after the other.
#[test]
fn field_facts_cost_nothing_when_no_rule_reads_them() {
    let few = retained(FEW_FILES, 0);
    let many = retained(MANY_FILES, 0);
    assert_eq!(
        (few.reached, many.reached),
        (FEW_FILES, MANY_FILES),
        "the summaries reached every file"
    );
    let added = (MANY_FILES - FEW_FILES) as f64;
    let per_file = many.to_the_end.saturating_sub(few.to_the_end) as f64 / added;
    let calls_per_file = many.calls.saturating_sub(few.calls) as f64 / added;
    eprintln!(
        "retained: {} bytes for {FEW_FILES} files, {} for {MANY_FILES}: {per_file} each, \
         and {calls_per_file} of calls",
        few.to_the_end, many.to_the_end
    );
    assert!(few.calls > 0, "the summaries keep the calls for the lint");

    let padded = retained(MANY_FILES, PADDING_LINES);
    assert_eq!(
        padded.reached, MANY_FILES,
        "the summaries reached every file"
    );
    let padding = padded.to_the_end.saturating_sub(many.to_the_end) as f64 / MANY_FILES as f64;
    eprintln!(
        "retained with {PADDING_LINES} more lines: {}, {padding} more each",
        padded.to_the_end
    );

    let few = allocations(FEW_USES);
    let many = allocations(MANY_USES);
    let per_use = many.saturating_sub(few) as f64 / (MANY_USES - FEW_USES) as f64;
    eprintln!("allocations: {few} for {FEW_USES} uses, {many} for {MANY_USES}: {per_use} each");

    let mut problems = Vec::new();
    if per_file > MAX_RETAINED_BYTES_PER_FILE {
        problems.push(format!(
            "the summaries keep {per_file} bytes for each file, over \
             {MAX_RETAINED_BYTES_PER_FILE}: the effects of each file are kept for a run that \
             reads none of them"
        ));
    }
    if calls_per_file > MAX_CALL_BYTES_PER_FILE {
        problems.push(format!(
            "the calls of each file take {calls_per_file} bytes, over {MAX_CALL_BYTES_PER_FILE}"
        ));
    }
    if padding > MAX_BYTES_OF_PADDING_PER_FILE {
        problems.push(format!(
            "{PADDING_LINES} more lines in a file add {padding} bytes to what the summaries \
             keep for it, over {MAX_BYTES_OF_PADDING_PER_FILE}: a table for each line of each \
             file is kept for the whole run"
        ));
    }
    if per_use > MAX_ALLOCATIONS_PER_FIELD_USE {
        problems.push(format!(
            "{per_use} allocations for each field use, over {MAX_ALLOCATIONS_PER_FIELD_USE}: \
             the field facts of the effects are computed for a run that reads none"
        ));
    }
    assert!(problems.is_empty(), "{problems:#?}");
}
