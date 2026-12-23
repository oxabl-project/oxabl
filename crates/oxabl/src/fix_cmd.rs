//! `oxabl fix`: apply the source actions to files.
//!
//! The edits are the language server's: `oxabl_pipeline::FormatPipeline::keyword_fix`,
//! `oxabl_pipeline::usings::organize_usings` and
//! `oxabl_pipeline::appbuilder::strip_text`, applied in that order from the last
//! to the first (the markup first, so that the later steps read the text that
//! stays). This module reads files, writes them back in their own encoding, and
//! reports.
//! A file that the fixes refuse (it does not parse, or the guard trips) is left
//! as it is. In write and `--stdout` mode that does not move the exit code, as
//! for `oxabl format`. Under `--check` a file that was not checked fails the run
//! with exit 3, because a gate that skipped a file has not passed it; a file
//! that does not parse may pass with `--allow-unparsed`, a defect never.

use std::path::Path;
use std::process::ExitCode;

use oxabl_daemon::completion::WalkedCatalog;
use oxabl_pipeline::usings::{OrganizeRequest, organize_usings};
use oxabl_pipeline::{FormatPipeline, KeywordFixes, PipelineConfig, RawUnit, appbuilder};

use crate::{in_task_order, style_run_inputs, write_atomic, write_stored};

pub(crate) struct Options<'a> {
    pub path: &'a Path,
    pub fixes: KeywordFixes,
    pub organize_usings: bool,
    pub strip_appbuilder: bool,
    pub check: bool,
    pub allow_unparsed: bool,
    pub stdout: bool,
    pub style: Option<&'a str>,
    pub jobs: usize,
}

/// One file's result, reported by the calling thread.
struct Fixed<'a> {
    file: &'a Path,
    messages: Vec<String>,
    stdout: Option<std::io::Result<Vec<u8>>>,
    would_change: bool,
    io_error: bool,
    /// A parse error kept the file from being checked.
    unparsed: bool,
    /// A tripped guard or a contained panic: a defect of oxabl.
    defect: bool,
}

/// `oxabl fix`: resolve the configuration once, then fix each file.
///
/// `--check` writes nothing. It exits 3 when a file could not be checked (a
/// defect, or a parse error without `--allow-unparsed`), else 1 when any file
/// would change. A refusal is neutral in the other modes. Only a changed file is
/// written. An I/O failure counts in every mode.
pub(crate) fn run(options: &Options<'_>) -> ExitCode {
    let (config, files) =
        match style_run_inputs(options.path, options.style, options.stdout, "fixed") {
            Ok(inputs) => inputs,
            Err(code) => return code,
        };
    let pipeline = FormatPipeline::new(config.style.clone());
    let keywords = options.fixes.case || options.fixes.abbreviations;
    if keywords && !options.fixes.configured(pipeline.style()) {
        eprintln!(
            "error: keyword_case is Preserve in the resolved style, so --keyword-case has \
             nothing to apply; set keyword_case in [workspace.style] or pass --style"
        );
        return ExitCode::from(2);
    }

    let (mut would_change, mut io_error) = (false, false);
    let (mut unparsed, mut defect) = (false, false);
    let fs = crate::source_note::file_system(&config, options.path);
    let classes = WalkedCatalog::new(&fs)
        .with_excludes(config.config_root.clone(), config.source_excludes.clone());
    let inputs = Inputs {
        pipeline: &pipeline,
        config: &config,
        classes: &classes,
        fs: &fs,
    };
    in_task_order(
        options.jobs.min(files.len()),
        &files,
        (),
        || (),
        |(), file| fix_one(&inputs, file, options),
        |fixed| {
            for line in &fixed.messages {
                eprintln!("{line}");
            }
            would_change |= fixed.would_change;
            io_error |= fixed.io_error;
            unparsed |= fixed.unparsed;
            defect |= fixed.defect;
            let written = fixed.stdout.map(|bytes| {
                bytes.and_then(|bytes| std::io::Write::write_all(&mut std::io::stdout(), &bytes))
            });
            if let Some(Err(e)) = written {
                eprintln!("error: cannot write {}: {e}", fixed.file.display());
                io_error = true;
            }
        },
    );
    if options.check && (defect || (unparsed && !options.allow_unparsed)) {
        return ExitCode::from(3);
    }
    let failed = io_error || (options.check && would_change);
    ExitCode::from(u8::from(failed))
}

/// What every file's fix reads.
struct Inputs<'a> {
    pipeline: &'a FormatPipeline,
    config: &'a PipelineConfig,
    classes: &'a WalkedCatalog<'a>,
    fs: &'a oxabl_workspace::EncodedFileSystem,
}

/// Why a file was left as it is.
struct Stop {
    message: String,
    /// A tripped guard or a contained panic.
    defect: bool,
}

/// What the fixes made of one file's text.
struct Transformed {
    /// The new text, or `None` when nothing changes.
    text: Option<String>,
    /// The reasons that a `USING` stays, and the classes that were not added.
    notes: Vec<String>,
}

/// The text of `file` after each fix that `options` asks for. A step that
/// refuses leaves the whole file as it is.
fn transform(
    inputs: &Inputs<'_>,
    file: &Path,
    text: &str,
    options: &Options<'_>,
) -> Result<Transformed, Stop> {
    let mut current = text.to_string();
    let mut notes = Vec::new();
    if options.strip_appbuilder
        && let Some(next) = appbuilder::strip_text(&current).map_err(refused)?
    {
        current = next;
    }
    if options.fixes.case || options.fixes.abbreviations {
        let fixed = inputs.pipeline.keyword_fix(&current, options.fixes);
        if let Some(next) = fixed.map_err(|f| Stop {
            message: f.to_string(),
            defect: f.is_defect(),
        })? {
            current = next;
        }
    }
    if options.organize_usings {
        let unit = RawUnit::try_parse(current.as_str()).map_err(|p| Stop {
            message: format!("the file could not be read: {p}"),
            defect: true,
        })?;
        let organized = organize_usings(&OrganizeRequest {
            unit: &unit,
            path: Some(file),
            config: inputs.config,
            fs: inputs.fs,
            preprocess: true,
            catalog: Some(inputs.classes),
        })
        .map_err(refused)?;
        notes = organized.messages();
        if !organized.edits.is_empty() {
            current = apply_range_edits(&current, &organized.edits);
        }
    }
    Ok(Transformed {
        text: (current != text).then_some(current),
        notes,
    })
}

fn refused(refusal: oxabl_pipeline::Refused) -> Stop {
    Stop {
        message: refusal.message,
        defect: refusal.defect,
    }
}

/// `text` with `edits` applied. They do not overlap, and the pipeline checked
/// them against the text.
fn apply_range_edits(text: &str, edits: &[oxabl_pipeline::RangeEdit]) -> String {
    let mut sorted: Vec<_> = edits.iter().collect();
    sorted.sort_by_key(|e| (e.start, e.end));
    let mut out = String::with_capacity(text.len());
    let mut at = 0;
    for edit in sorted {
        out.push_str(&text[at..edit.start]);
        out.push_str(&edit.new_text);
        at = edit.end;
    }
    out.push_str(&text[at..]);
    out
}

/// Read, fix and (in write mode) rewrite one file.
fn fix_one<'a>(inputs: &Inputs<'_>, file: &'a Path, options: &Options<'_>) -> Fixed<'a> {
    let mut result = Fixed {
        file,
        messages: Vec::new(),
        stdout: None,
        would_change: false,
        io_error: false,
        unparsed: false,
        defect: false,
    };
    let stored = match inputs.fs.read_file(file) {
        Ok(stored) => stored,
        Err(e) if oxabl_workspace::is_encrypted(&e) => {
            result.messages.push(format!("{}: {e}", file.display()));
            if options.stdout {
                result.stdout = Some(std::fs::read(file));
            }
            return result;
        }
        Err(e) => {
            result
                .messages
                .push(format!("error: cannot read {}: {e}", file.display()));
            result.io_error = true;
            return result;
        }
    };
    let encoded = |text: &str| {
        let mut bytes = Vec::new();
        write_stored(&stored, text, &mut bytes).map(|()| bytes)
    };
    match transform(inputs, file, &stored.text, options) {
        Ok(Transformed { text, notes }) => {
            result
                .messages
                .extend(notes.iter().map(|n| format!("{}: {n}", file.display())));
            match text {
                Some(_) if options.check => {
                    result
                        .messages
                        .push(format!("{}: would fix", file.display()));
                    result.would_change = true;
                }
                Some(fixed) if options.stdout => result.stdout = Some(encoded(&fixed)),
                Some(fixed) => {
                    if let Err(e) = stored
                        .encode(&fixed)
                        .and_then(|bytes| write_atomic(file, &bytes))
                    {
                        result
                            .messages
                            .push(format!("error: cannot write {}: {e}", file.display()));
                        result.io_error = true;
                    }
                }
                None if options.stdout => result.stdout = Some(encoded(&stored.text)),
                None => {}
            }
        }
        Err(stop) => {
            result.defect = stop.defect;
            result.unparsed = !stop.defect;
            result
                .messages
                .push(format!("{}: {}", file.display(), stop.message));
            if options.stdout {
                result.stdout = Some(encoded(&stored.text));
            }
        }
    }
    result
}
