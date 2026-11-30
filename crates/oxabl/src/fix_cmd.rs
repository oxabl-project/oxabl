//! `oxabl fix`: apply the keyword fixes of the source actions to files.
//!
//! The edits are the language server's: `oxabl_pipeline::FormatPipeline::keyword_fix`.
//! This module reads files, writes them back in their own encoding, and reports.
//! A file that the fixes refuse (it does not parse, or the guard trips) is left
//! as it is and does not move the exit code, as for `oxabl format`.

use std::path::Path;
use std::process::ExitCode;

use oxabl_pipeline::{FormatPipeline, KeywordFixes};
use oxabl_workspace::SourceDecoding;

use crate::{in_task_order, style_run_inputs, write_stored};

pub(crate) struct Options<'a> {
    pub path: &'a Path,
    pub fixes: KeywordFixes,
    pub check: bool,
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
}

/// `oxabl fix`: resolve the configuration once, then fix each file.
///
/// `--check` exits 1 when any file would change and writes nothing. A refusal is
/// neutral. Only a changed file is written. An I/O failure counts in every mode.
pub(crate) fn run(options: &Options<'_>) -> ExitCode {
    let (config, files) =
        match style_run_inputs(options.path, options.style, options.stdout, "fixed") {
            Ok(inputs) => inputs,
            Err(code) => return code,
        };
    let pipeline = FormatPipeline::new(config.style.clone());
    if !options.fixes.configured(pipeline.style()) {
        eprintln!(
            "error: keyword_case is Preserve in the resolved style, so --keyword-case has \
             nothing to apply; set keyword_case in [workspace.style] or pass --style"
        );
        return ExitCode::from(2);
    }

    let (mut would_change, mut io_error) = (false, false);
    in_task_order(
        options.jobs.min(files.len()),
        &files,
        (),
        || (),
        |(), file| fix_one(&pipeline, config.decoding, file, options),
        |fixed| {
            for line in &fixed.messages {
                eprintln!("{line}");
            }
            would_change |= fixed.would_change;
            io_error |= fixed.io_error;
            let written = fixed.stdout.map(|bytes| {
                bytes.and_then(|bytes| std::io::Write::write_all(&mut std::io::stdout(), &bytes))
            });
            if let Some(Err(e)) = written {
                eprintln!("error: cannot write {}: {e}", fixed.file.display());
                io_error = true;
            }
        },
    );
    let failed = io_error || (options.check && would_change);
    ExitCode::from(u8::from(failed))
}

/// Read, fix and (in write mode) rewrite one file.
fn fix_one<'a>(
    pipeline: &FormatPipeline,
    decoding: SourceDecoding,
    file: &'a Path,
    options: &Options<'_>,
) -> Fixed<'a> {
    let mut result = Fixed {
        file,
        messages: Vec::new(),
        stdout: None,
        would_change: false,
        io_error: false,
    };
    let stored = match decoding.read_file(file) {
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
    match pipeline.keyword_fix(&stored.text, options.fixes) {
        Ok(Some(_)) if options.check => {
            result
                .messages
                .push(format!("{}: would fix", file.display()));
            result.would_change = true;
        }
        Ok(Some(fixed)) if options.stdout => result.stdout = Some(encoded(&fixed)),
        Ok(Some(fixed)) => {
            if let Err(e) = stored
                .encode(&fixed)
                .and_then(|bytes| std::fs::write(file, bytes))
            {
                result
                    .messages
                    .push(format!("error: cannot write {}: {e}", file.display()));
                result.io_error = true;
            }
        }
        refused_or_unchanged => {
            if let Err(failure) = refused_or_unchanged {
                result
                    .messages
                    .push(format!("{}: {failure}", file.display()));
            }
            if options.stdout {
                result.stdout = Some(encoded(&stored.text));
            }
        }
    }
    result
}
