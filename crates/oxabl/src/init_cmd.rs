//! `oxabl init`: CLI wiring for project detection, reporting, and safe writes.

use std::ffi::OsString;
use std::fs::{self, OpenOptions};
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_workspace::init::host::RealHost;
use oxabl_workspace::init::render::comment_text;
use oxabl_workspace::init::runtime::{InstallRoot, Platform, RuntimeEnvironment, default_roots};
use oxabl_workspace::init::{
    Line, LineKind, REPORT_LINES_MAX, Request, SourceChoice, plan, render, verify,
};

const EXIT_ERROR: u8 = 2;

/// Parsed CLI options for `oxabl init`.
pub struct Options<'a> {
    pub dir: &'a Path,
    pub force: bool,
    pub dry_run: bool,
    pub stdout: bool,
    pub from: Option<&'a Path>,
    pub profile: Option<&'a str>,
    pub no_import: bool,
    pub no_runtime_scan: bool,
}

enum WriteOutcome {
    Created,
    Replaced,
}

/// Entry point for `oxabl init`.
pub fn run(options: &Options<'_>) -> ExitCode {
    if !options.dir.is_dir() {
        return fail(&format!("{} is not a directory", options.dir.display()));
    }
    let target = target_path(options.dir);
    let existed = match check_existing(&target, options) {
        Ok(existed) => existed,
        Err(message) => return fail(&message),
    };

    let source = if options.no_import {
        SourceChoice::ScanOnly
    } else if let Some(path) = options.from {
        SourceChoice::File(path)
    } else {
        SourceChoice::Detect
    };

    let runtime_env = if options.no_runtime_scan {
        None
    } else {
        Some(collect_runtime_environment())
    };
    let request = Request {
        dir: options.dir,
        source,
        profile: options.profile,
        runtime: runtime_env.as_ref(),
    };

    let built = match plan(&RealHost, &request) {
        Ok(built) => built,
        Err(error) => return fail(&error.to_string()),
    };
    let text = render(&built);
    if let Err(reason) = verify(&text, &built) {
        return fail(&format!(
            "internal error: the generated oxabl.toml failed its check ({reason}); \
             nothing was written. Please report it."
        ));
    }

    finish_output(options, &target, existed, &built.report, &text)
}

fn finish_output(
    options: &Options<'_>,
    target: &Path,
    existed: bool,
    report: &[Line],
    text: &str,
) -> ExitCode {
    print_report(report);
    if options.stdout {
        if existed {
            write_stderr_line(&format!(
                "note: {} exists and was not changed",
                target.display()
            ));
        }
        return write_stdout_bytes(text.as_bytes());
    }
    if options.dry_run {
        let verb = if existed {
            "would replace"
        } else {
            "would create"
        };
        return write_stdout_line(&format!("{verb} {}", target.display()));
    }
    match commit_file(target, text.as_bytes(), existed, options.force) {
        Ok(WriteOutcome::Created) => write_stdout_line(&format!("created {}", target.display())),
        Ok(WriteOutcome::Replaced) => write_stdout_line(&format!("replaced {}", target.display())),
        Err(message) => fail(&message),
    }
}

fn target_path(dir: &Path) -> PathBuf {
    if dir == Path::new(".") {
        PathBuf::from("oxabl.toml")
    } else {
        dir.join("oxabl.toml")
    }
}

fn check_existing(target: &Path, options: &Options<'_>) -> Result<bool, String> {
    let meta = match fs::symlink_metadata(target) {
        Ok(meta) => meta,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(false),
        Err(error) => return Err(format!("cannot inspect {}: {error}", target.display())),
    };
    if options.stdout {
        return Ok(true);
    }
    if meta.is_dir() {
        return Err(format!("{} is a directory", target.display()));
    }
    if !options.force {
        return Err(format!(
            "{} exists; pass --force to replace it, or --stdout to print the new file",
            target.display()
        ));
    }
    match fs::metadata(target) {
        Ok(resolved) if resolved.is_file() => Ok(true),
        Ok(resolved) if resolved.is_dir() => Err(format!("{} is a directory", target.display())),
        Ok(_) => Err(format!("{} is not a regular file", target.display())),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Err(format!(
            "{} is a symbolic link to a file that does not exist",
            target.display()
        )),
        Err(error) => Err(format!("cannot inspect {}: {error}", target.display())),
    }
}

fn commit_file(
    target: &Path,
    bytes: &[u8],
    existed: bool,
    force: bool,
) -> Result<WriteOutcome, String> {
    if existed {
        crate::write_atomic(target, bytes)
            .map_err(|error| format!("cannot write {}: {error}", target.display()))?;
        return Ok(WriteOutcome::Replaced);
    }
    create_new(target, bytes, force)
}

fn create_new(target: &Path, bytes: &[u8], force: bool) -> Result<WriteOutcome, String> {
    let tmp = temp_path(target);
    write_temp_file(&tmp, bytes)?;
    match fs::hard_link(&tmp, target) {
        Ok(()) => {
            remove_temp_file(&tmp);
            Ok(WriteOutcome::Created)
        }
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {
            remove_temp_file(&tmp);
            if force {
                crate::write_atomic(target, bytes)
                    .map_err(|err| format!("cannot write {}: {err}", target.display()))?;
                Ok(WriteOutcome::Replaced)
            } else {
                Err(format!(
                    "{} exists; pass --force to replace it, or --stdout to print the new file",
                    target.display()
                ))
            }
        }
        Err(error)
            if matches!(
                error.kind(),
                io::ErrorKind::Unsupported | io::ErrorKind::PermissionDenied
            ) =>
        {
            remove_temp_file(&tmp);
            create_new_direct(target, bytes, force)
                .map_err(|direct_err| format!("{direct_err} (after hard link failed: {error})"))
        }
        Err(error) => {
            remove_temp_file(&tmp);
            Err(format!("cannot link {}: {error}", target.display()))
        }
    }
}

fn temp_path(target: &Path) -> PathBuf {
    target.with_file_name(format!(".oxabl.toml.oxabl-{}.tmp", std::process::id()))
}

fn write_temp_file(tmp: &Path, bytes: &[u8]) -> Result<(), String> {
    let mut file = match OpenOptions::new().write(true).create_new(true).open(tmp) {
        Ok(file) => file,
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {
            return Err(format!(
                "a temporary file {} is in the way; remove it",
                tmp.display()
            ));
        }
        Err(error) => return Err(format!("cannot write {}: {error}", tmp.display())),
    };
    if let Err(error) = file.write_all(bytes).and_then(|()| file.sync_all()) {
        // Close the handle before removing so Windows does not fail with sharing violation.
        drop(file);
        remove_temp_file(tmp);
        return Err(format!("cannot write {}: {error}", tmp.display()));
    }
    Ok(())
}

fn create_new_direct(target: &Path, bytes: &[u8], force: bool) -> Result<WriteOutcome, String> {
    let mut file = match OpenOptions::new().write(true).create_new(true).open(target) {
        Ok(file) => file,
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {
            if force {
                crate::write_atomic(target, bytes)
                    .map_err(|err| format!("cannot write {}: {err}", target.display()))?;
                return Ok(WriteOutcome::Replaced);
            }
            return Err(format!(
                "{} exists; pass --force to replace it, or --stdout to print the new file",
                target.display()
            ));
        }
        Err(error) => return Err(format!("cannot write {}: {error}", target.display())),
    };
    if let Err(error) = file.write_all(bytes).and_then(|()| file.sync_all()) {
        // Close the handle before removing so Windows does not fail with sharing violation.
        drop(file);
        if let Err(cleanup_err) = fs::remove_file(target) {
            write_stderr_line(&format!(
                "warning: could not remove partial {}: {cleanup_err}",
                target.display()
            ));
        }
        return Err(format!("cannot write {}: {error}", target.display()));
    }
    Ok(WriteOutcome::Created)
}

fn remove_temp_file(tmp: &Path) {
    if let Err(error) = fs::remove_file(tmp)
        && error.kind() != io::ErrorKind::NotFound
    {
        write_stderr_line(&format!(
            "warning: could not remove temporary file {}: {error}",
            tmp.display()
        ));
    }
}

fn collect_runtime_environment() -> RuntimeEnvironment {
    let platform = if cfg!(windows) {
        Platform::Windows
    } else {
        Platform::Unix
    };
    let dlc = std::env::var_os("DLC")
        .filter(|value| !value.is_empty())
        .map(PathBuf::from);
    let path = std::env::var_os("PATH")
        .map(|raw| std::env::split_paths(&raw).collect())
        .unwrap_or_default();
    let roots = if test_build() {
        std::env::var_os("OXABL_TEST_INIT_ROOTS")
            .map(|raw| {
                std::env::split_paths(&raw)
                    .filter(|p| !p.as_os_str().is_empty())
                    .map(InstallRoot::Exact)
                    .collect()
            })
            .unwrap_or_default()
    } else {
        default_roots(platform, &read_env_var)
    };
    RuntimeEnvironment {
        platform,
        dlc,
        path,
        roots,
    }
}

fn read_env_var(name: &str) -> Option<OsString> {
    std::env::var_os(name)
}

/// Whether this binary was built with the `oxabl_common/test-panics` test
/// hooks (same check as `schema_cache.rs`).
fn test_build() -> bool {
    oxabl_common::schema_files_parsed().is_some()
}

fn print_report(report: &[Line]) {
    let mut err = io::stderr().lock();
    let shown = report.len().min(REPORT_LINES_MAX);
    for line in &report[..shown] {
        let prefix = line.kind.prefix();
        let text = sanitize_report_text(line.kind, &line.text);
        if writeln!(err, "{prefix}: {text}").is_err() {
            return;
        }
    }
    if report.len() > REPORT_LINES_MAX {
        let omitted = report.len() - REPORT_LINES_MAX;
        // A closed stderr has no other channel to report to.
        if writeln!(err, "note: {omitted} more lines not shown").is_err() {}
    }
}

fn sanitize_report_text(kind: LineKind, text: &str) -> String {
    if matches!(kind, LineKind::Note | LineKind::Source) {
        let mut out = String::with_capacity(text.len());
        for ch in text.chars() {
            out.push(if ch.is_control() { '?' } else { ch });
        }
        return out;
    }
    if text.len() > 200 {
        format!("{}...", comment_text(text))
    } else {
        comment_text(text)
    }
}

fn write_stdout_bytes(bytes: &[u8]) -> ExitCode {
    let mut out = io::stdout().lock();
    if let Err(error) = out.write_all(bytes).and_then(|()| out.flush()) {
        return fail(&format!("cannot write stdout: {error}"));
    }
    ExitCode::SUCCESS
}

fn write_stdout_line(line: &str) -> ExitCode {
    let mut out = io::stdout().lock();
    if let Err(error) = writeln!(out, "{line}").and_then(|()| out.flush()) {
        return fail(&format!("cannot write stdout: {error}"));
    }
    ExitCode::SUCCESS
}

fn write_stderr_line(line: &str) {
    let mut err = io::stderr().lock();
    // A closed stderr has no other channel to report to.
    if writeln!(err, "{line}").is_err() {}
}

fn fail(message: &str) -> ExitCode {
    let clean: String = message
        .chars()
        .map(|ch| if ch.is_control() { '?' } else { ch })
        .collect();
    write_stderr_line(&format!("error: {clean}"));
    ExitCode::from(EXIT_ERROR)
}
