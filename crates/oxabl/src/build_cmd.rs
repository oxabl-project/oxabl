//! `oxabl build`: the command line over [`oxabl_build`].

use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_build::cache::{Environment, Mode};
use oxabl_build::config::{
    BuildWorkspace, Overlay, OverlayOrigin, Overrides, effective, proven_class_keys,
    proven_schema_keys, render_config, render_config_json, verification,
};
use oxabl_build::error::BuildError;
use oxabl_build::plan::{PlanRequest, Probe, plan, render, render_json};
use oxabl_build::run::Listing;
use oxabl_build::verify::policy::Policy;
use oxabl_workspace::dlc_sources_from_environment;

use crate::{build_probe, build_run, build_view, check_delta, project, schema_drift};

/// How many reads the watch of standard input makes before it gives up. A
/// parent that holds the pipe writes nothing, so a stream that sends data is
/// not one.
const STDIN_WATCH_READS: usize = 1 << 16;

/// Whether `reader` ends (or fails) before `STDIN_WATCH_READS` reads.
fn ends_within_bound(mut reader: impl std::io::Read) -> bool {
    let mut buffer = [0_u8; 64];
    for _ in 0..STDIN_WATCH_READS {
        match reader.read(&mut buffer) {
            Ok(0) => return true,
            Ok(_) => {}
            Err(error) if error.kind() == std::io::ErrorKind::Interrupted => {}
            Err(_) => return true,
        }
    }
    false
}

/// Send this process a `SIGINT` when standard input reaches its end, as `Ctrl-C`
/// does (on Windows it makes the same stop through the cancel flag). The parent
/// that asked for this (`oxabl mcp`) holds the other end of a pipe for as long
/// as it runs, so a parent that ends in any way closes it, on every Unix. The flag is not inherited: the workers get a stdin of their own.
fn stop_on_stdin_eof() {
    let watch = std::thread::Builder::new()
        .name("stdin-watch".to_string())
        .spawn(|| {
            if !ends_within_bound(std::io::stdin().lock()) {
                return;
            }
            interrupt_self();
        });
    if let Err(error) = watch {
        eprintln!("warning: cannot watch standard input: {error}");
    }
}

/// Stops this process as a `SIGINT` does.
#[cfg(unix)]
fn interrupt_self() {
    let me = rustix::process::getpid();
    if let Err(error) = rustix::process::kill_process(me, rustix::process::Signal::INT) {
        eprintln!("warning: cannot stop on the end of standard input: {error}");
    }
}

#[cfg(windows)]
use build_probe::interrupt_self;

fn fail(error: &BuildError) -> ExitCode {
    if !matches!(error, BuildError::Cancelled) {
        eprintln!("error: {error}");
    }
    ExitCode::from(error.exit_code())
}

/// Absolute paths for `--files`, which the user typed relative to the current
/// directory.
fn named(files: &[PathBuf]) -> Result<Vec<PathBuf>, BuildError> {
    files
        .iter()
        .map(|file| {
            std::path::absolute(file)
                .map_err(|e| BuildError::Usage(format!("cannot resolve {}: {e}", file.display())))
        })
        .collect()
}

/// The value of an environment variable that is set and not empty.
fn non_empty_variable(name: &str) -> Option<String> {
    std::env::var_os(name)
        .filter(|value| !value.is_empty())
        .map(|value| value.to_string_lossy().into_owned())
}

/// The overlay that `--config-overlay` or, failing that, `OXABL_BUILD_OVERLAY`
/// names.
pub(crate) fn overlay_file(flag: Option<&Path>) -> Option<Overlay> {
    match (flag, non_empty_variable("OXABL_BUILD_OVERLAY")) {
        (Some(path), _) => Some(Overlay {
            path: path.to_path_buf(),
            origin: OverlayOrigin::Flag,
        }),
        (None, Some(path)) => Some(Overlay {
            path: PathBuf::from(path),
            origin: OverlayOrigin::Environment,
        }),
        (None, None) => None,
    }
}

/// What the command line asked `oxabl build` to do.
pub struct Options<'a> {
    pub plan: bool,
    pub probe: bool,
    pub all: bool,
    pub quiet: bool,
    pub files: &'a [PathBuf],
    pub since: Option<String>,
    pub json: bool,
    pub root: Option<&'a Path>,
    pub config_overlay: Option<&'a Path>,
    pub print_config: bool,
    pub workers: Option<usize>,
    pub events: bool,
    pub report: Option<&'a Path>,
    pub fail_fast: bool,
    pub no_cache: bool,
    pub no_remote_cache: bool,
    pub wait_lock: Option<u64>,
    pub yield_to_newer: bool,
    /// The view to compile, or `syntax` for check syntax.
    pub view: Option<&'a str>,
    pub stdin: bool,
    /// Stop as a `SIGINT` does when standard input ends (hidden flag).
    pub stop_on_stdin_eof: bool,
    /// Compare the databases of a worker with the configured `.df` files.
    pub schema_drift: bool,
    /// With `schema_drift`, compare the physical attributes too.
    pub physical: bool,
    /// Load this delta `.df` into a scratch database and compile what it can
    /// affect.
    pub check_delta: Option<&'a Path>,
    /// The database of `--check-delta`'s file.
    pub database: Option<&'a str>,
    pub file: Option<&'a Path>,
}

pub fn run(options: Options<'_>) -> ExitCode {
    let Options {
        plan: plan_only,
        probe,
        all,
        quiet,
        files,
        since,
        json,
        root,
        config_overlay,
        print_config,
        workers,
        events,
        report,
        fail_fast,
        no_cache,
        no_remote_cache,
        wait_lock,
        yield_to_newer,
        view,
        stdin,
        stop_on_stdin_eof: stop_on_stdin_eof_requested,
        schema_drift,
        physical,
        check_delta,
        database,
        file,
    } = options;
    if probe && !plan_only && !files.is_empty() {
        return fail(&BuildError::Usage(
            "--files takes effect with --plan or in a build, not with --probe alone".to_string(),
        ));
    }
    if all && json && !plan_only && !probe && view.is_none() && !print_config {
        return fail(&BuildError::Usage(
            "--all lists units in the text of a build; the JSON report of a build holds every unit it touched"
                .to_string(),
        ));
    }
    if stop_on_stdin_eof_requested {
        stop_on_stdin_eof();
    }
    // `check` and `format` read no overlay, so their configuration has none.
    let for_check = print_config && file.is_some();
    if for_check && config_overlay.is_some() {
        return fail(&BuildError::Usage(
            "`check` and `format` read no overlay: give --print-config a path or \
             --config-overlay, not both"
                .to_string(),
        ));
    }
    let overlay = (!for_check).then(|| overlay_file(config_overlay)).flatten();
    // With no `oxabl.toml` above the file of a view, the current directory
    // names the workspace, and the view says that the file is outside it.
    let near = file.filter(|_| root.is_none()).and_then(project::root_of);
    if let Some(path) = file.filter(|_| for_check && root.is_none() && near.is_none()) {
        return fail(&BuildError::Usage(format!(
            "no oxabl.toml was found at or above `{}`, so `check` and `format` use the defaults",
            project::search_start(path).display()
        )));
    }
    let root = root.or(near.as_deref());
    let dlc_sources = dlc_sources_from_environment();
    let workspace = match BuildWorkspace::open_with(root, overlay.as_ref(), dlc_sources.as_deref())
    {
        Ok(workspace) => workspace,
        Err(error) => return fail(&error),
    };
    if print_config {
        let overrides = Overrides {
            workers: workers.map(|n| n as u32),
            no_cache,
            no_remote_cache,
            dlc_sources: dlc_sources
                .as_ref()
                .map(|path| path.to_string_lossy().into_owned()),
            cache_dir: non_empty_variable("OXABL_BUILD_CACHE_DIR"),
        };
        let mut entries = effective(&workspace.config, &workspace.layers, &overrides);
        entries.push(proven_class_keys());
        entries.push(proven_schema_keys());
        let environment = Environment::from_process();
        let policy = Mode::resolve(environment.cache_mode.as_deref(), environment.ci.as_deref())
            .and_then(|mode| Policy::resolve(mode, &workspace.config.build.verify));
        match policy {
            Ok(policy) => entries.push(verification(&policy, &environment)),
            Err(error) => return fail(&error),
        }
        let render = if json {
            render_config_json
        } else {
            render_config
        };
        print!(
            "{}",
            render(&workspace.settings.root, &workspace.layers, &entries)
        );
        return ExitCode::SUCCESS;
    }
    if let (Some(view), Some(file)) = (view, file) {
        let Some(kind) = oxabl_build::view::ViewKind::parse(view) else {
            return fail(&BuildError::Usage(format!("unknown view `{view}`")));
        };
        return build_view::run(
            &workspace,
            build_view::Options {
                kind,
                file,
                stdin,
                json,
            },
        );
    }
    if let Some(delta) = check_delta {
        let options = check_delta::Options {
            delta,
            database,
            json,
        };
        return check_delta::run(&workspace, &options);
    }
    if schema_drift {
        return schema_drift::run(&workspace, schema_drift::Options { json, physical });
    }
    if probe && !plan_only {
        return build_probe::run(&workspace, json, workers);
    }
    if !plan_only {
        let named = match named(files) {
            Ok(named) => named,
            Err(error) => return fail(&error),
        };
        return build_run::run(
            &workspace,
            build_run::Options {
                listing: match (quiet, all) {
                    (true, _) => Listing::Problems,
                    (false, true) => Listing::All,
                    (false, false) => Listing::Touched,
                },
                workers,
                json,
                events,
                report,
                fail_fast,
                no_cache,
                no_remote_cache,
                wait_lock,
                yield_to_newer,
                named,
            },
        );
    }
    let probe = probe.then(|| {
        let probe = Probe {
            workers,
            ..Probe::default()
        };
        build_probe::install_signal_handler(&probe.cancel);
        probe
    });
    let request = match named(files) {
        Ok(named) => PlanRequest {
            named,
            since,
            probe,
        },
        Err(error) => return fail(&error),
    };
    match plan(&workspace, &request) {
        Ok(report) => {
            for note in &report.notes {
                eprintln!("warning: {note}");
            }
            let render = if json { render_json } else { render };
            print!("{}", render(&report.plan, report.committed, all));
            ExitCode::SUCCESS
        }
        Err(error) => fail(&error),
    }
}
