//! `oxabl build`: the command line over [`oxabl_build`].

use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_build::cache::{Environment, Mode};
use oxabl_build::config::{
    BuildWorkspace, Overlay, OverlayOrigin, Overrides, effective, render_config,
    render_config_json, verification,
};
use oxabl_build::error::BuildError;
use oxabl_build::plan::{PlanRequest, Probe, plan, render, render_json};
use oxabl_build::verify::policy::Policy;

use crate::{build_probe, build_run, build_view};

/// The environment variable by which `oxabl mcp` asks its `oxabl build` child to
/// stop with it. Its value is the pid of the server.
pub(crate) const STOP_WITH_PARENT: &str = "OXABL_BUILD_STOP_WITH_PARENT";

/// When the environment names a server to stop with, get a `SIGINT` when it ends,
/// as a cancel does, and stop at once when it has ended already. A safe call of
/// the kernel in this process, so the server needs no code between `fork` and
/// `exec`. Linux only: elsewhere the server waits for its build instead.
#[cfg(target_os = "linux")]
fn stop_with_parent() -> Result<(), String> {
    let Some(server) = std::env::var(STOP_WITH_PARENT)
        .ok()
        .and_then(|pid| pid.parse::<i32>().ok())
    else {
        return Ok(());
    };
    rustix::process::set_parent_process_death_signal(Some(rustix::process::Signal::INT))
        .map_err(|error| format!("cannot ask for a signal when the server ends: {error}"))?;
    // The server may have ended before the signal was set; its pid is then no longer our parent.
    let parent = rustix::process::getppid().map(rustix::process::Pid::as_raw_nonzero);
    match parent {
        Some(parent) if parent.get() == server => Ok(()),
        _ => Err("the oxabl mcp server that asked for this build has ended".to_string()),
    }
}

#[cfg(not(target_os = "linux"))]
fn stop_with_parent() -> Result<(), String> {
    Ok(())
}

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
fn overlay_file(flag: Option<&Path>) -> Option<Overlay> {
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
    pub file: Option<&'a Path>,
}

pub fn run(options: Options<'_>) -> ExitCode {
    let Options {
        plan: plan_only,
        probe,
        all,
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
        file,
    } = options;
    if probe && !plan_only && !files.is_empty() {
        return fail(&BuildError::Usage(
            "--files takes effect with --plan or in a build, not with --probe alone".to_string(),
        ));
    }
    if let Err(reason) = stop_with_parent() {
        eprintln!("error: {reason}");
        return ExitCode::from(130);
    }
    let overlay = overlay_file(config_overlay);
    let workspace = match BuildWorkspace::open_with(root, overlay.as_ref()) {
        Ok(workspace) => workspace,
        Err(error) => return fail(&error),
    };
    if print_config {
        let overrides = Overrides {
            workers: workers.map(|n| n as u32),
            no_cache,
            no_remote_cache,
            dlc_sources: non_empty_variable("OXABL_DLC_SOURCES"),
            cache_dir: non_empty_variable("OXABL_BUILD_CACHE_DIR"),
        };
        let mut entries = effective(&workspace.config, &workspace.layers, &overrides);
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
