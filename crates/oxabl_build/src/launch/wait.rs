//! Windows: start the session as a child of this process, in a job, and wait.
//!
//! Unix replaces the `oxabl` process with the session. Windows has no such
//! call, so `oxabl run` stays and waits for the process, not for its standard
//! handles: `prowin.exe` has a window of its own. The job ends the session
//! when `oxabl run` is killed, as the replaced process would have ended with
//! its parent's session.

use std::process::Command;

use super::Launch;
use crate::error::BuildError;

/// Starts `launch` in a job that ends with this process, waits for it and
/// gives its exit code.
pub fn run_in_job(launch: &Launch) -> Result<i32, BuildError> {
    let Some((program, args)) = launch.command.split_first() else {
        return Err(BuildError::Usage(
            "the session command is empty".to_string(),
        ));
    };
    let infrastructure =
        |what: &str, error: std::io::Error| BuildError::Infrastructure(format!("{what}: {error}"));
    let mut child = Command::new(program)
        .args(args)
        .envs(&launch.env)
        .current_dir(&launch.cwd)
        .spawn()
        .map_err(|error| infrastructure(&format!("cannot start `{program}`"), error))?;
    let job = oxabl_sys::job::JobObject::new_kill_on_close()
        .and_then(|job| job.assign_process(&child).map(|()| job));
    let job = match job {
        Ok(job) => job,
        Err(error) => {
            // Nothing would end a session that is in no job.
            let _ = child.kill();
            let _ = child.wait();
            return Err(infrastructure(
                &format!("cannot put `{program}` in a job that ends with oxabl"),
                error,
            ));
        }
    };
    let status = child
        .wait()
        .map_err(|error| infrastructure(&format!("cannot wait for `{program}`"), error))?;
    drop(job);
    Ok(status.code().unwrap_or(1))
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;
    use std::path::PathBuf;

    use oxabl_workspace::RunMode;

    use super::*;

    fn launch(command: &[&str]) -> Launch {
        Launch {
            command: command.iter().map(|word| word.to_string()).collect(),
            env: BTreeMap::from([("OXABL_RUN_TEST".to_string(), "seen".to_string())]),
            cwd: std::env::temp_dir(),
            mode: RunMode::Batch,
            program: None,
            tool: None,
            propath: Vec::new(),
            program_at: Vec::new(),
            parameter_files: Vec::<PathBuf>::new(),
            warnings: Vec::new(),
        }
    }

    #[test]
    fn the_exit_code_of_the_session_is_the_code_of_the_run() {
        let code = run_in_job(&launch(&["cmd.exe", "/c", "exit 3"])).unwrap();
        assert_eq!(code, 3);
    }

    #[test]
    fn the_session_gets_the_variables_of_the_launch() {
        let code = run_in_job(&launch(&[
            "cmd.exe",
            "/c",
            "if \"%OXABL_RUN_TEST%\"==\"seen\" (exit 0) else (exit 9)",
        ]))
        .unwrap();
        assert_eq!(code, 0);
    }

    #[test]
    fn a_program_that_is_not_there_is_an_infrastructure_error() {
        let error = run_in_job(&launch(&["oxabl-no-such-program.exe"])).unwrap_err();
        assert!(matches!(error, BuildError::Infrastructure(_)), "{error}");
    }
}
