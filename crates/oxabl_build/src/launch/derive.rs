//! The session command that comes from the worker command.

use oxabl_workspace::RunMode;

use super::Platform;
use crate::worker::command::expand_values;

const PROGRAM: &str = "{program}";

/// What a session adds to the worker command.
pub struct Session<'a> {
    /// The workspace root as the session sees it.
    pub root: &'a str,
    pub mode: RunMode,
    pub platform: Platform,
    /// The procedure to start, as the runtime finds it.
    pub program: Option<&'a str>,
    pub parameters: &'a [String],
}

/// The worker command with the worker program taken out: `-p {program}`, or a
/// bare `{program}`. A `{program}` inside a longer argument cannot be taken
/// out, so it is an error.
fn without_program(command: &[String]) -> Result<Vec<String>, String> {
    let at = command.iter().position(|arg| arg == PROGRAM);
    let after_p = at.is_some_and(|index| index > 0 && command[index - 1] == "-p");
    let mut kept: Vec<String> = Vec::with_capacity(command.len());
    for (index, arg) in command.iter().enumerate() {
        let dropped = Some(index) == at || (after_p && Some(index + 1) == at);
        match (dropped, arg.contains(PROGRAM)) {
            (true, _) => {}
            (false, true) => {
                return Err(format!(
                    "`{arg}` holds {PROGRAM} inside a longer argument, so the session command cannot be made from it; set [run].command"
                ));
            }
            (false, false) => kept.push(arg.clone()),
        }
    }
    Ok(kept)
}

/// Whether an argument names the OpenEdge client, `_progres`.
fn is_client(arg: &str) -> bool {
    let name = arg.rsplit(['/', '\\']).next().unwrap_or(arg);
    let stem = name.strip_suffix(".exe").unwrap_or(name);
    stem.eq_ignore_ascii_case("_progres")
}

/// Sets the kind of session in `args`: `-b` for batch, none for the
/// character client, and the graphical client in place of `_progres` for
/// `gui`, where the platform has it.
fn set_mode(args: &mut Vec<String>, mode: RunMode, platform: Platform) -> Result<(), String> {
    match mode {
        RunMode::Batch => {
            if !args.iter().any(|arg| arg == "-b") {
                args.push("-b".to_string());
            }
        }
        RunMode::Character => args.retain(|arg| arg != "-b"),
        RunMode::Gui => {
            if platform != Platform::Windows {
                return Err("mode \"gui\" needs the graphical client (prowin), which this platform does not have; use \"character\" or \"batch\"".to_string());
            }
            args.retain(|arg| arg != "-b");
            let client = args.iter_mut().find(|arg| is_client(arg)).ok_or(
                "mode \"gui\" needs `_progres` in the command, to put `prowin` in its place",
            )?;
            *client = client.replace("_progres", "prowin");
        }
    }
    Ok(())
}

impl Session<'_> {
    /// The session command made from the worker command `base`: no worker
    /// program, the kind of session, `-p <program>` and the extra parameters.
    pub fn command_from(&self, base: &[String]) -> Result<Vec<String>, String> {
        let stripped = without_program(base)?;
        let values = [
            ("root", self.root.to_string()),
            ("worker", "1".to_string()),
            ("build", "run".to_string()),
        ];
        let mut args = expand_values(&stripped, &values)?;
        set_mode(&mut args, self.mode, self.platform)?;
        if let Some(program) = self.program {
            args.push("-p".to_string());
            args.push(program.to_string());
        }
        args.extend(self.parameters.iter().cloned());
        Ok(args)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn words(text: &str) -> Vec<String> {
        text.split(' ').map(str::to_string).collect()
    }

    fn made(
        base: &str,
        mode: RunMode,
        platform: Platform,
        program: Option<&str>,
    ) -> Result<Vec<String>, String> {
        let parameters = words("-param demo");
        let session = Session {
            root: "/w",
            mode,
            platform,
            program,
            parameters: match mode {
                RunMode::Character => &parameters,
                _ => &[],
            },
        };
        session.command_from(&words(base))
    }

    #[test]
    fn the_worker_program_pair_is_taken_out_and_the_program_added() {
        let base = "docker exec -i -w {root} dev _progres -b -q -pf /w/b.pf -p {program}";
        let got = made(base, RunMode::Batch, Platform::Unix, Some("a.p")).unwrap();
        assert_eq!(
            got,
            words("docker exec -i -w /w dev _progres -b -q -pf /w/b.pf -p a.p")
        );
    }

    #[test]
    fn a_bare_worker_program_is_taken_out_alone() {
        let got = made(
            "fake {program} --env e.json",
            RunMode::Batch,
            Platform::Unix,
            Some("a.p"),
        );
        assert_eq!(got.unwrap(), words("fake --env e.json -b -p a.p"));
    }

    #[test]
    fn character_mode_drops_batch_and_parameters_follow_the_program() {
        let got = made(
            "_progres -b -q -p {program}",
            RunMode::Character,
            Platform::Unix,
            Some("a.p"),
        );
        assert_eq!(got.unwrap(), words("_progres -q -p a.p -param demo"));
    }

    #[test]
    fn the_graphical_client_exists_on_windows_only() {
        let base = "C:\\dlc\\bin\\_progres.exe -b -p {program}";
        let unix = made(base, RunMode::Gui, Platform::Unix, Some("a.p"));
        assert!(unix.unwrap_err().contains("prowin"));
        let windows = made(base, RunMode::Gui, Platform::Windows, Some("a.p"));
        assert_eq!(windows.unwrap(), words("C:\\dlc\\bin\\prowin.exe -p a.p"));
    }

    #[test]
    fn a_program_inside_a_longer_argument_is_refused() {
        let got = made(
            "_progres -p={program}",
            RunMode::Batch,
            Platform::Unix,
            None,
        );
        assert!(got.unwrap_err().contains("set [run].command"));
    }

    #[test]
    fn a_worker_placeholder_has_a_value() {
        let base = "_progres -pf /w/pf-{worker}-{build}.pf -p {program}";
        let got = made(base, RunMode::Batch, Platform::Unix, None).unwrap();
        assert_eq!(got, words("_progres -pf /w/pf-1-run.pf -b"));
    }
}
