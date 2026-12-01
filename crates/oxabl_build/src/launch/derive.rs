//! The session command that comes from the worker command.

use oxabl_workspace::RunMode;

use crate::worker::command::expand_values;

const PROGRAM: &str = "{program}";

/// What a session adds to the worker command.
pub struct Session<'a> {
    /// The workspace root as the session sees it.
    pub root: &'a str,
    pub mode: RunMode,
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

/// Sets the kind of session in `args`: `-b` for batch, none for the
/// character client.
fn set_mode(args: &mut Vec<String>, mode: RunMode) {
    match mode {
        RunMode::Batch => {
            if !args.iter().any(|arg| arg == "-b") {
                args.push("-b".to_string());
            }
        }
        RunMode::Character => args.retain(|arg| arg != "-b"),
    }
}

impl Session<'_> {
    /// The session command made from the worker command `base`: no worker
    /// program, the kind of session, `-p <program>` and the extra parameters.
    /// With it, the place of the program name in the command.
    pub fn command_from(&self, base: &[String]) -> Result<(Vec<String>, Vec<usize>), String> {
        let stripped = without_program(base)?;
        let values = [
            ("root", self.root.to_string()),
            ("worker", "1".to_string()),
            ("build", "run".to_string()),
        ];
        let mut args = expand_values(&stripped, &values)?;
        set_mode(&mut args, self.mode);
        let mut program_at = Vec::new();
        if let Some(program) = self.program {
            args.push("-p".to_string());
            program_at.push(args.len());
            args.push(program.to_string());
        }
        args.extend(self.parameters.iter().cloned());
        Ok((args, program_at))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn words(text: &str) -> Vec<String> {
        text.split(' ').map(str::to_string).collect()
    }

    fn made(base: &str, mode: RunMode, program: Option<&str>) -> Result<Vec<String>, String> {
        let parameters = words("-param demo");
        let session = Session {
            root: "/w",
            mode,
            program,
            parameters: match mode {
                RunMode::Character => &parameters,
                _ => &[],
            },
        };
        session.command_from(&words(base)).map(|(args, _)| args)
    }

    #[test]
    fn the_worker_program_pair_is_taken_out_and_the_program_added() {
        let base = "docker exec -i -w {root} dev _progres -b -q -pf /w/b.pf -p {program}";
        let got = made(base, RunMode::Batch, Some("a.p")).unwrap();
        assert_eq!(
            got,
            words("docker exec -i -w /w dev _progres -b -q -pf /w/b.pf -p a.p")
        );
    }

    #[test]
    fn a_bare_worker_program_is_taken_out_alone() {
        let got = made("fake {program} --env e.json", RunMode::Batch, Some("a.p"));
        assert_eq!(got.unwrap(), words("fake --env e.json -b -p a.p"));
    }

    #[test]
    fn character_mode_drops_batch_and_parameters_follow_the_program() {
        let got = made(
            "_progres -b -q -p {program}",
            RunMode::Character,
            Some("a.p"),
        );
        assert_eq!(got.unwrap(), words("_progres -q -p a.p -param demo"));
    }

    #[test]
    fn the_place_of_the_program_is_the_word_this_command_added() {
        let session = Session {
            root: "/w",
            mode: RunMode::Batch,
            program: Some("a.p"),
            parameters: &["a.p".to_string()],
        };
        let (args, at) = session
            .command_from(&words("_progres -p {program}"))
            .unwrap();
        assert_eq!(args, words("_progres -b -p a.p a.p"));
        assert_eq!(at, [3]);
    }

    #[test]
    fn a_program_inside_a_longer_argument_is_refused() {
        let got = made("_progres -p={program}", RunMode::Batch, None);
        assert!(got.unwrap_err().contains("set [run].command"));
    }

    #[test]
    fn a_worker_placeholder_has_a_value() {
        let base = "_progres -pf /w/pf-{worker}-{build}.pf -p {program}";
        let got = made(base, RunMode::Batch, None).unwrap();
        assert_eq!(got, words("_progres -pf /w/pf-1-run.pf -b"));
    }
}
