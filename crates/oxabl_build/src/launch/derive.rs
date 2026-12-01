//! The session command that comes from the worker command.

use oxabl_workspace::RunMode;

use super::platform::{Platform, program_stem};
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
    pub platform: Platform,
    /// The ini file that gives a Windows client its PROPATH. It is put in
    /// the command when the command starts an OpenEdge client and names no
    /// ini file itself.
    pub ini: Option<&'a str>,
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
/// character client and the graphical client.
fn set_mode(args: &mut Vec<String>, mode: RunMode) {
    match mode {
        RunMode::Batch => {
            if !args.iter().any(|arg| arg == "-b") {
                args.push("-b".to_string());
            }
        }
        RunMode::Character | RunMode::Gui => args.retain(|arg| arg != "-b"),
    }
}

/// The programs of an OpenEdge installation that start a session.
fn is_client(program: &str) -> bool {
    matches!(
        program_stem(program).as_str(),
        "_progres" | "prowin" | "prowin32"
    )
}

/// `program` with the file name of the graphical client in place of
/// `_progres`, keeping the directory and the `.exe`. Any other program stays:
/// it is a wrapper or a client that the project chose.
fn graphical(program: &str) -> String {
    if program_stem(program) != "_progres" {
        return program.to_string();
    }
    let split = program.rfind(['/', '\\']).map_or(0, |at| at + 1);
    let (directory, name) = program.split_at(split);
    let extension = if name.to_ascii_lowercase().ends_with(".exe") {
        ".exe"
    } else {
        ""
    };
    format!("{directory}prowin{extension}")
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
        if self.platform.is_windows()
            && self.mode == RunMode::Gui
            && let Some(first) = args.first_mut()
        {
            *first = graphical(first);
        }
        set_mode(&mut args, self.mode);
        if let Some(ini) = self.ini
            && args.first().is_some_and(|program| is_client(program))
            && !args.iter().any(|arg| arg.eq_ignore_ascii_case("-ininame"))
        {
            let named = ["-basekey", "INI", "-ininame", ini].map(str::to_string);
            args.splice(1..1, named);
        }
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
            platform: Platform::Unix,
            ini: None,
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
            platform: Platform::Unix,
            ini: None,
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

    fn windows(base: &str, mode: RunMode, ini: Option<&str>) -> Vec<String> {
        let session = Session {
            root: "C:/w",
            mode,
            program: Some("a.p"),
            parameters: &[],
            platform: Platform::Windows,
            ini,
        };
        session.command_from(&words(base)).unwrap().0
    }

    #[test]
    fn the_graphical_client_is_prowin_with_no_batch_flag() {
        let got = windows(
            r"C:\dlcin\_progres.exe -b -q -p {program}",
            RunMode::Gui,
            None,
        );
        assert_eq!(got, words(r"C:\dlcin\prowin.exe -q -p a.p"));
        let bare = windows("_progres -b -p {program}", RunMode::Gui, None);
        assert_eq!(bare, words("prowin -p a.p"));
    }

    #[test]
    fn a_wrapper_or_another_client_is_not_swapped_for_the_graphical_one() {
        let got = windows("wsl.exe -e _progres -b -p {program}", RunMode::Gui, None);
        assert_eq!(got[0], "wsl.exe");
        assert!(got.contains(&"_progres".to_string()));
        let chosen = windows("prowin32.exe -p {program}", RunMode::Gui, None);
        assert_eq!(chosen, words("prowin32.exe -p a.p"));
    }

    #[test]
    fn the_character_and_batch_clients_stay_progres_on_windows() {
        let batch = windows("_progres.exe -p {program}", RunMode::Batch, None);
        assert_eq!(batch, words("_progres.exe -b -p a.p"));
        let character = windows("_progres.exe -b -p {program}", RunMode::Character, None);
        assert_eq!(character, words("_progres.exe -p a.p"));
    }

    #[test]
    fn the_ini_file_follows_the_program_and_moves_the_place_of_the_program() {
        let session = Session {
            root: "C:/w",
            mode: RunMode::Batch,
            program: Some("a.p"),
            parameters: &[],
            platform: Platform::Windows,
            ini: Some(r"C:\w\.oxabl\run\oxabl-run-1.ini"),
        };
        let (args, at) = session
            .command_from(&words("_progres.exe -q -p {program}"))
            .unwrap();
        assert_eq!(
            args,
            words(
                r"_progres.exe -basekey INI -ininame C:\w\.oxabl\run\oxabl-run-1.ini -q -b -p a.p"
            )
        );
        assert_eq!(args[at[0]], "a.p");
    }

    #[test]
    fn a_command_that_names_an_ini_file_or_starts_no_client_gets_none() {
        let own = windows(
            "_progres.exe -ininame my.ini -p {program}",
            RunMode::Batch,
            Some("x.ini"),
        );
        assert!(!own.contains(&"x.ini".to_string()), "{own:?}");
        let wrapper = windows(
            "wsl.exe -e _progres -p {program}",
            RunMode::Batch,
            Some("x.ini"),
        );
        assert!(!wrapper.contains(&"x.ini".to_string()), "{wrapper:?}");
    }
}
