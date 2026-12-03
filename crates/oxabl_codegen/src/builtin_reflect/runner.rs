//! Run commands where OpenEdge is: on this machine, or through the prefix of
//! `OXABL_OPENEDGE_EXEC` (a container or another host). Files move through the standard input
//! and output of the commands, so no directory has to be shared.

use std::io::Write;
use std::process::{Command, Output, Stdio};
use std::thread;

/// The output of one command above this size is refused. The dump is the largest.
const MAX_OUTPUT_BYTES: usize = crate::builtin_catalog::MAX_DUMP_BYTES + (1 << 20);
const MAX_PREFIX_WORDS: usize = 32;
/// The part of a failed command's error output that a message shows.
const MAX_SHOWN_BYTES: usize = 16 << 10;

/// The files that the work directory can hold. `Workdir` removes each by name.
const WORK_FILES: [&str; 3] = ["dump-builtin-classes.p", "list.txt", "dump.txt"];
pub const PROGRAM_FILE: &str = WORK_FILES[0];
pub const LIST_FILE: &str = WORK_FILES[1];
pub const DUMP_FILE: &str = WORK_FILES[2];

pub struct Runner {
    /// The words that start a command there, with `{root}` for its directory. `None`: here.
    prefix: Option<Vec<String>>,
}

pub struct Installation {
    pub dlc: String,
    /// A directory where the work directory goes. It exists.
    pub scratch: String,
}

pub struct Setup {
    pub runner: Runner,
    pub installation: Installation,
}

/// What the environment says: the variables of the real-AVM suite, or `DLC`.
pub struct Environment {
    pub exec: Option<String>,
    pub scratch: Option<String>,
    pub dlc_there: Option<String>,
    pub dlc_here: Option<String>,
}

impl Environment {
    pub fn from_process() -> Environment {
        let read = |name: &str| std::env::var(name).ok().filter(|v| !v.is_empty());
        Environment {
            exec: read("OXABL_OPENEDGE_EXEC"),
            scratch: read("OXABL_OPENEDGE_SCRATCH"),
            dlc_there: read("OXABL_OPENEDGE_DLC"),
            dlc_here: read("DLC"),
        }
    }
}

/// The prefix wins when both ways are set.
pub fn setup(environment: &Environment) -> Result<Setup, String> {
    if let Some(exec) = &environment.exec {
        let prefix = parse_prefix(exec)?;
        let scratch = environment
            .scratch
            .clone()
            .ok_or("set OXABL_OPENEDGE_SCRATCH to a directory where OpenEdge runs".to_string())?;
        let dlc = environment
            .dlc_there
            .clone()
            .unwrap_or_else(|| "/psc/dlc".to_string());
        return Ok(Setup {
            runner: Runner {
                prefix: Some(prefix),
            },
            installation: Installation { dlc, scratch },
        });
    }
    let dlc = environment.dlc_here.clone().ok_or(
        "set DLC to an OpenEdge installation directory, or OXABL_OPENEDGE_EXEC".to_string(),
    )?;
    let scratch = match &environment.scratch {
        Some(scratch) => scratch.clone(),
        None => std::env::temp_dir()
            .to_str()
            .ok_or("the temporary directory is not UTF-8")?
            .to_string(),
    };
    Ok(Setup {
        runner: Runner { prefix: None },
        installation: Installation { dlc, scratch },
    })
}

fn parse_prefix(text: &str) -> Result<Vec<String>, String> {
    let prefix: Vec<String> = serde_json::from_str(text)
        .map_err(|e| format!("OXABL_OPENEDGE_EXEC must be a JSON array of strings: {e}"))?;
    if prefix.is_empty() {
        return Err("OXABL_OPENEDGE_EXEC is an empty array".to_string());
    }
    if prefix.len() > MAX_PREFIX_WORDS {
        return Err(format!(
            "OXABL_OPENEDGE_EXEC has more than {MAX_PREFIX_WORDS} words"
        ));
    }
    if prefix[0].is_empty() {
        return Err("OXABL_OPENEDGE_EXEC starts with an empty word".to_string());
    }
    Ok(prefix)
}

impl Runner {
    /// Run `argv` in the directory `root` with `env` added, and give its output. A command that
    /// cannot start, or that writes more than the limit, is an error. Its exit status is not:
    /// the caller decides.
    pub fn run(
        &self,
        root: &str,
        env: &[(&str, &str)],
        argv: &[&str],
        stdin: Option<&[u8]>,
    ) -> Result<Output, String> {
        assert!(!argv.is_empty(), "a command has a program");
        let mut command = self.command(root, env, argv);
        command
            .stdin(if stdin.is_some() {
                Stdio::piped()
            } else {
                Stdio::null()
            })
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        let name = argv[0];
        let mut child = command
            .spawn()
            .map_err(|e| format!("could not start `{name}`: {e}"))?;
        let mut pipe = child.stdin.take();
        let (output, written) = thread::scope(|scope| {
            let writer = scope.spawn(move || match (pipe.as_mut(), stdin) {
                (Some(pipe), Some(data)) => pipe.write_all(data),
                _ => Ok(()),
            });
            let output = child.wait_with_output();
            (output, writer.join())
        });
        let output = output.map_err(|e| format!("waiting for `{name}`: {e}"))?;
        match written {
            Ok(Ok(())) => {}
            // A command that ends before it reads its input: its status tells why.
            Ok(Err(e)) if e.kind() == std::io::ErrorKind::BrokenPipe => {}
            Ok(Err(e)) => return Err(format!("writing to `{name}`: {e}")),
            Err(_) => return Err(format!("the writer of `{name}` panicked")),
        }
        if output.stdout.len() > MAX_OUTPUT_BYTES || output.stderr.len() > MAX_OUTPUT_BYTES {
            return Err(format!("`{name}` wrote more than {MAX_OUTPUT_BYTES} bytes"));
        }
        Ok(output)
    }

    /// `run`, and a failed status is an error that shows the end of the error output.
    pub fn run_checked(
        &self,
        root: &str,
        env: &[(&str, &str)],
        argv: &[&str],
        stdin: Option<&[u8]>,
    ) -> Result<Vec<u8>, String> {
        let output = self.run(root, env, argv, stdin)?;
        if output.status.success() {
            return Ok(output.stdout);
        }
        Err(format!(
            "`{}` failed ({}){}",
            argv[0],
            output.status,
            shown(&output.stderr)
        ))
    }

    fn command(&self, root: &str, env: &[(&str, &str)], argv: &[&str]) -> Command {
        let Some(prefix) = &self.prefix else {
            let mut command = Command::new(argv[0]);
            command.args(&argv[1..]).envs(env.iter().copied());
            command.current_dir(root);
            return command;
        };
        let words: Vec<String> = prefix.iter().map(|w| w.replace("{root}", root)).collect();
        let mut command = Command::new(&words[0]);
        command.args(&words[1..]);
        // The prefix may not set the directory (`docker exec` has `-w`, a plain `ssh` has not):
        // the batch client writes its temporary files in it.
        command.args(["sh", "-c", "cd \"$1\" && shift && exec \"$@\"", "sh", root]);
        if !env.is_empty() {
            command.arg("env");
            for (name, value) in env {
                command.arg(format!("{name}={value}"));
            }
        }
        command.args(argv);
        command
    }
}

/// The text of a command's error output for a message, cut to a fixed size.
pub fn shown(bytes: &[u8]) -> String {
    let text = String::from_utf8_lossy(bytes);
    let text = text.trim_end();
    if text.is_empty() {
        return String::new();
    }
    let mut end = text.len().min(MAX_SHOWN_BYTES);
    while !text.is_char_boundary(end) {
        end -= 1;
    }
    let lines: Vec<String> = text[..end]
        .lines()
        .map(|l| format!("\n  avm: {l}"))
        .collect();
    lines.concat()
}

/// The directory where the files of one run are. `Drop` removes each file by name and then the
/// directory, so a failed run leaves nothing behind there.
pub struct Workdir<'a> {
    runner: &'a Runner,
    path: String,
}

impl<'a> Workdir<'a> {
    pub fn create(runner: &'a Runner, scratch: &str) -> Result<Workdir<'a>, String> {
        let path = format!("{scratch}/oxabl-reflect.{}", std::process::id());
        runner
            .run_checked("/", &[], &["mkdir", "--", &path], None)
            .map_err(|e| format!("could not make {path}: {e}"))?;
        Ok(Workdir { runner, path })
    }

    pub fn file(&self, name: &str) -> String {
        assert!(WORK_FILES.contains(&name), "`{name}` is not a work file");
        format!("{}/{name}", self.path)
    }

    pub fn put(&self, name: &str, data: &[u8]) -> Result<(), String> {
        let path = self.file(name);
        self.runner
            .run_checked(
                &self.path,
                &[],
                &["sh", "-c", "cat > \"$1\"", "sh", &path],
                Some(data),
            )
            .map(|_| ())
            .map_err(|e| format!("could not write {path}: {e}"))
    }

    pub fn get(&self, name: &str) -> Result<Vec<u8>, String> {
        let path = self.file(name);
        self.runner
            .run_checked(&self.path, &[], &["cat", "--", &path], None)
    }

    pub fn root(&self) -> &str {
        &self.path
    }
}

impl Drop for Workdir<'_> {
    fn drop(&mut self) {
        for name in WORK_FILES {
            let path = format!("{}/{name}", self.path);
            if let Err(e) =
                self.runner
                    .run_checked(&self.path, &[], &["rm", "-f", "--", &path], None)
            {
                eprintln!("builtin-reflect: could not remove {path}: {e}");
            }
        }
        if let Err(e) = self
            .runner
            .run_checked("/", &[], &["rmdir", "--", &self.path], None)
        {
            eprintln!("builtin-reflect: could not remove {}: {e}", self.path);
        }
    }
}
