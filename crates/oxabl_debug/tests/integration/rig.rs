//! What every session test needs: a fake AVM, a client connected to it, and the frames of the
//! observed start-up.

use std::fmt::Debug;
use std::time::Duration;

use oxabl_debug::{Client, Config, Encoding, FRAME_BYTES_MAX, Stop, TcpLink};

use crate::fake_avm::{FakeAvm, Step, expect, send};

/// The work directory of the synthetic programs.
pub const W: &str = "/work";

pub const DISPLAY: &str = "MSG_DISPLAY";
pub const ENTER: &str = "MSG_ENTER;";
pub const EXIT: &str = "MSG_EXIT;";

pub fn must<T, E: Debug>(result: Result<T, E>) -> T {
    match result {
        Ok(value) => value,
        Err(error) => panic!("expected success, got {error:?}"),
    }
}

pub fn config(encoding: Encoding) -> Config {
    Config {
        encoding,
        reply_timeout: Duration::from_secs(5),
        start_timeout: Duration::from_secs(5),
        frame_bytes_max: FRAME_BYTES_MAX,
    }
}

pub struct Rig {
    pub client: Client<TcpLink>,
    fake: FakeAvm,
}

impl Rig {
    pub fn new(script: Vec<Step>) -> Rig {
        Rig::with_encoding(script, Encoding::Utf8)
    }

    pub fn with_encoding(script: Vec<Step>, encoding: Encoding) -> Rig {
        Rig::with_config(script, config(encoding))
    }

    pub fn with_config(script: Vec<Step>, config: Config) -> Rig {
        let fake = FakeAvm::start(script);
        let link = must(TcpLink::connect(
            fake.address,
            Duration::from_secs(5),
            || false,
        ));
        Rig {
            client: Client::new(link, config),
            fake,
        }
    }

    /// A rig whose client has done the start-up, with `script` played after it.
    pub fn started(script: Vec<Step>) -> (Rig, Stop) {
        Rig::started_with(script, Encoding::Utf8)
    }

    pub fn started_with(script: Vec<Step>, encoding: Encoding) -> (Rig, Stop) {
        Rig::started_config(script, config(encoding))
    }

    pub fn started_config(script: Vec<Step>, config: Config) -> (Rig, Stop) {
        let mut steps = startup_steps();
        steps.extend(script);
        let mut rig = Rig::with_config(steps, config);
        let key = rig.fake.key();
        let stop = must(rig.client.start(move || key.press()));
        (rig, stop)
    }

    /// Closes the client and returns what the fake saw: `Err` when the client sent a command
    /// that the script does not have, or the script was not played to its end.
    pub fn finish(self) -> Result<(), String> {
        drop(self.client.into_link());
        self.fake.finish()
    }

    pub fn key(&self) -> crate::fake_avm::Key {
        self.fake.key()
    }
}

/// The start-up that worked in every run: two commands, the key, then the first stop.
pub fn startup_steps() -> Vec<Step> {
    vec![
        expect("SETPROP IDE 1"),
        expect("SETPROP RELPATH 0 GENLISTING 1"),
        Step::Key,
        Step::Quiet,
        send(&[DISPLAY, ENTER, &listing("dbg1.p", 44151, 0, &[])]),
    ]
}

/// `MSG_LISTING` of a program in the work directory.
pub fn listing(file: &str, id: u32, stopped: u32, breakpoints: &[(i32, u32)]) -> String {
    let title = if file.ends_with(".i") { "dbg1.p" } else { file };
    listing_titled(file, title, id, stopped, breakpoints)
}

/// A listing whose title is not the file: a class (the type name) or an include of a class.
pub fn listing_titled(
    file: &str,
    title: &str,
    id: u32,
    stopped: u32,
    breakpoints: &[(i32, u32)],
) -> String {
    let path = format!("{W}/{file}");
    let title = format!("{title} (LOCAL)");
    let mut text = format!(
        "MSG_LISTING;{path};{title};{path};{id};{};{stopped}",
        breakpoints.len()
    );
    for (line, bp_id) in breakpoints {
        text.push_str(&format!(";{line};{bp_id}"));
    }
    text
}

pub fn stopped_status(line: u32, location: &str) -> String {
    format!("MSG_STATUS;\nStopped at {line} in {location}. (3061)\n")
}
