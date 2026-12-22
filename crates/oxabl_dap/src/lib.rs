//! A Debug Adapter Protocol server for classic AVM sessions (`docs/design/debugger.md`).
//!
//! `serve` reads the requests of an editor from an input and writes the responses and events to
//! an output (`oxabl debug-adapter` gives it the standard input and output). It starts an AVM
//! (`launch`) or connects to one (`attach`), and drives it with the client of `oxabl_debug`.
//!
//! The pieces: `framing` (the `Content-Length` messages, with a bound on every read), `message`
//! (requests, responses and events), `args` (the arguments of the requests), `debuggee` (the AVM
//! process of a launch, and its wrapper program), `method` (the
//! check of a launch that runs a class method), `session` (the connection and the state of a
//! stop), `book` (the breakpoints of the editor), `pathmap` and `sources` (the paths of the AVM
//! and of the editor), `stops` (the reason and stack of a stop), `rules` and `stop_rules` (the
//! conditions, hit counts and log messages of breakpoints, which never run program code), `ports`
//! (the claim on a debug port, so that two sessions never share one) and `adapter` and `requests`
//! (the loop and the requests).

pub mod adapter;
pub mod args;
pub mod book;
pub mod debuggee;
pub mod framing;
pub mod inbound;
pub mod message;
pub mod method;
pub mod pasoe;
pub mod pathmap;
pub mod ports;
mod requests;
pub mod rules;
pub mod session;
pub mod sources;
mod stop_rules;
pub mod stops;
pub mod vars;

use std::io::{BufRead, Write};
use std::sync::mpsc::sync_channel;

use adapter::Adapter;
use inbound::{QUEUE_CAPACITY, spawn_reader};
use message::Output;

/// Serves one editor until it disconnects or its input ends.
///
/// The input is read on a thread of its own, so a thread that waits for a line never delays the
/// AVM. When the editor goes away, an AVM that a `launch` started is stopped. `false` when the
/// input held bytes that cannot be framed.
pub fn serve<R, W>(input: R, output: W) -> bool
where
    R: BufRead + Send + 'static,
    W: Write,
{
    let (sender, receiver) = sync_channel(QUEUE_CAPACITY);
    spawn_reader(input, sender.clone());
    let mut adapter = Adapter::new(Output::new(output), receiver, sender);
    adapter.run();
    !adapter.input_failed
}
