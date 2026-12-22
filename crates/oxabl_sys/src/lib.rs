//! The one place in oxabl that talks to the operating system.
//!
//! Every call that needs `unsafe` or a platform API lives here, behind a safe
//! function. The rest of the workspace keeps `unsafe_code = "deny"`. On Unix the
//! functions use `rustix`, which is safe. On Windows they use `windows-sys`, and each
//! `unsafe` block states its invariant in a `// SAFETY:` comment
//! (`docs/design/windows.md`, "The FFI boundary").
//!
//! The Unix and Windows versions of a function give the same answer for the same
//! situation, and that answer is tested on Unix. A fact that only Windows has (named
//! events, job objects, named pipes, `CancelSynchronousIo`) is in a module that exists
//! only there.

pub mod console;
pub mod file_facts;
pub mod filesystem;
pub mod process;
pub mod random;
pub mod security;

#[cfg(windows)]
pub mod job;
#[cfg(windows)]
pub mod named_event;
#[cfg(windows)]
pub mod pipe;
#[cfg(windows)]
mod win;

pub use file_facts::{FileFacts, file_facts, file_facts_at};
