//! A client for the classic AVM debug protocol (`docs/design/debugger.md`).
//!
//! The AVM runs with `-debugReady <port>`, listens on the port, and speaks NUL-terminated text
//! frames on two TCP connections. This crate has the framing (`frame`), the commands the client
//! sends (`command`), the typed replies (`reply`, `value`), what the AVM did with each breakpoint
//! (`breakpoints`), the transport (`link`) and the session that keeps the order of it all
//! (`session`). It starts no process and knows no editor protocol: the debug adapter builds on it.

pub mod breakpoints;
pub mod command;
pub mod frame;
pub mod link;
pub mod reply;
pub mod session;
pub mod value;

pub use breakpoints::{Authority, Breakpoint, BreakpointStatus};
pub use command::{AssignKind, BreakpointRequest, Command, CommandError, PropSetting};
pub use frame::{DecodeError, EncodeError, Encoding, FRAME_BYTES_MAX, FrameBuffer, FrameError};
pub use link::{Link, TcpLink};
pub use reply::{
    Access, ArrayItem, ClassInfo, ClassMember, Displayed, Field, INDETERMINATE_EXTENT,
    ListedBreakpoint, Listing, MemberKind, NamedKind, Parameter, ParameterMode, ParseError,
    ParseReason, REFUSED_LINE, Reply, StackFrame, Status, StatusKind, Variable, Visibility,
    Watchpoint, parse_frame, parse_reply,
};
pub use session::{
    Answers, Client, Config, DISPLAYS_MAX, Event, REPLY_TIMEOUT_DEFAULT, Resume,
    START_TIMEOUT_DEFAULT, SessionError, State, Stop,
};
pub use value::Value;
