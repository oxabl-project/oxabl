//! Black-box tests of `oxabl_debug`: the client talks to a fake AVM over real sockets, and the
//! parser reads frames as the AVM writes them. One test binary: each module is a topic.

mod assign;
mod breakpoints;
mod commands;
mod errors;
mod exit;
mod fake_avm;
mod frames;
mod framing;
mod replies;
mod rig;
mod robustness;
mod running;
mod stack;
mod startup;
mod values;
