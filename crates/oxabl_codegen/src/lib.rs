//! The parts of the code generator that tests and other crates reach. The command line is in
//! `main.rs`.

pub mod builtin_blob;
pub mod builtin_join;

/// Whether a class name is a .NET type. The catalog does not hold one, so it is written as the
/// runtime gives it and a type that inherits it is not complete.
pub fn is_net_name(name: &str) -> bool {
    name.split_once('.')
        .is_some_and(|(head, _)| head.eq_ignore_ascii_case("System"))
}
