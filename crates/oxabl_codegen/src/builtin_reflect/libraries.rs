//! The PROPATH of the reflection run: `$DLC/tty` and the procedure libraries that hold the
//! r-code of the `OpenEdge.*`, `Ccs.*` and `Progress.*` classes. The default PROPATH of the batch
//! client lacks netlib, messaging and rules.
//!
//! The list is fixed, and the installation is checked against it. A library that holds such
//! r-code and is not on the list is an error, because a type would not load for want of it. A
//! library on the list that is not there is an error too.

use super::runner::Runner;

/// The libraries under `$DLC/tty`, relative to it, in PROPATH order.
pub const LIBRARIES: [&str; 8] = [
    "OpenEdge.BusinessLogic.pl",
    "OpenEdge.Core.pl",
    "OpenEdge.ServerAdmin.pl",
    "ablunit.pl",
    "dataadmin.pl",
    "messaging/OpenEdge.Messaging.pl",
    "netlib/OpenEdge.Net.pl",
    "rules/OpenEdge.BusinessRules.pl",
];

/// The packages whose r-code makes a library one of the list.
const CLASS_ROOTS: [&str; 3] = ["OpenEdge/", "Ccs/", "Progress/"];
const MAX_LIBRARIES: usize = 1024;

/// The PROPATH for the installation at `dlc`, checked against the list.
pub fn propath(runner: &Runner, dlc: &str) -> Result<String, String> {
    let found = class_libraries(runner, dlc)?;
    check(dlc, &found)?;
    let mut propath = format!("{dlc}/tty");
    for library in LIBRARIES {
        propath.push_str(&format!(",{dlc}/tty/{library}"));
    }
    Ok(propath)
}

/// The libraries of the installation, relative to `$DLC/tty`, sorted, each with whether it
/// holds class r-code.
fn class_libraries(runner: &Runner, dlc: &str) -> Result<Vec<(String, bool)>, String> {
    let tty = format!("{dlc}/tty");
    let listing = runner
        .run_checked(
            "/",
            &[],
            &["find", &tty, "-type", "f", "-name", "*.pl"],
            None,
        )
        .map_err(|e| format!("could not list the procedure libraries under {tty}: {e}"))?;
    let listing = String::from_utf8(listing)
        .map_err(|_| format!("the library names under {tty} are not UTF-8"))?;
    let mut libraries: Vec<&str> = listing.lines().filter(|l| !l.is_empty()).collect();
    if libraries.len() > MAX_LIBRARIES {
        return Err(format!("{tty} holds more than {MAX_LIBRARIES} libraries"));
    }
    libraries.sort_unstable();
    let promsgs = format!("{dlc}/promsgs");
    let prolib = format!("{dlc}/bin/prolib");
    let mut found = Vec::new();
    for path in libraries {
        let relative = path
            .strip_prefix(&format!("{tty}/"))
            .ok_or_else(|| format!("`find` gave `{path}`, which is not under {tty}"))?;
        // A library that cannot be listed is not "without class r-code": it is not known.
        let units = runner
            .run_checked(
                "/",
                &[("PROMSGS", promsgs.as_str())],
                &[prolib.as_str(), path, "-list"],
                None,
            )
            .map_err(|e| format!("could not list the library {path}: {e}"))?;
        found.push((relative.to_string(), holds_class_code(&units)));
    }
    Ok(found)
}

/// The listing of a library has the names of its units, with `/` or `\` between the parts of a
/// package.
fn holds_class_code(listing: &[u8]) -> bool {
    String::from_utf8_lossy(listing).lines().any(|line| {
        let unit = line.trim_start().replace('\\', "/");
        CLASS_ROOTS.iter().any(|root| unit.starts_with(root))
    })
}

fn check(dlc: &str, found: &[(String, bool)]) -> Result<(), String> {
    for (library, holds_classes) in found {
        if *holds_classes && !LIBRARIES.contains(&library.as_str()) {
            return Err(format!(
                "the library {dlc}/tty/{library} holds OpenEdge, Ccs or Progress r-code and is not \
                 in the library list of builtin-reflect (crates/oxabl_codegen/src/builtin_reflect/libraries.rs)"
            ));
        }
    }
    for library in LIBRARIES {
        match found.iter().find(|(name, _)| name == library) {
            None => {
                return Err(format!(
                    "the library {dlc}/tty/{library} is in the library list and is not in the \
                     installation"
                ));
            }
            Some((_, false)) => {
                return Err(format!(
                    "the library {dlc}/tty/{library} is in the library list and holds no \
                     OpenEdge, Ccs or Progress r-code"
                ));
            }
            Some((_, true)) => {}
        }
    }
    Ok(())
}
