//! A unit that XCODE encrypts, on a real AVM: the compiler reports no include
//! made inside it, so the key holds every file on the PROPATH.

use serde_json::Value;

use crate::common::built::unit;
use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::setup;

const INCLUDE_ONE: &str = "DEFINE VARIABLE fromInclude AS CHARACTER NO-UNDO INITIAL \"one\".\n";
const INCLUDE_TWO: &str = "DEFINE VARIABLE fromInclude AS CHARACTER NO-UNDO INITIAL \"two\".\n";
const PROGRAM: &str = "{inc/value.i}\nMESSAGE fromInclude.\n";

/// Encrypts `plain/enc.p` into `src/enc.p` with the XCODE utility of the
/// installation, with its default key, which needs no `XCODE` option to
/// compile. The utility is on the PATH of the worker command or in `$DLC/bin`.
fn encrypt(workspace: &Compile, target: &crate::common::openedge::Target) {
    workspace.write("plain/enc.p", PROGRAM);
    workspace.write("src/.keep", "");
    let program = format!(
        "DEFINE VARIABLE xcode AS CHARACTER NO-UNDO.\n\
         xcode = OS-GETENV(\"DLC\") + \"/bin/xcode\".\n\
         IF SEARCH(xcode) = ? AND OPSYS = \"UNIX\" THEN xcode = \"xcode\".\n\
         OS-COMMAND SILENT VALUE(xcode + \" -d {root}/src {root}/plain/enc.p\").\n\
         PUT UNFORMATTED \"XCODE DONE\" SKIP.\n\
         QUIT.\n",
        root = workspace.worker
    );
    let printed = workspace.run_program(target, &program);
    assert!(printed.contains("XCODE DONE"), "{printed}");
    let bytes = workspace.bytes("src/enc.p");
    assert!(
        bytes
            .iter()
            .take(512)
            .any(|byte| *byte < 0x20 && !b"\t\n\r\x0c".contains(byte)),
        "src/enc.p is not encrypted: xcode wrote {} bytes; {printed}",
        bytes.len()
    );
}

fn key_of(plan: &Value) -> String {
    unit(plan, "src/enc.p")["key"]
        .as_str()
        .unwrap_or_else(|| panic!("src/enc.p has no key: {plan}"))
        .to_string()
}

/// An encrypted program that includes a plain include: the key is a tree key,
/// a build compiles it, a change of the include compiles it again and the
/// r-code differs, a change of a file off the PROPATH does not.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn an_encrypted_program_is_compiled_again_when_its_include_changes() {
    let target = setup();
    let workspace = compile_workspace_with(
        &target,
        Options {
            sources: "directories = [\"src\"]\ninclude_paths = [\"src\"]".into(),
            outputs: String::new(),
            extra: String::new(),
            workers: 1,
        },
    );
    workspace.write("src/inc/value.i", INCLUDE_ONE);
    encrypt(&workspace, &target);

    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "propath-tree",
        "{plan}"
    );
    let first = key_of(&plan);
    workspace.build(&[], 0);
    let before = workspace.rcode();
    let rcode = before.get("enc.r").expect("enc.r").clone();
    assert_eq!(
        unit(&workspace.plan(), "src/enc.p")["action"],
        "up-to-date",
        "a second build has nothing to compile"
    );

    workspace.write("notes/other.txt", "off the PROPATH\n");
    assert_eq!(unit(&workspace.plan(), "src/enc.p")["action"], "up-to-date");

    workspace.write("src/inc/value.i", INCLUDE_TWO);
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{plan}");
    assert_ne!(key_of(&plan), first);
    workspace.build(&[], 0);
    let after = workspace.rcode();
    assert_ne!(
        after.get("enc.r").expect("enc.r"),
        &rcode,
        "the r-code holds the initial value that the include gives, so it changes with it"
    );
    assert_eq!(unit(&workspace.plan(), "src/enc.p")["action"], "up-to-date");
}
