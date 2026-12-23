//! Type arguments in a `CLASS` or `INTERFACE` header through `oxabl check`.
//! OpenEdge 12.8.9 refuses a user-defined generic declaration ("User-defined
//! generic type declaration is not supported"), and reads `INHERITS G<Target>`
//! only to say that the class is not generic. A later release takes the form,
//! so the file parses and the header keeps the bare name: the class name that
//! the path is judged against, the superclass whose members a subclass inherits.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

struct Project {
    dir: TempDir,
}

impl Project {
    fn new() -> Self {
        let project = Project {
            dir: TempDir::new().unwrap(),
        };
        project.write(
            "oxabl.toml",
            "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n",
        );
        project
    }

    fn write(&self, rel: &str, text: &str) {
        let path = self.dir.path().join(rel);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    /// `(code, text of the span)` of every finding in `rel`, sorted by position.
    #[track_caller]
    fn findings(&self, rel: &str) -> Vec<(String, String)> {
        let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(self.dir.path())
            .args(["check", "--json", "--no-format", rel])
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        let report: Value = serde_json::from_str(&stdout)
            .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{stdout}"));
        assert!(
            report["failures"].as_array().is_some_and(|f| f.is_empty()),
            "{rel} was not checked:\n{stdout}"
        );
        let written = fs::read_to_string(self.dir.path().join(rel)).unwrap();
        let mut found: Vec<(u64, String, String)> = report["diagnostics"]
            .as_array()
            .expect("diagnostics array")
            .iter()
            .map(|d| {
                let start = d["span"]["start"].as_u64().unwrap();
                let end = d["span"]["end"].as_u64().unwrap();
                (
                    start,
                    d["code"].as_str().unwrap().to_string(),
                    written[start as usize..end as usize].to_string(),
                )
            })
            .collect();
        found.sort();
        found.into_iter().map(|(_, c, t)| (c, t)).collect()
    }
}

const GENERIC: &str = "\
CLASS ap.G<T AS Progress.Lang.Object>:
  DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO GET. SET.
  DEFINE PUBLIC PROPERTY Item AS T NO-UNDO GET. SET.
  METHOD PUBLIC INTEGER Base():
    RETURN 1.
  END METHOD.
  METHOD PUBLIC VOID Put(INPUT item AS T):
    THIS-OBJECT:Item = item.
  END METHOD.
END CLASS.
";

#[test]
fn a_generic_header_parses_and_the_parameter_is_no_undefined_symbol() {
    let project = Project::new();
    project.write("ap/G.cls", GENERIC);
    assert_eq!(project.findings("ap/G.cls"), []);
}

#[test]
fn the_name_that_the_path_is_judged_against_has_no_type_arguments() {
    let project = Project::new();
    project.write("ap/Wrong.cls", &GENERIC.replace("ap.G", "ap.Other"));
    assert_eq!(
        project.findings("ap/Wrong.cls"),
        [("LINT0009".to_string(), "ap.Other".to_string())]
    );
}

#[test]
fn a_member_is_inherited_through_a_generic_superclass() {
    let project = Project::new();
    project.write("ap/G.cls", GENERIC);
    project.write("ap/Target.cls", "CLASS ap.Target:\nEND CLASS.\n");
    project.write(
        "ap/H.cls",
        "CLASS ap.H INHERITS ap.G<ap.Target>:\n\
           METHOD PUBLIC VOID Use():\n\
             DEFINE VARIABLE s AS CHARACTER NO-UNDO.\n\
             s = Count.\n\
             s = THIS-OBJECT:Base().\n\
             MESSAGE s.\n\
           END METHOD.\n\
         END CLASS.\n",
    );
    assert_eq!(
        project.findings("ap/H.cls"),
        [
            ("LINT0004".to_string(), "s".to_string()),
            ("LINT0004".to_string(), "s".to_string()),
        ]
    );
}

#[test]
fn an_interface_with_type_arguments_is_implemented_and_inherited() {
    let project = Project::new();
    project.write("ap/Target.cls", "CLASS ap.Target:\nEND CLASS.\n");
    project.write(
        "ap/I.cls",
        "INTERFACE ap.I<T AS Progress.Lang.Object>:\n  METHOD PUBLIC INTEGER Go(INPUT item AS T).\nEND INTERFACE.\n",
    );
    project.write(
        "ap/I2.cls",
        "INTERFACE ap.I2 INHERITS ap.I<ap.Target>:\nEND INTERFACE.\n",
    );
    project.write(
        "ap/J.cls",
        "CLASS ap.J IMPLEMENTS ap.I<ap.Target>:\n\
           METHOD PUBLIC INTEGER Go():\n\
             RETURN 1.\n\
           END METHOD.\n\
         END CLASS.\n",
    );
    for rel in ["ap/I.cls", "ap/I2.cls", "ap/J.cls"] {
        assert_eq!(project.findings(rel), [], "{rel}");
    }
}

#[test]
fn formatting_a_generic_header_keeps_its_tokens() {
    let project = Project::new();
    let text = "class   ap.G<T as Progress.Lang.Object,U>   inherits ap.B<ap.X>  \
                implements ap.I<ap.X> ,ap.J<K>:\n  define variable v as T no-undo.\nend class.\n";
    project.write("ap/G.cls", text);
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(project.dir.path())
        .args(["format", "--stdout", "ap/G.cls"])
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let squeeze = |s: &str| s.split_whitespace().collect::<String>();
    let formatted = String::from_utf8(out.stdout).unwrap();
    assert_eq!(squeeze(&formatted), squeeze(text));
    assert!(formatted.contains("ap.G<T"), "{formatted}");
}

#[test]
fn a_class_in_the_type_arguments_of_a_header_is_judged_like_any_class() {
    let project = Project::new();
    project.write("ap/G.cls", GENERIC);
    project.write(
        "ap/H.cls",
        "CLASS ap.H INHERITS ap.G<ap.Missing>:\nEND CLASS.\n",
    );
    assert_eq!(
        project.findings("ap/H.cls"),
        [("LINT0001".to_string(), "ap.Missing".to_string())]
    );
}
