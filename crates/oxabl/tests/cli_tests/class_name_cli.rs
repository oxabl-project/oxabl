//! LINT0009 and LINT0010 through `oxabl check`: a `CLASS`, `INTERFACE` or
//! `ENUM` name that does not fit the path of its file on the include paths.
//! Each case follows what OpenEdge 12.8.9 does with a synthetic file of the same
//! shape.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

struct Project {
    dir: TempDir,
}

/// One finding of the two rules.
#[derive(Debug, PartialEq)]
struct Finding {
    code: String,
    severity: String,
    text: String,
    message: String,
}

impl Project {
    fn new(include_paths: &str) -> Self {
        let project = Project {
            dir: TempDir::new().unwrap(),
        };
        project.write(
            "oxabl.toml",
            &format!(
                "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = {include_paths}\n"
            ),
        );
        project
    }

    fn write(&self, rel: &str, text: &str) {
        let path = self.dir.path().join(rel);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    /// Writes `rel` and gives the findings of the two rules in it.
    #[track_caller]
    fn check(&self, rel: &str, text: &str) -> Vec<Finding> {
        self.write(rel, text);
        let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(self.dir.path())
            .args(["check", "--json", "--no-format", rel])
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        let v: Value = serde_json::from_str(&stdout)
            .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{stdout}"));
        assert!(
            v["failures"].as_array().is_some_and(|f| f.is_empty()),
            "the file was not checked:\n{stdout}"
        );
        v["diagnostics"]
            .as_array()
            .expect("diagnostics array")
            .iter()
            .filter(|d| d["code"] == "LINT0009" || d["code"] == "LINT0010")
            .map(|d| {
                let start = d["span"]["start"].as_u64().unwrap() as usize;
                let end = d["span"]["end"].as_u64().unwrap() as usize;
                let file = self.dir.path().join(d["path"].as_str().unwrap());
                let written = fs::read_to_string(file).unwrap();
                Finding {
                    code: d["code"].as_str().unwrap().to_string(),
                    severity: d["severity"].as_str().unwrap().to_string(),
                    text: written[start..end].to_string(),
                    message: d["message"].as_str().unwrap().to_string(),
                }
            })
            .collect()
    }

    #[track_caller]
    fn silent(&self, rel: &str, text: &str) {
        let findings = self.check(rel, text);
        assert!(findings.is_empty(), "{rel}: {findings:?}");
    }

    /// The one finding of `rel`.
    #[track_caller]
    fn one(&self, rel: &str, text: &str) -> Finding {
        let mut findings = self.check(rel, text);
        assert_eq!(findings.len(), 1, "{rel}: {findings:?}");
        findings.remove(0)
    }
}

#[test]
fn a_name_that_the_path_does_not_end_with_is_an_error() {
    let project = Project::new("[\".\"]");
    for (rel, text, name, number, expected) in [
        (
            "ap/WrongPkg.cls",
            "CLASS wrong.WrongPkg:\nEND CLASS.\n",
            "wrong.WrongPkg",
            "12629",
            "ap.WrongPkg",
        ),
        (
            "ap/WrongName.cls",
            "CLASS ap.Other:\nEND CLASS.\n",
            "ap.Other",
            "12629",
            "ap.WrongName",
        ),
        (
            "ap/Ifc.cls",
            "INTERFACE ap.Other:\nEND INTERFACE.\n",
            "ap.Other",
            "12855",
            "ap.Ifc",
        ),
        (
            "ap/Kind.cls",
            "ENUM ap.Other:\n  DEFINE ENUM A.\nEND ENUM.\n",
            "ap.Other",
            "17951",
            "ap.Kind",
        ),
    ] {
        let found = project.one(rel, text);
        assert_eq!(
            (&*found.code, &*found.severity, &*found.text),
            ("LINT0009", "error", name),
            "{rel}"
        );
        assert!(found.message.contains(number), "{rel}: {}", found.message);
        assert!(found.message.contains(expected), "{rel}: {}", found.message);
    }
}

#[test]
fn a_name_with_no_package_in_a_subdirectory_is_a_warning() {
    let project = Project::new("[\".\"]");
    let found = project.one("ap/TestClass.cls", "CLASS TestClass:\nEND CLASS.\n");
    assert_eq!(
        (&*found.code, &*found.severity, &*found.text),
        ("LINT0010", "warning", "TestClass")
    );
    assert!(found.message.contains("ap.TestClass"), "{}", found.message);
    assert!(found.message.contains("12629"), "{}", found.message);
}

#[test]
fn a_package_that_the_path_ends_with_names_its_own_root() {
    // `src` is on the PROPATH of a project that compiles this file, and the
    // include paths do not say so.
    let project = Project::new("[\".\"]");
    project.silent("src/app/Thing.cls", "CLASS app.Thing:\nEND CLASS.\n");
}

#[test]
fn a_name_that_is_the_path_is_silent() {
    let project = Project::new("[\".\"]");
    project.silent("Top.cls", "CLASS Top:\nEND CLASS.\n");
    project.silent("ap/Right.cls", "CLASS ap.Right:\nEND CLASS.\n");
    // The compiler ignores letter case here.
    project.silent("ap/CaseCls.cls", "CLASS AP.casecls:\nEND CLASS.\n");
    project.silent("ap/I.cls", "INTERFACE ap.I:\nEND INTERFACE.\n");
    project.silent("ap/E.cls", "ENUM ap.E:\n  DEFINE ENUM A.\nEND ENUM.\n");
}

#[test]
fn any_include_path_that_holds_the_file_can_make_the_name_fit() {
    let project = Project::new("[\".\", \"ap\"]");
    // A class with no package that its own directory is on the PROPATH for.
    project.silent("ap/TestClass.cls", "CLASS TestClass:\nEND CLASS.\n");

    let project = Project::new("[\".\", \"src\"]");
    project.silent("src/ap/X.cls", "CLASS ap.X:\nEND CLASS.\n");
    project.silent("src/ap/Y.cls", "CLASS src.ap.Y:\nEND CLASS.\n");
}

#[test]
fn a_file_on_no_include_path_is_silent() {
    let project = Project::new("[\"src\"]");
    project.silent("other/x.cls", "CLASS wrong.Name:\nEND CLASS.\n");
    let project = Project::new("[]");
    project.silent("ap/x.cls", "CLASS wrong.Name:\nEND CLASS.\n");
}

#[test]
fn a_name_from_an_include_is_judged_for_the_class_file() {
    let project = Project::new("[\".\"]");
    project.write("hdr.i", "CLASS Other:\n");
    let found = project.one("ap/Inc.cls", "{hdr.i}\nEND CLASS.\n");
    assert_eq!(found.code, "LINT0009", "{found:?}");
    // The include alone is no class file.
    project.silent("hdr.i", "CLASS Other:\n");
}

#[test]
fn a_name_that_the_preprocessor_cannot_write_whole_is_silent() {
    let project = Project::new("[\".\"]");
    project.silent("ap/A.cls", "CLASS {&PACKAGE}Other:\nEND CLASS.\n");
    project.silent("ap/B.cls", "CLASS ap.Other{&SUFFIX}:\nEND CLASS.\n");
    project.silent("ap/C.cls", "{missing.i}Other:\nEND CLASS.\n");
}

#[test]
fn a_procedure_is_not_judged() {
    let project = Project::new("[\".\"]");
    project.silent("ap/p.p", "CLASS Other:\nEND CLASS.\n");
}

#[test]
fn a_project_can_turn_the_warning_off() {
    let project = Project::new("[\".\"]");
    project.write(
        "oxabl.toml",
        "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n\
         [workspace.lint]\nclass-missing-package = \"off\"\n",
    );
    project.silent("ap/TestClass.cls", "CLASS TestClass:\nEND CLASS.\n");
    let found = project.one("ap/Other.cls", "CLASS ap.TestClass:\nEND CLASS.\n");
    assert_eq!(found.code, "LINT0009");
}

/// A listed entry class compiles from its own directory, as `oxabl build`
/// compiles it. The path in the list is exact and relative to the root.
#[test]
fn a_class_that_the_build_lists_as_an_entry_class_is_silent() {
    let project = Project::new("[\".\"]");
    project.write(
        "oxabl.toml",
        "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n\
         [build]\nentry_classes = [\"web/Handler.cls\", \"web/Misnamed.cls\"]\n",
    );
    project.silent("web/Handler.cls", "CLASS Handler:\nEND CLASS.\n");
    let found = project.one("web/Other.cls", "CLASS Other:\nEND CLASS.\n");
    assert_eq!(found.code, "LINT0010");
    assert!(
        found.message.contains("`web.Other`"),
        "message: {}",
        found.message
    );
    // The list does not change what the file name must be.
    let found = project.one("web/Misnamed.cls", "CLASS Else:\nEND CLASS.\n");
    assert_eq!(found.code, "LINT0009");
}
