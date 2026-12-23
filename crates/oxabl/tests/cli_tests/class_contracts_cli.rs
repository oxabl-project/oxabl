//! The class contract rules `CL008` to `CL011` through `oxabl check`
//! (`docs/design/class-members.md`, "Class contracts"). Each row is a program
//! that the OpenEdge 12.8 compiler refuses, with the finding it gives, or a
//! program that it accepts or that oxabl cannot read, with no finding.

use std::collections::BTreeMap;
use std::process::Command;

use serde_json::Value;

use crate::common::builtin_classes_ws::{CONFIG, CONFIG_STRICT, Workspace};

/// `(code, message)` of one finding.
type Finding = (String, String);

/// The files and the findings of one case. `@` is the package of the case.
struct Case {
    name: &'static str,
    files: &'static [(&'static str, &'static str)],
    findings: &'static [(&'static str, &'static str)],
}

const AREA: &str = "INTERFACE @.I:\n    METHOD PUBLIC DECIMAL Area().\nEND INTERFACE.\n";

const EMPTY: &str = "CLASS @.C IMPLEMENTS @.I:\nEND CLASS.\n";

const DRAW: &str = "CLASS @.B ABSTRACT:\n    METHOD PUBLIC ABSTRACT VOID Draw().\nEND CLASS.\n";

const DESCRIBE: &str = "CLASS @.B:\n    METHOD PUBLIC VOID D(INPUT a AS INTEGER):\n    \
                        END METHOD.\nEND CLASS.\n";

const INTERFACE_MEMBERS: &[Case] = &[
    Case {
        name: "method",
        files: &[("I", AREA), ("C", EMPTY)],
        findings: &[(
            "CL008",
            "class `@.C` does not implement method `Area` of interface `@.I`",
        )],
    },
    Case {
        name: "property_and_event",
        files: &[
            (
                "I",
                "INTERFACE @.I:\n    DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET.\n    \
                 DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\nEND INTERFACE.\n",
            ),
            ("C", EMPTY),
        ],
        findings: &[
            (
                "CL008",
                "class `@.C` does not implement property `Label` of interface `@.I`",
            ),
            (
                "CL008",
                "class `@.C` does not implement event `Changed` of interface `@.I`",
            ),
        ],
    },
    Case {
        name: "parent_interface",
        files: &[
            (
                "J",
                "INTERFACE @.J:\n    METHOD PUBLIC VOID F().\nEND INTERFACE.\n",
            ),
            ("I", "INTERFACE @.I INHERITS @.J:\nEND INTERFACE.\n"),
            ("C", EMPTY),
        ],
        findings: &[(
            "CL008",
            "class `@.C` does not implement method `F` of interface `@.J`",
        )],
    },
    // The compiler requires the members of an interface of an `ABSTRACT` class too.
    Case {
        name: "abstract_class",
        files: &[
            ("I", AREA),
            ("C", "CLASS @.C ABSTRACT IMPLEMENTS @.I:\nEND CLASS.\n"),
        ],
        findings: &[(
            "CL008",
            "class `@.C` does not implement method `Area` of interface `@.I`",
        )],
    },
    Case {
        name: "other_mode",
        files: &[
            (
                "I",
                "INTERFACE @.I:\n    METHOD PUBLIC VOID F(INPUT a AS INTEGER).\nEND INTERFACE.\n",
            ),
            (
                "C",
                "CLASS @.C IMPLEMENTS @.I:\n    METHOD PUBLIC VOID F(OUTPUT a AS INTEGER):\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[(
            "CL008",
            "class `@.C` does not implement method `F` of interface `@.I`",
        )],
    },
    Case {
        name: "property_for_a_method",
        files: &[
            (
                "I",
                "INTERFACE @.I:\n    METHOD PUBLIC CHARACTER Label().\nEND INTERFACE.\n",
            ),
            (
                "C",
                "CLASS @.C IMPLEMENTS @.I:\n    DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO \
                 GET. SET.\nEND CLASS.\n",
            ),
        ],
        findings: &[(
            "CL008",
            "class `@.C` does not implement method `Label` of interface `@.I`",
        )],
    },
    Case {
        name: "inherited_implementation",
        files: &[
            ("I", AREA),
            (
                "B",
                "CLASS @.B:\n    METHOD PUBLIC DECIMAL Area():\n        RETURN 1.0.\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
            ("C", "CLASS @.C INHERITS @.B IMPLEMENTS @.I:\nEND CLASS.\n"),
        ],
        findings: &[],
    },
    Case {
        name: "other_parameter_names",
        files: &[
            (
                "I",
                "INTERFACE @.I:\n    METHOD PUBLIC VOID F(INPUT a AS INTEGER, INPUT \
                 TABLE-HANDLE t).\n    DEFINE PUBLIC PROPERTY P AS INTEGER NO-UNDO GET.\n\
                 END INTERFACE.\n",
            ),
            (
                "C",
                "CLASS @.C IMPLEMENTS @.I:\n    DEFINE PUBLIC PROPERTY P AS INTEGER NO-UNDO GET. \
                 SET.\n    METHOD PUBLIC VOID F(INPUT b AS INT, INPUT TABLE-HANDLE u):\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
    Case {
        name: "root_class_implements",
        files: &[
            (
                "I",
                "INTERFACE @.I:\n    METHOD PUBLIC LOGICAL Equals(INPUT o AS \
                 Progress.Lang.Object).\nEND INTERFACE.\n",
            ),
            ("C", EMPTY),
        ],
        findings: &[],
    },
];

const ABSTRACT_MEMBERS: &[Case] = &[
    Case {
        name: "direct",
        files: &[("B", DRAW), ("C", "CLASS @.C INHERITS @.B:\nEND CLASS.\n")],
        findings: &[(
            "CL009",
            "class `@.C` does not implement abstract method `Draw` of class `@.B`",
        )],
    },
    // `OVERRIDE` is a modifier of an event: the one that has it is implemented.
    Case {
        name: "override_event",
        files: &[
            (
                "B",
                "CLASS @.B ABSTRACT:\n    DEFINE PUBLIC ABSTRACT EVENT Changed SIGNATURE VOID ().\n    \
                 DEFINE PUBLIC ABSTRACT EVENT Moved VOID ().\nEND CLASS.\n",
            ),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    DEFINE PUBLIC OVERRIDE EVENT Changed VOID ().\n\
                 END CLASS.\n",
            ),
        ],
        findings: &[(
            "CL009",
            "class `@.C` does not implement abstract event `Moved` of class `@.B`",
        )],
    },
    Case {
        name: "property_and_event",
        files: &[
            (
                "B",
                "CLASS @.B ABSTRACT:\n    DEFINE PUBLIC ABSTRACT PROPERTY Label AS CHARACTER \
                 NO-UNDO GET. SET.\n    DEFINE PUBLIC ABSTRACT EVENT Changed SIGNATURE VOID ().\n\
                 END CLASS.\n",
            ),
            ("C", "CLASS @.C INHERITS @.B:\nEND CLASS.\n"),
        ],
        findings: &[
            (
                "CL009",
                "class `@.C` does not implement abstract property `Label` of class `@.B`",
            ),
            (
                "CL009",
                "class `@.C` does not implement abstract event `Changed` of class `@.B`",
            ),
        ],
    },
    Case {
        name: "through_an_abstract_class",
        files: &[
            ("B", DRAW),
            ("M", "CLASS @.M ABSTRACT INHERITS @.B:\nEND CLASS.\n"),
            ("C", "CLASS @.C INHERITS @.M:\nEND CLASS.\n"),
        ],
        findings: &[(
            "CL009",
            "class `@.C` does not implement abstract method `Draw` of class `@.B`",
        )],
    },
    Case {
        name: "implemented_between",
        files: &[
            ("B", DRAW),
            (
                "M",
                "CLASS @.M ABSTRACT INHERITS @.B:\n    METHOD PUBLIC OVERRIDE VOID Draw():\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
            ("C", "CLASS @.C INHERITS @.M:\nEND CLASS.\n"),
        ],
        findings: &[],
    },
    // The concrete superclass `C` is refused in its own file, and `S` below it
    // is not.
    Case {
        name: "below_a_concrete_class",
        files: &[
            ("B", DRAW),
            ("C", "CLASS @.C INHERITS @.B:\nEND CLASS.\n"),
            ("S", "CLASS @.S INHERITS @.C:\nEND CLASS.\n"),
        ],
        findings: &[(
            "CL009",
            "class `@.C` does not implement abstract method `Draw` of class `@.B`",
        )],
    },
    Case {
        name: "abstract_subclass",
        files: &[
            ("B", DRAW),
            ("C", "CLASS @.C ABSTRACT INHERITS @.B:\nEND CLASS.\n"),
        ],
        findings: &[],
    },
];

const NO_OVERRIDE: &[Case] = &[
    Case {
        name: "same_signature",
        files: &[
            ("B", DESCRIBE),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC VOID D(INPUT other AS INT):\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[(
            "CL010",
            "method `D` has no `OVERRIDE`, but class `@.B` has a method of the same signature",
        )],
    },
    Case {
        name: "root_class_method",
        files: &[(
            "C",
            "CLASS @.C:\n    METHOD PUBLIC CHARACTER ToString():\n        RETURN \"x\".\n    \
             END METHOD.\n    METHOD PUBLIC LOGICAL Equals(INPUT o AS Progress.Lang.Object):\n        \
             RETURN TRUE.\n    END METHOD.\nEND CLASS.\n",
        )],
        findings: &[
            (
                "CL010",
                "method `ToString` has no `OVERRIDE`, but class `Progress.Lang.Object` has a \
                 method of the same signature",
            ),
            (
                "CL010",
                "method `Equals` has no `OVERRIDE`, but class `Progress.Lang.Object` has a \
                 method of the same signature",
            ),
        ],
    },
    Case {
        name: "package_private_of_the_same_package",
        files: &[
            (
                "B",
                "CLASS @.B:\n    METHOD PACKAGE-PRIVATE VOID D():\n    END METHOD.\nEND CLASS.\n",
            ),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PACKAGE-PRIVATE VOID D():\n    END METHOD.\n\
                 END CLASS.\n",
            ),
        ],
        findings: &[(
            "CL010",
            "method `D` has no `OVERRIDE`, but class `@.B` has a method of the same signature",
        )],
    },
    Case {
        name: "private_base",
        files: &[
            (
                "B",
                "CLASS @.B:\n    METHOD PRIVATE VOID D():\n    END METHOD.\nEND CLASS.\n",
            ),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC VOID D():\n    END METHOD.\n\
                 END CLASS.\n",
            ),
        ],
        findings: &[],
    },
    // Other compiler messages refuse these, and `OVERRIDE` does not cure them.
    Case {
        name: "final_or_wider_base",
        files: &[
            (
                "B",
                "CLASS @.B:\n    METHOD PUBLIC FINAL VOID D():\n    END METHOD.\n    \
                 METHOD PUBLIC VOID E():\n    END METHOD.\nEND CLASS.\n",
            ),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC VOID D():\n    END METHOD.\n    \
                 METHOD PROTECTED VOID E():\n    END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
    Case {
        name: "overloads",
        files: &[
            ("B", DESCRIBE),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC VOID D(INPUT a AS CHARACTER):\n    \
                 END METHOD.\n    METHOD PUBLIC VOID D(OUTPUT a AS INTEGER):\n    END METHOD.\n\
                 END CLASS.\n",
            ),
        ],
        findings: &[],
    },
];

const NO_BASE: &[Case] = &[
    Case {
        name: "no_method_of_the_name",
        files: &[(
            "C",
            "CLASS @.C:\n    METHOD PUBLIC OVERRIDE VOID Resize():\n    END METHOD.\n\
             END CLASS.\n",
        )],
        findings: &[(
            "CL011",
            "method `Resize` has `OVERRIDE`, but no superclass has a method `Resize` that it can \
             override",
        )],
    },
    Case {
        name: "other_parameters",
        files: &[
            ("B", DESCRIBE),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC OVERRIDE VOID D(INPUT a AS \
                 CHARACTER):\n    END METHOD.\n    METHOD PUBLIC OVERRIDE CHARACTER \
                 ToString(INPUT a AS INTEGER):\n        RETURN \"x\".\n    END METHOD.\n\
                 END CLASS.\n",
            ),
        ],
        findings: &[
            (
                "CL011",
                "method `D` has `OVERRIDE`, but no inherited method `D` has these parameters",
            ),
            (
                "CL011",
                "method `ToString` has `OVERRIDE`, but no inherited method `ToString` has these \
                 parameters",
            ),
        ],
    },
    Case {
        name: "private_base",
        files: &[
            (
                "B",
                "CLASS @.B:\n    METHOD PRIVATE VOID D():\n    END METHOD.\nEND CLASS.\n",
            ),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC OVERRIDE VOID D():\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[(
            "CL011",
            "method `D` has `OVERRIDE`, but no superclass has a method `D` that it can override",
        )],
    },
    Case {
        name: "bases",
        files: &[
            ("B", DESCRIBE),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC OVERRIDE VOID D(INPUT a AS \
                 INTEGER):\n    END METHOD.\n    METHOD PUBLIC OVERRIDE CHARACTER ToString():\n        \
                 RETURN \"x\".\n    END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
];

/// Each row has something that oxabl does not read, so nothing is certain.
const UNREADABLE: &[Case] = &[
    Case {
        name: "unresolved_superclass",
        files: &[
            ("I", AREA),
            (
                "C",
                "CLASS @.C INHERITS nope.Base IMPLEMENTS @.I:\n    METHOD PUBLIC OVERRIDE VOID \
                 Resize():\n    END METHOD.\n    METHOD PUBLIC CHARACTER ToString():\n        \
                 RETURN \"x\".\n    END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
    Case {
        name: "unresolved_interface",
        files: &[("C", "CLASS @.C IMPLEMENTS nope.I:\nEND CLASS.\n")],
        findings: &[],
    },
    Case {
        name: "include_in_the_superclass",
        files: &[
            ("I", AREA),
            ("B", "CLASS @.B:\n    {nope.i}\nEND CLASS.\n"),
            (
                "C",
                "CLASS @.C INHERITS @.B IMPLEMENTS @.I:\n    METHOD PUBLIC OVERRIDE VOID \
                 Resize():\n    END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
    Case {
        name: "include_in_the_class",
        files: &[
            ("I", AREA),
            ("C", "CLASS @.C IMPLEMENTS @.I:\n    {nope.i}\nEND CLASS.\n"),
        ],
        findings: &[],
    },
    Case {
        name: "preprocessor_branch_in_the_superclass",
        files: &[
            (
                "B",
                "CLASS @.B:\n    &IF DEFINED(extra) &THEN\n    METHOD PUBLIC VOID Resize():\n    \
                 END METHOD.\n    &ENDIF\nEND CLASS.\n",
            ),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC OVERRIDE VOID Resize():\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
    Case {
        name: "unresolved_parameter_type",
        files: &[
            (
                "B",
                "CLASS @.B:\n    METHOD PUBLIC VOID D(INPUT a AS nope.T):\n    END METHOD.\n    \
                 METHOD PUBLIC VOID E(INPUT a AS nope.T):\n    END METHOD.\nEND CLASS.\n",
            ),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC OVERRIDE VOID D(INPUT a AS \
                 nope.T):\n    END METHOD.\n    METHOD PUBLIC VOID E(INPUT a AS nope.T):\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
    Case {
        name: "a_cycle",
        files: &[
            ("B", "CLASS @.B INHERITS @.C:\nEND CLASS.\n"),
            (
                "C",
                "CLASS @.C INHERITS @.B:\n    METHOD PUBLIC OVERRIDE VOID Resize():\n    \
                 END METHOD.\nEND CLASS.\n",
            ),
        ],
        findings: &[],
    },
];

const CODES: [&str; 4] = ["CL008", "CL009", "CL010", "CL011"];

/// The contract findings of `oxabl check --json` in `ws`, by the path of the
/// file, in the order of the output.
#[track_caller]
fn contract_findings(ws: &Workspace) -> BTreeMap<String, Vec<Finding>> {
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--json", "--no-format", "."])
        .current_dir(&ws.root)
        .output()
        .unwrap();
    let json: Value = serde_json::from_slice(&out.stdout).unwrap_or_else(|e| {
        panic!(
            "stdout is not JSON ({e}): {}",
            String::from_utf8_lossy(&out.stderr)
        )
    });
    assert!(json["failures"].as_array().unwrap().is_empty(), "{json}");
    let mut found: BTreeMap<String, Vec<Finding>> = BTreeMap::new();
    for d in json["diagnostics"].as_array().unwrap() {
        let code = d["code"].as_str().unwrap();
        if CODES.contains(&code) {
            let path = d["path"].as_str().unwrap().replace('\\', "/");
            let path = path.trim_start_matches("./").to_string();
            found
                .entry(path)
                .or_default()
                .push((code.to_string(), d["message"].as_str().unwrap().to_string()));
        }
    }
    found
}

#[track_caller]
fn assert_cases(cases: &[Case]) {
    let ws = Workspace::new(Some(CONFIG_STRICT));
    let mut expected: BTreeMap<String, Vec<Finding>> = BTreeMap::new();
    for case in cases {
        for (name, text) in case.files {
            ws.write(
                &format!("{}/{name}.cls", case.name),
                &text.replace('@', case.name),
            );
        }
        if !case.findings.is_empty() {
            let findings = case
                .findings
                .iter()
                .map(|(code, message)| (code.to_string(), message.replace('@', case.name)))
                .collect();
            expected.insert(format!("{}/C.cls", case.name), findings);
        }
    }
    assert_eq!(contract_findings(&ws), expected);
}

#[test]
fn a_missing_interface_member_is_cl008() {
    assert_cases(INTERFACE_MEMBERS);
}

#[test]
fn a_missing_abstract_member_is_cl009() {
    assert_cases(ABSTRACT_MEMBERS);
}

#[test]
fn a_missing_override_is_cl010() {
    assert_cases(NO_OVERRIDE);
}

#[test]
fn an_override_of_nothing_is_cl011() {
    assert_cases(NO_BASE);
}

#[test]
fn a_supertype_that_is_not_read_gives_no_finding() {
    assert_cases(UNREADABLE);
}

#[test]
fn a_member_of_an_include_is_reported_at_the_include() {
    let ws = Workspace::new(Some(CONFIG_STRICT));
    ws.write("cc/I.cls", &AREA.replace('@', "cc"));
    ws.write("cc/B.cls", &DESCRIBE.replace('@', "cc"));
    ws.write(
        "cc/area.i",
        "    METHOD PUBLIC DECIMAL Area():\n        RETURN 1.0.\n    END METHOD.\n\
         \x20   METHOD PUBLIC VOID D(INPUT a AS INTEGER):\n    END METHOD.\n",
    );
    ws.write(
        "cc/C.cls",
        "CLASS cc.C INHERITS cc.B IMPLEMENTS cc.I:\n    {cc/area.i}\nEND CLASS.\n",
    );
    assert_eq!(
        contract_findings(&ws),
        BTreeMap::from([(
            "cc/C.cls".to_string(),
            vec![(
                "CL010".to_string(),
                "method `D` has no `OVERRIDE`, but class `cc.B` has a method of the same \
                 signature (in cc/area.i:4, reached through this include)"
                    .to_string(),
            )],
        )])
    );
    // The edit would be in the include, which other classes can share.
    let before = std::fs::read_to_string(ws.path("cc/C.cls")).unwrap();
    assert_eq!(with_every_fix(&ws, "cc/C.cls"), before);
}

/// `app/C.cls` breaks each of the four contracts once.
fn issue_workspace(config: &str) -> Workspace {
    let ws = Workspace::new(Some(config));
    ws.write("cc/I.cls", &AREA.replace('@', "cc"));
    ws.write(
        "cc/B.cls",
        "CLASS cc.B ABSTRACT:\n    METHOD PUBLIC ABSTRACT VOID Draw().\n    \
         METHOD PUBLIC CHARACTER Describe():\n        RETURN \"base\".\n    END METHOD.\n\
         END CLASS.\n",
    );
    ws.write(
        "cc/C.cls",
        "CLASS cc.C INHERITS cc.B IMPLEMENTS cc.I:\n    METHOD PUBLIC CHARACTER Describe():\n        \
         RETURN \"square\".\n    END METHOD.\n    METHOD PUBLIC OVERRIDE VOID Resize():\n    \
         END METHOD.\nEND CLASS.\n",
    );
    ws
}

fn codes(findings: &BTreeMap<String, Vec<Finding>>) -> Vec<&str> {
    let mut codes: Vec<&str> = findings
        .values()
        .flatten()
        .map(|(code, _)| code.as_str())
        .collect();
    codes.sort_unstable();
    codes
}

#[test]
fn the_contract_rules_are_off_by_default() {
    assert_eq!(
        codes(&contract_findings(&issue_workspace(CONFIG_STRICT))),
        CODES
    );
    assert!(contract_findings(&issue_workspace(CONFIG)).is_empty());
}

#[test]
fn a_file_with_a_parse_error_is_not_judged() {
    let ws = issue_workspace(CONFIG_STRICT);
    let text = std::fs::read_to_string(ws.path("cc/C.cls")).unwrap();
    ws.write("cc/C.cls", &format!("{text}DEFINE VARIABLE .\n"));
    assert!(contract_findings(&ws).is_empty());
}

#[test]
fn a_newer_openedge_than_the_catalog_judges_only_what_it_reads() {
    let config = format!("{CONFIG_STRICT}[workspace.preprocessor]\nproversion = \"99.0\"\n");
    let ws = issue_workspace(&config);
    ws.write(
        "cc/Log.cls",
        "CLASS cc.Log IMPLEMENTS OpenEdge.Logging.ILogWriter:\n    \
         METHOD PUBLIC OVERRIDE CHARACTER ToString():\n        RETURN \"log\".\n    END METHOD.\n\
         END CLASS.\n",
    );
    // `ILogWriter` may have changed, so `cc.Log` is silent. `cc.C` reads all it
    // inherits, but a newer `Progress.Lang.Object` may hold the `Resize` that it
    // overrides.
    assert_eq!(codes(&contract_findings(&ws)), ["CL008", "CL009", "CL010"]);
}

#[test]
fn check_fix_adds_override_in_the_keyword_case_of_the_project() {
    let config = format!("{CONFIG_STRICT}[workspace.style]\nkeyword_case = \"Lowercase\"\n");
    let ws = issue_workspace(&config);
    let before = std::fs::read_to_string(ws.path("cc/C.cls")).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--fix", "--no-format", "cc/C.cls"])
        .current_dir(&ws.root)
        .output()
        .unwrap();
    let after = std::fs::read_to_string(ws.path("cc/C.cls")).unwrap();
    // A stub does nothing, so `--fix` writes none.
    assert_eq!(
        after,
        before.replace(
            "METHOD PUBLIC CHARACTER Describe",
            "METHOD PUBLIC override CHARACTER Describe"
        ),
        "{}",
        String::from_utf8_lossy(&out.stdout)
    );
}

/// The text of `file` with every fix of its contract findings applied.
#[track_caller]
fn with_every_fix(ws: &Workspace, file: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--json", "--no-format", file])
        .current_dir(&ws.root)
        .output()
        .unwrap();
    let json: Value = serde_json::from_slice(&out.stdout).unwrap();
    let mut edits: Vec<(usize, usize, String)> = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| CODES.contains(&d["code"].as_str().unwrap()))
        .flat_map(|d| d["fixes"].as_array().cloned().unwrap_or_default())
        .flat_map(|fix| fix["edits"].as_array().cloned().unwrap())
        .map(|edit| {
            (
                edit["span"]["start"].as_u64().unwrap() as usize,
                edit["span"]["end"].as_u64().unwrap() as usize,
                edit["new_text"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    // From the end, so each edit keeps the offsets of those before it.
    edits.sort_by_key(|(start, ..)| *start);
    let mut text = std::fs::read_to_string(ws.path(file)).unwrap();
    for (start, end, new_text) in edits.into_iter().rev() {
        text.replace_range(start..end, &new_text);
    }
    text
}

#[test]
fn the_stubs_implement_the_missing_members() {
    let config = format!("{CONFIG_STRICT}[workspace.style]\nkeyword_case = \"Lowercase\"\n");
    let ws = Workspace::new(Some(&config));
    ws.write(
        "cc/I.cls",
        "INTERFACE cc.I:\n    DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET.\n    \
         METHOD PUBLIC INTEGER Delete(INPUT a AS CHARACTER, OUTPUT b AS cc.I).\nEND INTERFACE.\n",
    );
    ws.write(
        "cc/B.cls",
        "CLASS cc.B ABSTRACT:\n    METHOD PROTECTED ABSTRACT VOID Draw(INPUT-OUTPUT a AS \
         INTEGER EXTENT).\nEND CLASS.\n",
    );
    ws.write(
        "cc/C.cls",
        "class cc.C inherits cc.B implements cc.I:\n  define public property Own as integer \
         no-undo get. set.\nend class.\n",
    );
    let fixed = with_every_fix(&ws, "cc/C.cls");
    // The members keep their spelling, the keywords take the case of the
    // project, and the indentation is that of the class.
    assert_eq!(
        fixed,
        "class cc.C inherits cc.B implements cc.I:\n  define public property Own as integer \
         no-undo get. set.\n\
         \n  define public property Label as character no-undo get. set.\n\
         \n  method public integer Delete(input p1 as character, output p2 as cc.I):\n    \
         return ?.\n  end method.\n\
         \n  method protected override void Draw(input-output p1 as integer extent):\n  \
         end method.\n\
         end class.\n"
    );
    ws.write("cc/C.cls", &fixed);
    assert_eq!(contract_findings(&ws), BTreeMap::new());
}
