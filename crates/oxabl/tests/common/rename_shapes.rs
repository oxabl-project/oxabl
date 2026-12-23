//! A workspace of one interface, two classes and two programs, and the renames
//! that the fake AVM and a real AVM run over it, one after the other. Each
//! rename changes one name, and no other word of the workspace spells it.

use std::collections::BTreeMap;
use std::fs;
use std::path::Path;
use std::process::Command;

pub const FILES: &[(&str, &str)] = &[
    (
        "src/app/IShape.cls",
        "INTERFACE app.IShape:\n\
         \x20   METHOD PUBLIC DECIMAL Area().\n\
         END INTERFACE.\n",
    ),
    (
        "src/app/Shape.cls",
        "CLASS app.Shape ABSTRACT IMPLEMENTS app.IShape:\n\
         \x20   DEFINE PUBLIC PROPERTY Colour AS CHARACTER NO-UNDO GET. SET.\n\
         \x20   DEFINE PUBLIC EVENT Resized SIGNATURE VOID ().\n\
         \n\
         \x20   METHOD PUBLIC ABSTRACT DECIMAL Area().\n\
         \n\
         \x20   METHOD PUBLIC VOID Grow():\n\
         \x20       Resized:Publish().\n\
         \x20   END METHOD.\n\
         END CLASS.\n",
    ),
    (
        "src/app/Square.cls",
        "CLASS app.Square INHERITS app.Shape:\n\
         \x20   DEFINE PUBLIC PROPERTY Side AS DECIMAL NO-UNDO GET. SET.\n\
         \n\
         \x20   CONSTRUCTOR PUBLIC Square(INPUT pdSide AS DECIMAL):\n\
         \x20       SUPER().\n\
         \x20       Side = pdSide.\n\
         \x20   END CONSTRUCTOR.\n\
         \n\
         \x20   METHOD PUBLIC OVERRIDE DECIMAL Area():\n\
         \x20       RETURN Side * Side.\n\
         \x20   END METHOD.\n\
         \n\
         \x20   METHOD PUBLIC VOID Watch():\n\
         \x20       Resized:Subscribe(OnResized).\n\
         \x20   END METHOD.\n\
         \n\
         \x20   METHOD PUBLIC VOID OnResized():\n\
         \x20       MESSAGE Colour Area().\n\
         \x20   END METHOD.\n\
         END CLASS.\n",
    ),
    (
        "src/use.p",
        "DEFINE VARIABLE oSquare AS app.Square NO-UNDO.\n\
         DEFINE VARIABLE oShape AS app.Shape NO-UNDO.\n\
         DEFINE VARIABLE oAny AS app.IShape NO-UNDO.\n\
         \n\
         oSquare = NEW app.Square(2).\n\
         oShape = oSquare.\n\
         oAny = oSquare.\n\
         oSquare:Colour = \"red\".\n\
         oSquare:Watch().\n\
         oShape:Grow().\n\
         MESSAGE oSquare:Area() oShape:Area() oAny:Area() oShape:Colour.\n\
         {tally.p}\n\
         RUN tally.p.\n",
    ),
    ("src/tally.p", "MESSAGE \"counted\".\n"),
];

/// A rename from the first place of `file` that writes `needle`, whose last
/// word is the name.
pub struct Step {
    pub file: &'static str,
    pub needle: &'static str,
    pub old: &'static str,
    pub new: &'static str,
}

/// A method of an interface and an abstract class, a property, an event, a
/// class, an interface and a program. A step names the files that the steps
/// before it left.
pub const STEPS: &[Step] = &[
    Step {
        file: "src/app/IShape.cls",
        needle: "DECIMAL Area",
        old: "Area",
        new: "Surface",
    },
    Step {
        file: "src/app/Shape.cls",
        needle: "PROPERTY Colour",
        old: "Colour",
        new: "Shade",
    },
    Step {
        file: "src/app/Shape.cls",
        needle: "EVENT Resized",
        old: "Resized",
        new: "Grown",
    },
    Step {
        file: "src/app/Shape.cls",
        needle: "CLASS app.Shape",
        old: "Shape",
        new: "Polygon",
    },
    Step {
        file: "src/app/IShape.cls",
        needle: "INTERFACE app.IShape",
        old: "IShape",
        new: "IFigure",
    },
    Step {
        file: "src/use.p",
        needle: "RUN tally",
        old: "tally",
        new: "recount",
    },
];

/// `text` with each whole word that spells `old`, in any case, written as `new`.
pub fn renamed(text: &str, old: &str, new: &str) -> String {
    let word = |c: char| c.is_alphanumeric() || c == '_' || c == '-';
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(first) = rest.chars().next() {
        let end = if word(first) {
            rest.find(|c| !word(c)).unwrap_or(rest.len())
        } else {
            first.len_utf8()
        };
        let part = &rest[..end];
        out.push_str(if part.eq_ignore_ascii_case(old) {
            new
        } else {
            part
        });
        rest = &rest[end..];
    }
    out
}

/// The files of the fixture, by their path below the workspace.
pub fn files() -> BTreeMap<String, String> {
    FILES
        .iter()
        .map(|(path, text)| (path.to_string(), text.to_string()))
        .collect()
}

/// Runs `step` with `oxabl rename` in the workspace at `root`, which holds
/// `files`, and gives the files that it holds after it: each is the old one
/// with the name renamed, in its text and in its path.
#[track_caller]
pub fn run(root: &Path, step: &Step, files: &BTreeMap<String, String>) -> BTreeMap<String, String> {
    let text = &files[step.file];
    let at = text.find(step.needle).expect("the needle is in the file") + step.needle.len();
    let at = at - step.old.len();
    let line = text[..at].matches('\n').count() + 1;
    let column = at - text[..at].rfind('\n').map_or(0, |end| end + 1) + 1;
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args([
            "rename",
            &format!("{}:{line}:{column}", step.file),
            step.new,
        ])
        .current_dir(root)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{} to {}: {}",
        step.old,
        step.new,
        String::from_utf8_lossy(&output.stderr)
    );
    let after: BTreeMap<String, String> = files
        .iter()
        .map(|(path, text)| {
            (
                renamed(path, step.old, step.new),
                renamed(text, step.old, step.new),
            )
        })
        .collect();
    for (path, text) in &after {
        let found =
            fs::read_to_string(root.join(path)).unwrap_or_else(|error| panic!("{path}: {error}"));
        assert_eq!(&found, text, "{} to {}: {path}", step.old, step.new);
    }
    for path in files.keys().filter(|path| !after.contains_key(*path)) {
        assert!(!root.join(path).exists(), "{path} was left behind");
    }
    after
}
