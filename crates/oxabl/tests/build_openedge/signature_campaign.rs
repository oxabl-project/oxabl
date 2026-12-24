//! The mutation campaign of the class signature (`oxabl::build::signature`):
//! whenever an edit of a class keeps its signature, a compile of every other
//! unit of the corpus (`tests/fixtures/signature`) gives r-code equal to the
//! r-code before the edit (`common::openedge::oracle`).
//!
//! One edit in five changes a declaration, also a private one. The signature
//! of such an edit must differ, and the report counts how many of them another
//! unit sees.
//!
//! One AVM process compiles the whole corpus, and the r-code of a unit can
//! depend on what that process compiled before it (a generic type that an
//! unrelated class declares is enough). So a unit that differs is compiled
//! again alone, on both sides, and only then is it a counterexample.
//!
//! `OXABL_SIGNATURE_EDITS` is the number of edits that must keep the signature
//! and compile (100; the proof in `compile-key.md` needs at least 1000),
//! `OXABL_SIGNATURE_SEED` chooses the edits (1) and
//! `OXABL_SIGNATURE_SLOTS` is the number of compiler sessions at once (2).
//! Edit `n` of a seed is the same in every run.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

use oxabl::build::signature::{NoSignature, signature};
use oxabl_analyze::{PreprocessMode, expand_source_tracking};
use oxabl_common::FileId;
use oxabl_pipeline::ExpandedUnit;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig};

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, compile_workspace};
use crate::common::openedge::oracle::{Oracle, Verdict};
use crate::setup;

/// Every unit, each class before the units that use it.
pub(super) const UNITS: [&str; 15] = [
    "pkg/IShape.cls",
    "pkg/Colour.cls",
    "pkg/Style.cls",
    "pkg/Words.cls",
    "pkg/Base.cls",
    "pkg/Mid.cls",
    "pkg/Leaf.cls",
    "pkg/Store.cls",
    "pkg/Top.cls",
    "app/Square.cls",
    "app/Client.cls",
    "use-tree.p",
    "use-iface.p",
    "use-enum.p",
    "use-store.p",
];
const INCLUDE: &str = "pkg/leaf-members.i";

/// The files an edit changes, each with the class unit that holds its text,
/// and how often an edit takes it: most where a class has the most members.
const TARGETS: [(&str, &str, usize); 12] = [
    ("pkg/IShape.cls", "pkg/IShape.cls", 1),
    ("pkg/Colour.cls", "pkg/Colour.cls", 1),
    ("pkg/Style.cls", "pkg/Style.cls", 1),
    ("pkg/Words.cls", "pkg/Words.cls", 2),
    ("pkg/Base.cls", "pkg/Base.cls", 5),
    ("pkg/Mid.cls", "pkg/Mid.cls", 4),
    ("pkg/Leaf.cls", "pkg/Leaf.cls", 4),
    (INCLUDE, "pkg/Leaf.cls", 2),
    ("pkg/Store.cls", "pkg/Store.cls", 4),
    ("pkg/Top.cls", "pkg/Top.cls", 2),
    ("app/Square.cls", "app/Square.cls", 1),
    ("app/Client.cls", "app/Client.cls", 2),
];

/// Statements for a body, `#` standing for a number that no other one has.
const STATEMENTS: [&str; 23] = [
    "DEFINE VARIABLE v# AS INTEGER NO-UNDO. v# = #.",
    "DEFINE VARIABLE c# AS CHARACTER NO-UNDO. c# = SUBSTITUTE(\"&1\", #).",
    "MESSAGE \"m#\".",
    "DO ON ERROR UNDO, THROW: MESSAGE #. END.",
    "FOR EACH _field NO-LOCK: LEAVE. END.",
    "DO TRANSACTION: FIND FIRST _file EXCLUSIVE-LOCK NO-ERROR. END.",
    "DEFINE BUFFER b# FOR _file. FIND FIRST b# NO-LOCK NO-ERROR.",
    "DEFINE VARIABLE s# AS pkg.Store NO-UNDO. s# = NEW pkg.Store(). s#:Put(#).",
    "DEFINE VARIABLE t# AS pkg.Top NO-UNDO. t# = NEW pkg.Top().",
    "MESSAGE pkg.Colour:Green pkg.Style:Bold.",
    "OUTPUT TO VALUE(\"x#\"). OUTPUT CLOSE.",
    "DEFINE VARIABLE d# AS DECIMAL NO-UNDO. DISPLAY d# WITH FRAME f#.",
    "RUN missing#.p NO-ERROR.",
    "PUBLISH \"e#\".",
    "DO: UNDO, THROW NEW Progress.Lang.AppError(\"x\", #). CATCH e# AS Progress.Lang.Error: MESSAGE e#:GetMessage(1). END CATCH. FINALLY: MESSAGE #. END FINALLY. END.",
    "blk#: DO WHILE FALSE: LEAVE blk#. END.",
    "DEFINE VARIABLE m# AS MEMPTR NO-UNDO. SET-SIZE(m#) = 8.",
    "PROCESS EVENTS.",
    "DEFINE VARIABLE h# AS HANDLE NO-UNDO. CREATE QUERY h#. DELETE OBJECT h#.",
    "DEFINE QUERY q# FOR _file. OPEN QUERY q# FOR EACH _file NO-LOCK.",
    "IF TRUE THEN MESSAGE \"a#\". ELSE MESSAGE \"b#\".",
    "ASSIGN SESSION:DATE-FORMAT = SESSION:DATE-FORMAT.",
    "DEFINE VARIABLE w# AS pkg.Words NO-UNDO. w# = NEW pkg.Words(). w#:method = w#:private + STRING(w#:constructor + pkg.Words:abstract). w#:Keep().",
];

/// Statements for a body of one class that name its private members, or members
/// that only an instance has.
fn own_statements(file: &str, instance: bool) -> &'static [&'static str] {
    match (file, instance) {
        ("pkg/Base.cls", true) => &[
            "secret = secret + #.",
            "spare = \"s#\".",
            "idle = TODAY.",
            "Own = #.",
            "FOR EACH ttTrace: END.",
            "CREATE ttNode. ttNode.nodeId = #.",
            "THIS-OBJECT:Heading = \"h#\".",
        ],
        ("pkg/Base.cls", false) => &["Made = Made + #."],
        ("pkg/Mid.cls", true) => &["cached = #.", "secret = \"s#\".", "Grow(#)."],
        ("pkg/Leaf.cls" | INCLUDE, true) => &["scratch = #.", "Mark = \"m#\".", "Weight = #."],
        ("pkg/Store.cls", true) => &["latest = \"#\".", "CREATE ttCache.", "Slots[1] = \"#\"."],
        ("pkg/Store.cls", false) => &["hits = #."],
        _ => &[],
    }
}

/// Names for a new private member. Most of them are names that other units
/// use, so that a private member which hides one of those is found.
const NAMES: [&str; 20] = [
    "Store", "pkg", "Caption", "depth", "Grow", "extra", "text1", "num", "total", "oTop", "Move",
    "Area", "Sides", "Colour", "Top", "Leaf", "Mark", "Main", "Keep", "moment",
];
const TYPES: [&str; 11] = [
    "INTEGER",
    "CHARACTER",
    "LONGCHAR",
    "DATE",
    "HANDLE",
    "pkg.Store",
    "pkg.Top",
    "pkg.IShape",
    "DECIMAL EXTENT 2",
    "Progress.Lang.Object",
    "Progress.Collections.IList<Progress.Lang.Object>",
];
/// Names for a new private method: the names of public methods, which it may
/// overload.
const METHODS: [&str; 12] = [
    "Move", "Scale", "Put", "Grow", "Describe", "HowMany", "Area", "Draw", "Stamp", "Corners",
    "Hits", "fresh",
];
const PARAMETERS: [&str; 7] = [
    "INTEGER",
    "INT64",
    "DECIMAL",
    "CHARACTER",
    "DATE",
    "DATETIME",
    "LONGCHAR",
];

/// A text of one file and another one that a user of the class may see.
const REPLACEMENTS: &[(&str, &str, &str)] = &[
    ("pkg/IShape.cls", "FIELD px AS INTEGER", "FIELD px AS INT64"),
    ("pkg/IShape.cls", "what AS CHARACTER", "what AS LONGCHAR"),
    ("pkg/Colour.cls", "Green = 5", "Green = 6"),
    ("pkg/Colour.cls", "Blue.", "Blue Black."),
    ("pkg/Style.cls", "Under.", "Under Strike."),
    (
        "pkg/Base.cls",
        "VARIABLE depth AS INTEGER",
        "VARIABLE depth AS INT64",
    ),
    ("pkg/Base.cls", "INITIAL \"base\"", "INITIAL \"bass\""),
    ("pkg/Base.cls", "FORMAT \"x(20)\"", "FORMAT \"x(21)\""),
    (
        "pkg/Base.cls",
        "FIELD nodeId AS INTEGER",
        "FIELD nodeId AS INT64",
    ),
    ("pkg/Base.cls", "IS PRIMARY UNIQUE", "IS PRIMARY"),
    (
        "pkg/Base.cls",
        "INPUT steps AS INTEGER):",
        "INPUT steps AS INT64):",
    ),
    (
        "pkg/Base.cls",
        "VOID (INPUT steps AS INTEGER)",
        "VOID (INPUT steps AS DECIMAL)",
    ),
    (
        "pkg/Base.cls",
        "PROTECTED CHARACTER Describe",
        "PUBLIC CHARACTER Describe",
    ),
    ("pkg/Base.cls", "INITIAL 4 GET.", "INITIAL 5 GET."),
    ("pkg/Base.cls", "PROTECTED Base()", "PUBLIC Base()"),
    (
        "pkg/Base.cls",
        "VARIABLE Made AS INTEGER",
        "VARIABLE Made AS INT64",
    ),
    (
        "pkg/Base.cls",
        "INPUT factor AS INT64",
        "INPUT factor AS INTEGER",
    ),
    ("pkg/Mid.cls", "INITIAL 2 GET", "INITIAL 3 GET"),
    ("pkg/Mid.cls", "PRIVATE SET", "SET"),
    (
        "pkg/Mid.cls",
        "INPUT factor AS DECIMAL",
        "INPUT factor AS INTEGER",
    ),
    (
        "pkg/Mid.cls",
        "PROTECTED INTEGER Grow",
        "PUBLIC INTEGER Grow",
    ),
    ("pkg/Leaf.cls", "INITIAL 4 GET", "INITIAL 6 GET"),
    ("pkg/Leaf.cls", "PUBLIC VOID Draw", "PROTECTED VOID Draw"),
    (
        INCLUDE,
        "PROPERTY Mark AS CHARACTER",
        "PROPERTY Mark AS LONGCHAR",
    ),
    ("pkg/Store.cls", "INITIAL 10", "INITIAL 11"),
    ("pkg/Store.cls", "EXTENT 3", "EXTENT 4"),
    (
        "pkg/Store.cls",
        "INPUT num AS INT64",
        "INPUT num AS DECIMAL",
    ),
    (
        "pkg/Store.cls",
        "FIELD num AS INTEGER",
        "FIELD num AS INT64",
    ),
    ("app/Square.cls", "INITIAL 4 GET", "INITIAL 5 GET"),
    (
        "app/Client.cls",
        "PROPERTY Keep AS Store",
        "PROPERTY Keep AS pkg.Top",
    ),
];

/// SplitMix64: the edits of a seed are the same on every machine.
pub(super) struct Random(pub(super) u64);

impl Random {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut mixed = self.0;
        mixed = (mixed ^ (mixed >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        mixed = (mixed ^ (mixed >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        mixed ^ (mixed >> 31)
    }

    pub(super) fn below(&mut self, limit: usize) -> usize {
        assert!(limit > 0);
        (self.next() % limit as u64) as usize
    }

    fn pick<'a, T>(&mut self, items: &'a [T]) -> &'a T {
        &items[self.below(items.len())]
    }
}

pub(super) struct Edit {
    pub(super) file: &'static str,
    pub(super) class: &'static str,
    pub(super) text: String,
    pub(super) operations: Vec<&'static str>,
    /// It changes a declaration, so the signature must differ.
    pub(super) changes: bool,
}

/// The lines of `lines` that hold `marker`.
fn marked(lines: &[String], marker: &str) -> Vec<usize> {
    (0..lines.len())
        .filter(|&line| lines[line].contains(marker))
        .collect()
}

/// One edit that keeps the declarations of a class, or `None` where the file
/// has no place for it.
fn keeping(
    random: &mut Random,
    file: &str,
    lines: &mut Vec<String>,
    number: usize,
) -> Option<&'static str> {
    let fill = |text: &str| text.replace('#', &number.to_string());
    match random.below(9) {
        0..=4 => {
            let bodies = marked(lines, "/*@B*/");
            let mut places: Vec<(usize, bool)> = bodies.iter().map(|&line| (line, true)).collect();
            places.extend(
                marked(lines, "/*@S*/")
                    .into_iter()
                    .map(|line| (line, false)),
            );
            if places.is_empty() {
                return None;
            }
            let (line, instance) = *random.pick(&places);
            let own = own_statements(file, instance);
            let statement = if !own.is_empty() && random.below(3) == 0 {
                random.pick(own)
            } else if instance && random.below(20) == 0 {
                "MESSAGE THIS-OBJECT:ToString()."
            } else {
                random.pick(&STATEMENTS)
            };
            lines.insert(line, fill(statement));
            Some("body statement")
        }
        5 => {
            let droppable = marked(lines, "/*@D*/");
            if droppable.is_empty() {
                return None;
            }
            let line = *random.pick(&droppable);
            if random.below(2) == 0 {
                lines.remove(line);
                Some("body statement removed")
            } else {
                let copy = lines[line].clone();
                lines.insert(line, copy);
                Some("body statement repeated")
            }
        }
        6..=7 => {
            let at = random.below(lines.len() + 1);
            let comment =
                random.pick(&["\n\n", "// note #", "/* note # */", "/* two\n   lines */"]);
            lines.insert(at, fill(comment));
            Some("comment or blank lines")
        }
        _ => {
            let at = random.below(lines.len() - 1);
            if random.below(2) == 0 {
                lines[at] = format!("\t  {}", lines[at].trim_start());
                Some("indentation")
            } else if lines[at].contains("//") {
                None
            } else {
                let next = lines.remove(at + 1);
                lines[at] = format!("{} {}", lines[at], next.trim_start());
                Some("lines joined")
            }
        }
    }
}

/// One edit of the private variables and properties of a class.
fn private_member(
    random: &mut Random,
    file: &str,
    lines: &mut Vec<String>,
    number: usize,
) -> Option<&'static str> {
    match random.below(4) {
        0 => {
            let members = marked(lines, "/*@M*/");
            if members.is_empty() || file == "pkg/IShape.cls" {
                return None;
            }
            let line = *random.pick(&members);
            let name = match random.below(2) {
                0 => format!("own{number}"),
                _ => (*random.pick(&NAMES)).to_string(),
            };
            let type_ = random.pick(&TYPES);
            let one = type_.split_once(" EXTENT").map_or(*type_, |(one, _)| one);
            let is_static = if random.below(4) == 0 { " STATIC" } else { "" };
            let (what, text) = match random.below(3) {
                0 => (
                    "private variable added",
                    format!("DEFINE PRIVATE{is_static} VARIABLE {name} AS {type_} NO-UNDO."),
                ),
                1 => (
                    "private property added",
                    format!("DEFINE PRIVATE{is_static} PROPERTY {name} AS {one} NO-UNDO GET. SET."),
                ),
                _ => (
                    "private VAR statement added",
                    format!("VAR PRIVATE {one} {name}, {name}Too."),
                ),
            };
            lines.insert(line, text);
            Some(what)
        }
        1 => {
            let private = marked(lines, "/*@PV*/");
            if private.is_empty() {
                return None;
            }
            lines.remove(*random.pick(&private));
            Some("private member removed")
        }
        2 => {
            let private = marked(lines, "VARIABLE ")
                .into_iter()
                .filter(|&line| lines[line].contains("/*@PV*/"))
                .collect::<Vec<_>>();
            if private.is_empty() {
                return None;
            }
            let line = *random.pick(&private);
            let (head, tail) = lines[line].split_once(" AS ")?;
            let (old, tail) = tail.split_at(tail.find(" NO-UNDO")?);
            let types: Vec<_> = TYPES.iter().filter(|&&type_| type_ != old).collect();
            lines[line] = format!("{head} AS {}{tail}", random.pick(&types));
            Some("private type changed")
        }
        _ => {
            let private = marked(lines, "/*@PV*/");
            if private.len() < 2 {
                return None;
            }
            let one = random.below(private.len() - 1);
            lines.swap(private[one], private[one + 1]);
            Some("private members reordered")
        }
    }
}

/// One edit of a declaration.
fn changing(
    random: &mut Random,
    file: &str,
    lines: &mut Vec<String>,
    number: usize,
) -> Option<&'static str> {
    let members = marked(lines, "/*@M*/");
    match random.below(6) {
        0 => {
            let replacements: Vec<_> = REPLACEMENTS.iter().filter(|(of, ..)| *of == file).collect();
            if replacements.is_empty() {
                return None;
            }
            let (_, from, to) = **random.pick(&replacements);
            let line = *marked(lines, from).first()?;
            lines[line] = lines[line].replacen(from, to, 1);
            Some("declaration changed")
        }
        1 => {
            if members.is_empty() || file == "pkg/IShape.cls" {
                return None;
            }
            let line = *random.pick(&members);
            let access = random.pick(&["PUBLIC", "PROTECTED"]);
            let text = match random.below(3) {
                0 => format!("METHOD {access} VOID Added{number}(): END METHOD."),
                1 => format!("DEFINE {access} VARIABLE added{number} AS INTEGER NO-UNDO."),
                _ => format!("DEFINE {access} PROPERTY added{number} AS DATE NO-UNDO GET. SET."),
            };
            lines.insert(line, text);
            Some("visible member added")
        }
        2 => {
            if members.is_empty() || file == "pkg/IShape.cls" {
                return None;
            }
            let line = *random.pick(&members);
            let mut name = (*random.pick(&METHODS)).to_string();
            if name == "fresh" {
                name = format!("fresh{number}");
            }
            let is_static = if random.below(4) == 0 { " STATIC" } else { "" };
            let type_ = random.pick(&PARAMETERS);
            lines.insert(
                line,
                format!("METHOD PRIVATE{is_static} VOID {name}(INPUT x AS {type_}): END METHOD."),
            );
            Some("private method added")
        }
        _ => private_member(random, file, lines, number),
    }
}

/// Edit `index` of `seed`: one edit in five changes a declaration, the others
/// are up to three edits that keep them all.
pub(super) fn edit(seed: u64, index: usize, sources: &BTreeMap<String, String>) -> Option<Edit> {
    let mut random = Random(seed ^ (index as u64).wrapping_mul(0xd6e8_feb8_6659_fd93));
    let mut ticket = random.below(TARGETS.iter().map(|&(.., weight)| weight).sum());
    let &(file, class, _) = TARGETS
        .iter()
        .find(|&&(.., weight)| match ticket.checked_sub(weight) {
            None => true,
            Some(rest) => {
                ticket = rest;
                false
            }
        })
        .expect("a ticket below the sum of the weights");
    let mut lines: Vec<String> = sources[file].lines().map(String::from).collect();
    let mut operations = Vec::new();
    let changes = index % 5 == 4;
    let wanted = if changes { 1 } else { 1 + random.below(3) };
    for attempt in 0..20 {
        if operations.len() == wanted {
            break;
        }
        let number = index * 100 + attempt;
        operations.extend(match changes {
            true => changing(&mut random, file, &mut lines, number),
            false => keeping(&mut random, file, &mut lines, number),
        });
    }
    let text = lines.join("\n") + "\n";
    (text != sources[file]).then_some(Edit {
        file,
        class,
        text,
        operations,
        changes,
    })
}

fn signature_of(sources: &BTreeMap<String, String>, class: &str) -> Result<String, NoSignature> {
    let root = PathBuf::from("/w");
    let mut fs = InMemoryFileSystem::new();
    for (name, text) in sources {
        fs.insert(root.join(name), text.as_str());
    }
    let expanded = expand_source_tracking(
        FileId::new(0),
        Some(class),
        &sources[class],
        &fs,
        &[root],
        &PreprocessorConfig::default(),
        PreprocessMode::TrackBranches,
    )
    .expect("the corpus expands");
    let unit = ExpandedUnit::parse(Arc::new(expanded));
    signature(&unit).map(|signature| signature.text().to_owned())
}

pub(super) fn corpus() -> BTreeMap<String, String> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/signature");
    UNITS
        .iter()
        .chain([&INCLUDE])
        .map(|name| {
            let text = std::fs::read_to_string(root.join(name)).unwrap();
            (name.to_string(), text.replace("\r\n", "\n"))
        })
        .collect()
}

/// The r-code and the message of each unit, from one AVM process. A unit that
/// does not compile has no r-code.
struct Build {
    rcode: BTreeMap<&'static str, Vec<u8>>,
    errors: BTreeMap<String, String>,
}

/// Compiles [`UNITS`] in order, with the r-code of the classes before a unit on
/// its PROPATH.
fn compile_units(
    target: &Target,
    workspace: &Compile,
    sources: &BTreeMap<String, String>,
) -> Build {
    for (name, text) in sources {
        workspace.write(&format!("src/{name}"), text);
    }
    let out = workspace.path("out");
    let _ = std::fs::remove_dir_all(&out);
    std::fs::create_dir_all(out.join("pkg")).unwrap();
    std::fs::create_dir_all(out.join("app")).unwrap();
    let root = &workspace.worker;
    let compiles: String = UNITS
        .iter()
        .map(|unit| {
            format!(
                "COMPILE VALUE(\"{unit}\") SAVE INTO VALUE(\"{root}/out\") NO-ERROR.\nIF COMPILER:ERROR THEN PUT UNFORMATTED \"FAILED|{unit}|\" COMPILER:GET-MESSAGE(1) SKIP.\n"
            )
        })
        .collect();
    let printed = workspace.run_program(
        target,
        &format!("PROPATH = \"{root}/out,{root}/src,\" + PROPATH.\n{compiles}PUT UNFORMATTED \"COMPILED ALL\" SKIP.\n"),
    );
    assert!(printed.contains("COMPILED ALL"), "{printed}");
    let errors = printed
        .lines()
        .filter_map(|line| line.strip_prefix("FAILED|"))
        .filter_map(|line| line.split_once('|'))
        .map(|(unit, message)| (unit.to_string(), message.to_string()))
        .collect();
    let rcode = UNITS
        .iter()
        .filter_map(|&unit| {
            let (stem, _) = unit.rsplit_once('.').unwrap();
            let bytes = std::fs::read(out.join(format!("{stem}.r"))).ok()?;
            Some((unit, bytes))
        })
        .collect();
    Build { rcode, errors }
}

/// Compiles `unit` alone in a new AVM process, over the sources and the class
/// r-code that the last [`compile_units`] left.
fn compile_alone(target: &Target, workspace: &Compile, unit: &str) -> Option<Vec<u8>> {
    let (stem, _) = unit.rsplit_once('.').unwrap();
    let file = workspace.path(&format!("out/{stem}.r"));
    let _ = std::fs::remove_file(&file);
    let root = &workspace.worker;
    let printed = workspace.run_program(
        target,
        &format!(
            "PROPATH = \"{root}/out,{root}/src,\" + PROPATH.\nCOMPILE VALUE(\"{unit}\") SAVE INTO VALUE(\"{root}/out\") NO-ERROR.\nPUT UNFORMATTED \"COMPILED ALL\" SKIP.\n"
        ),
    );
    assert!(printed.contains("COMPILED ALL"), "{printed}");
    std::fs::read(file).ok()
}

/// The oracle of `unit` compiled alone, on the unedited corpus.
fn alone_oracle(
    target: &Target,
    workspace: &Compile,
    sources: &BTreeMap<String, String>,
    unit: &str,
) -> Oracle {
    compile_units(target, workspace, sources);
    let samples: Vec<Vec<u8>> = (0..3)
        .map(|_| compile_alone(target, workspace, unit).expect("the unit compiles alone"))
        .collect();
    let samples: Vec<&[u8]> = samples.iter().map(Vec::as_slice).collect();
    Oracle::new(&samples).expect("a comparable baseline")
}

#[derive(Default)]
struct Tally {
    /// Edits that keep the signature and compile: what the campaign counts.
    kept: usize,
    /// Those edits, by the operations they made.
    operations: BTreeMap<&'static str, usize>,
    /// Those edits, by the file they changed.
    files: BTreeMap<&'static str, usize>,
    invalid: usize,
    /// Differences that only the compile history of the process made.
    history: usize,
    /// The edits that change the signature, by operation: how many, and how
    /// many of them another unit sees.
    changed: BTreeMap<&'static str, (usize, usize)>,
    counterexamples: Vec<String>,
    /// Edits whose signature is not what their operations say.
    mismatches: Vec<String>,
}

impl Tally {
    /// Records how the other units answer an edit whose class compiles.
    fn record(&mut self, edit: &Edit, index: usize, keeps: bool, others: &[String]) {
        if !keeps {
            for operation in &edit.operations {
                let (all, seen) = self.changed.entry(operation).or_default();
                *all += 1;
                *seen += usize::from(!others.is_empty());
            }
            return;
        }
        self.kept += 1;
        *self.files.entry(edit.file).or_default() += 1;
        for operation in &edit.operations {
            *self.operations.entry(operation).or_default() += 1;
        }
        if !others.is_empty() {
            self.counterexamples.push(format!(
                "edit {index}, {} {:?}: {others:?}\n{}",
                edit.file, edit.operations, edit.text
            ));
        }
        if self.kept.is_multiple_of(100) {
            eprintln!("{} edits that keep the signature", self.kept);
        }
    }
}

/// One compiler session with its unedited r-code.
struct Slot<'a> {
    target: &'a Target,
    sources: &'a BTreeMap<String, String>,
    workspace: Compile,
    oracles: BTreeMap<&'static str, Oracle>,
    alone: BTreeMap<&'static str, Oracle>,
}

impl<'a> Slot<'a> {
    fn new(target: &'a Target, sources: &'a BTreeMap<String, String>) -> Slot<'a> {
        let workspace = compile_workspace(target);
        let builds: Vec<Build> = (0..3)
            .map(|_| compile_units(target, &workspace, sources))
            .collect();
        let oracles = UNITS
            .iter()
            .map(|&unit| {
                let samples: Vec<&[u8]> = builds
                    .iter()
                    .map(|build| {
                        let bytes = build.rcode.get(unit);
                        bytes.unwrap_or_else(|| panic!("{unit}: {:?}", build.errors))
                    })
                    .map(Vec::as_slice)
                    .collect();
                (unit, Oracle::new(&samples).expect("a comparable baseline"))
            })
            .collect();
        Slot {
            target,
            sources,
            workspace,
            oracles,
            alone: BTreeMap::new(),
        }
    }

    /// The units other than `class` that do not compile or differ, and how many
    /// differed in the whole corpus only.
    fn differing(&mut self, class: &str, build: &Build) -> (Vec<String>, usize) {
        let mut found = Vec::new();
        let mut suspects = Vec::new();
        for &unit in UNITS.iter().filter(|&&unit| unit != class) {
            match build.rcode.get(unit) {
                None => found.push(format!(
                    "{unit} does not compile: {}",
                    build.errors.get(unit).map_or("no message", String::as_str)
                )),
                Some(bytes) => {
                    if self.oracles[unit].verdict(bytes) != Verdict::Equal {
                        suspects.push(unit);
                    }
                }
            }
        }
        // The r-code of the edited build is still there for each of these.
        let alone: Vec<_> = suspects
            .iter()
            .map(|&unit| compile_alone(self.target, &self.workspace, unit))
            .collect();
        let mut history = 0;
        for (unit, bytes) in suspects.into_iter().zip(alone) {
            let oracle = self
                .alone
                .entry(unit)
                .or_insert_with(|| alone_oracle(self.target, &self.workspace, self.sources, unit));
            match bytes.map(|bytes| oracle.verdict(&bytes)) {
                Some(Verdict::Equal) => history += 1,
                verdict => found.push(format!("{unit}: {verdict:?}")),
            }
        }
        (found, history)
    }
}

pub(super) fn number(name: &str, default: u64) -> u64 {
    std::env::var(name).map_or(default, |value| {
        value.parse().unwrap_or_else(|_| panic!("{name}={value}"))
    })
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn an_edit_that_keeps_the_signature_keeps_the_rcode_of_every_other_unit() {
    let target = setup();
    let seed = number("OXABL_SIGNATURE_SEED", 1);
    let edits = number("OXABL_SIGNATURE_EDITS", 100) as usize;
    let slots = number("OXABL_SIGNATURE_SLOTS", 2) as usize;
    let sources = corpus();
    let signatures: BTreeMap<&str, String> = TARGETS
        .iter()
        .map(|&(_, class, _)| {
            let signature = signature_of(&sources, class);
            (
                class,
                signature.unwrap_or_else(|why| panic!("{class}: {why:?}")),
            )
        })
        .collect();

    let next = AtomicUsize::new(0);
    let tally = Mutex::new(Tally::default());
    // A broken extractor or generator must not run without an end.
    let limit = edits * 5 + 100;
    std::thread::scope(|scope| {
        for _ in 0..slots {
            scope.spawn(|| {
                let mut slot = Slot::new(&target, &sources);
                loop {
                    let index = next.fetch_add(1, Ordering::Relaxed);
                    {
                        let tally = tally.lock().unwrap();
                        let failures = tally.counterexamples.len() + tally.mismatches.len();
                        if tally.kept >= edits || failures >= 5 || index >= limit {
                            break;
                        }
                    }
                    let Some(edit) = edit(seed, index, &sources) else {
                        continue;
                    };
                    let mut edited = sources.clone();
                    edited.insert(edit.file.to_string(), edit.text.clone());
                    let after = signature_of(&edited, edit.class);
                    let keeps = after.as_ref() == Ok(&signatures[edit.class]);
                    let build = compile_units(&target, &slot.workspace, &edited);
                    // An edit that the compiler refuses may be refused by the
                    // extractor too.
                    if keeps == edit.changes && build.rcode.contains_key(edit.class) {
                        tally.lock().unwrap().mismatches.push(format!(
                            "edit {index}, {} {:?}: {after:?}\n{}",
                            edit.file, edit.operations, edit.text
                        ));
                    }
                    if !build.rcode.contains_key(edit.class) {
                        tally.lock().unwrap().invalid += 1;
                        continue;
                    }
                    let (others, history) = slot.differing(edit.class, &build);
                    let mut tally = tally.lock().unwrap();
                    tally.history += history;
                    tally.record(&edit, index, keeps, &others);
                }
            });
        }
    });

    let tally = tally.into_inner().unwrap();
    let (changed, seen) = tally
        .changed
        .values()
        .fold((0, 0), |(all, seen), one| (all + one.0, seen + one.1));
    eprintln!(
        "EVIDENCE signature seed {seed}: {} edits keep the signature and compile, {} change it ({} of them change another unit), {} do not compile, {} differences from the compile history alone, {} counterexamples, {} mismatches",
        tally.kept,
        changed,
        seen,
        tally.invalid,
        tally.history,
        tally.counterexamples.len(),
        tally.mismatches.len()
    );
    eprintln!("EVIDENCE operations: {:?}", tally.operations);
    eprintln!("EVIDENCE files: {:?}", tally.files);
    eprintln!("EVIDENCE changes (edits, seen): {:?}", tally.changed);
    assert!(
        tally.counterexamples.is_empty() && tally.mismatches.is_empty(),
        "counterexamples:\n{}\nmismatches:\n{}",
        tally.counterexamples.join("\n"),
        tally.mismatches.join("\n")
    );
    assert!(tally.kept >= edits, "only {} edits", tally.kept);
    // The oracle and the generator can see a change.
    assert!(seen > 0 || changed == 0);
}
