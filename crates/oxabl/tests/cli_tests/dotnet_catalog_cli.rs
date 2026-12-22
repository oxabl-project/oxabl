//! `oxabl dotnet-catalog` and the `[dotnet]` table through the built binary:
//! a catalog is written from synthetic assemblies (`.dll` files that the
//! builder of `oxabl_dotnet` writes in memory, with no .NET toolchain) and an
//! `assemblies.xml`, and `oxabl check` then uses it. Both acceptance criteria
//! of the .NET catalog are here: with a catalog a .NET class resolves and a
//! member it lacks is reported, and without one no .NET name is reported.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use oxabl_dotnet::synth::{
    AssemblySpec, EventSpec, MethodSpec, ParamSpec, PropertySpec, SigType, TypeSpec, build,
};
use serde_json::Value;
use tempfile::TempDir;

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

fn run(command: &mut Command) -> Run {
    let out = command.output().unwrap();
    Run {
        code: out.status.code(),
        stdout: String::from_utf8_lossy(&out.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&out.stderr).into_owned(),
    }
}

fn write(path: &Path, bytes: &[u8]) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, bytes).unwrap();
}

/// `System.Object` and `System.String` in a core assembly.
fn core_library() -> Vec<u8> {
    let object = TypeSpec::class("System", "Object").with_method(MethodSpec::new(
        "ToString",
        SigType::Str,
        vec![],
    ));
    let object = TypeSpec {
        extends: None,
        ..object
    };
    let string = TypeSpec::class("System", "String").with_method(
        MethodSpec::new(
            "IsNullOrEmpty",
            SigType::Bool,
            vec![ParamSpec::new("value", SigType::Str)],
        )
        .static_method(),
    );
    build(&AssemblySpec::new("mscorlib", vec![object, string])).bytes
}

/// `Demo.UI.Widget : System.Object` and `Demo.UI.Gadget : Demo.UI.Widget`.
fn controls_library() -> Vec<u8> {
    let widget = TypeSpec::class("Demo.UI", "Widget")
        .with_method(MethodSpec::constructor(vec![]))
        .with_method(MethodSpec::new("Show", SigType::Void, vec![]))
        .with_property(PropertySpec::new("Text", SigType::Str, true, true))
        .with_property(PropertySpec::new(
            "Owner",
            SigType::class("Demo.UI.Widget"),
            true,
            false,
        ))
        .with_event(EventSpec::new("Clicked", SigType::class("System.Object")));
    let gadget = TypeSpec::class("Demo.UI", "Gadget")
        .extending(SigType::class("Demo.UI.Widget"))
        .with_method(MethodSpec::constructor(vec![]))
        .with_method(MethodSpec::new(
            "Spin",
            SigType::Int32,
            vec![ParamSpec::new("turns", SigType::Int32)],
        ));
    build(&AssemblySpec::new("Demo.Controls", vec![widget, gadget])).bytes
}

const ASSEMBLIES_XML: &str = r#"<?xml version="1.0" encoding="UTF-8" standalone="no"?>
<references>
  <assembly name="mscorlib, Version=4.0.0.0, Culture=neutral, PublicKeyToken=b77a5c561934e089"/>
  <assembly name="Demo.Controls"/>
  <assembly name="Not.Installed"/>
</references>
"#;

/// A project with the assemblies, `assemblies.xml` and `oxabl.toml` of
/// `[dotnet]`, and a source file that uses the classes.
struct Project {
    dir: TempDir,
}

impl Project {
    fn new(source: &str) -> Project {
        let dir = TempDir::new().unwrap();
        let root = dir.path();
        write(&root.join("assemblies/mscorlib.dll"), &core_library());
        write(
            &root.join("assemblies/Demo.Controls.dll"),
            &controls_library(),
        );
        write(&root.join("assemblies.xml"), ASSEMBLIES_XML.as_bytes());
        write(
            &root.join("oxabl.toml"),
            b"[workspace]\nname = \"demo\"\n\n[workspace.sources]\ninclude_paths = [\"src\"]\n\n[dotnet]\ncatalog = \".oxabl/dotnet-catalog.json\"\nassemblies = \"assemblies.xml\"\nassembly_dirs = [\"assemblies\"]\n",
        );
        write(&root.join("src/main.p"), source.as_bytes());
        Project { dir }
    }

    fn root(&self) -> &Path {
        self.dir.path()
    }

    fn catalog_path(&self) -> PathBuf {
        self.root().join(".oxabl/dotnet-catalog.json")
    }

    fn generate(&self) -> Run {
        run(oxabl().args(["dotnet-catalog", "--root"]).arg(self.root()))
    }

    /// The `(code, message)` of every finding `oxabl check` reports for the
    /// source file, after the run it was given.
    fn findings(&self) -> (Run, Vec<(String, String)>) {
        let result = run(oxabl()
            .args(["check", "--no-format", "--json"])
            .arg(self.root().join("src/main.p")));
        let report: Value = serde_json::from_str(&result.stdout)
            .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{}", result.stdout));
        let found = report["diagnostics"]
            .as_array()
            .expect("diagnostics array")
            .iter()
            .map(|d| {
                (
                    d["code"].as_str().unwrap().to_string(),
                    d["message"].as_str().unwrap().to_string(),
                )
            })
            .collect();
        (result, found)
    }
}

const SOURCE: &str = "USING Demo.UI.*.
DEFINE VARIABLE oGadget AS Demo.UI.Gadget NO-UNDO.
DEFINE VARIABLE oWidget AS Widget NO-UNDO.
oGadget = NEW Demo.UI.Gadget().
oWidget = NEW Widget().
oGadget:Text = \"hi\".
oGadget:Show().
MESSAGE oGadget:Spin(3) oGadget:Owner:Text System.String:IsNullOrEmpty(\"x\").
oGadget:Clicked:Subscribe(\"OnClick\").
oGadget:Missing().
";

fn codes(found: &[(String, String)]) -> Vec<&str> {
    found.iter().map(|(code, _)| code.as_str()).collect()
}

#[test]
fn a_catalog_is_written_from_the_references_of_assemblies_xml() {
    let project = Project::new(SOURCE);
    let result = project.generate();
    assert_eq!(result.code, Some(0), "stderr:\n{}", result.stderr);
    assert!(
        result.stderr.contains("`Not.Installed` was not found"),
        "{}",
        result.stderr
    );
    assert!(
        result.stderr.contains("types from 2 assemblies"),
        "{}",
        result.stderr
    );
    let text = fs::read_to_string(project.catalog_path()).unwrap();
    let catalog: Value = serde_json::from_str(&text).unwrap();
    assert_eq!(catalog["version"], 1);
    assert_eq!(
        catalog["assemblies"],
        serde_json::json!(["Demo.Controls", "mscorlib"])
    );
    let names: Vec<&str> = catalog["types"]
        .as_array()
        .unwrap()
        .iter()
        .map(|t| t["name"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        [
            "Demo.UI.Gadget",
            "Demo.UI.Widget",
            "System.Object",
            "System.String"
        ]
    );
    let gadget = &catalog["types"][0];
    assert_eq!(gadget["inherits"], "Demo.UI.Widget");
    assert_eq!(gadget["members"][1]["name"], "Spin");
    assert_eq!(gadget["members"][1]["params"][0]["type"], "INTEGER");
}

#[test]
fn the_catalog_is_the_same_bytes_on_every_run_and_every_directory_order() {
    let project = Project::new(SOURCE);
    assert_eq!(project.generate().code, Some(0));
    let first = fs::read(project.catalog_path()).unwrap();
    assert_eq!(project.generate().code, Some(0));
    assert_eq!(fs::read(project.catalog_path()).unwrap(), first);
    let root = project.root();
    let by_flags = |order: [&str; 2]| {
        let mut command = oxabl();
        command.args(["dotnet-catalog", "--output", "-"]);
        for dir in order {
            command.arg("--assembly-dir").arg(root.join(dir));
        }
        write(&root.join("other/Extra.dll"), &core_library_named("Extra"));
        run(&mut command)
    };
    let one = by_flags(["assemblies", "other"]);
    let two = by_flags(["other", "assemblies"]);
    assert_eq!(one.code, Some(0), "{}", one.stderr);
    assert_eq!(one.stdout, two.stdout);
}

/// A copy of the core library under another assembly name, so that two
/// directories both declare `System.Object`.
fn core_library_named(name: &str) -> Vec<u8> {
    let object = TypeSpec {
        extends: None,
        ..TypeSpec::class("System", "Object")
    };
    build(&AssemblySpec::new(name, vec![object])).bytes
}

#[test]
fn flags_without_a_root_write_to_standard_output_or_a_named_file() {
    let project = Project::new(SOURCE);
    let root = project.root();
    let stdout = run(oxabl()
        .args(["dotnet-catalog", "--assemblies"])
        .arg(root.join("assemblies.xml"))
        .arg("--assembly-dir")
        .arg(root.join("assemblies")));
    assert_eq!(stdout.code, Some(0), "{}", stdout.stderr);
    let catalog: Value = serde_json::from_str(&stdout.stdout).unwrap();
    assert_eq!(catalog["types"].as_array().unwrap().len(), 4);
    let target = root.join("nested/out/catalog.json");
    let written = run(oxabl()
        .args(["dotnet-catalog", "-o"])
        .arg(&target)
        .arg("--assembly-dir")
        .arg(root.join("assemblies")));
    assert_eq!(written.code, Some(0), "{}", written.stderr);
    assert!(written.stdout.is_empty());
    assert_eq!(fs::read_to_string(&target).unwrap(), stdout.stdout);
    let leftovers: Vec<_> = fs::read_dir(target.parent().unwrap())
        .unwrap()
        .map(|e| e.unwrap().file_name())
        .collect();
    assert_eq!(leftovers.len(), 1, "no staging file is left: {leftovers:?}");
}

#[test]
fn nothing_to_read_and_nothing_readable_write_nothing() {
    let none = run(oxabl().arg("dotnet-catalog"));
    assert_eq!(none.code, Some(2));
    assert!(none.stderr.contains("nothing to read"), "{}", none.stderr);

    let dir = TempDir::new().unwrap();
    write(&dir.path().join("native.dll"), b"MZ\x90\x00 not managed");
    write(&dir.path().join("empty.dll"), b"");
    let target = dir.path().join("catalog.json");
    write(&target, b"the catalog that was there");
    let result = run(oxabl()
        .args(["dotnet-catalog", "--output"])
        .arg(&target)
        .arg("--assembly-dir")
        .arg(dir.path()));
    assert_eq!(result.code, Some(1), "{}", result.stderr);
    assert!(
        result.stderr.contains("no assembly could be read"),
        "{}",
        result.stderr
    );
    assert!(result.stderr.contains("skipped"), "{}", result.stderr);
    assert_eq!(
        fs::read(&target).unwrap(),
        b"the catalog that was there",
        "an old catalog stays"
    );

    write(&dir.path().join("bad.xml"), b"<nope/>");
    let xml = run(oxabl()
        .args(["dotnet-catalog", "--assemblies"])
        .arg(dir.path().join("bad.xml")));
    assert_eq!(xml.code, Some(2));
    assert!(xml.stderr.contains("assemblies.xml"), "{}", xml.stderr);
}

#[test]
fn check_uses_the_catalog_a_known_class_resolves_and_a_missing_member_is_reported() {
    let project = Project::new(SOURCE);
    assert_eq!(project.generate().code, Some(0));
    let (result, found) = project.findings();
    let unknown: Vec<_> = found.iter().filter(|(code, _)| code == "SEM0004").collect();
    assert_eq!(unknown.len(), 1, "{found:?}\n{}", result.stdout);
    assert!(unknown[0].1.contains("`Missing`") && unknown[0].1.contains("Demo.UI.Gadget"));
    assert!(
        !codes(&found).contains(&"LINT0001"),
        "no undefined symbol: {found:?}"
    );
    assert_eq!(result.code, Some(1), "a finding fails the gate");
}

/// Names of .NET classes that nothing in the project declares: the framework,
/// a control suite, and one class the file imports `FROM ASSEMBLY`.
const NET_NAMES: &str = "USING System.Windows.Forms.*.
USING Infragistics.Win.UltraWinGrid.*.
USING Telerik.WinControls.UI.*.
USING Demo.UI.Gadget FROM ASSEMBLY.
DEFINE VARIABLE oButton AS Button NO-UNDO.
DEFINE VARIABLE oGrid AS UltraGrid NO-UNDO.
DEFINE VARIABLE oRad AS RadGridView NO-UNDO.
DEFINE VARIABLE oGadget AS Gadget NO-UNDO.
oButton = NEW Button().
oGrid = NEW UltraGrid().
oRad = NEW RadGridView().
oGadget = NEW Gadget().
MESSAGE oButton:Text oGrid:Rows oRad:Rows oGadget:Missing() System.String:IsNullOrEmpty(\"x\").
";

#[test]
fn check_without_a_catalog_judges_no_net_name() {
    let project = Project::new(NET_NAMES);
    // The catalog is configured and was never generated: the file is absent.
    let (result, found) = project.findings();
    assert!(
        !codes(&found).contains(&"SEM0004") && !codes(&found).contains(&"LINT0001"),
        "{found:?}"
    );
    assert!(
        result.stderr.contains("dotnet:"),
        "a catalog that cannot be read is a warning: {}",
        result.stderr
    );
    // The same with no `[dotnet]` table at all.
    fs::write(
        project.root().join("oxabl.toml"),
        "[workspace]\nname = \"demo\"\n\n[workspace.sources]\ninclude_paths = [\"src\"]\n",
    )
    .unwrap();
    let (_, found) = project.findings();
    assert!(
        !codes(&found).contains(&"SEM0004") && !codes(&found).contains(&"LINT0001"),
        "{found:?}"
    );
}

#[test]
fn a_damaged_catalog_file_is_a_warning_and_judges_nothing() {
    let project = Project::new(NET_NAMES);
    write(&project.catalog_path(), b"{\"version\": 7, \"types\": []}");
    let (result, found) = project.findings();
    assert!(
        result.stderr.contains("dotnet:") && result.stderr.contains("version 7"),
        "{}",
        result.stderr
    );
    assert!(
        !codes(&found).contains(&"SEM0004") && !codes(&found).contains(&"LINT0001"),
        "{found:?}"
    );
    write(&project.catalog_path(), b"not json at all");
    let (result, found) = project.findings();
    assert!(result.stderr.contains("dotnet:"), "{}", result.stderr);
    assert!(!codes(&found).contains(&"SEM0004"), "{found:?}");
}

#[test]
fn with_the_catalog_the_same_names_resolve_and_only_the_missing_member_is_reported() {
    let project = Project::new(NET_NAMES);
    assert_eq!(project.generate().code, Some(0));
    let (_, found) = project.findings();
    let unknown: Vec<_> = found.iter().filter(|(code, _)| code == "SEM0004").collect();
    assert_eq!(unknown.len(), 1, "{found:?}");
    assert!(unknown[0].1.contains("`Missing`") && unknown[0].1.contains("Demo.UI.Gadget"));
    assert!(!codes(&found).contains(&"LINT0001"), "{found:?}");
}

#[test]
fn a_class_the_catalog_lacks_in_a_known_namespace_is_not_undefined() {
    let project = Project::new(
        "USING Demo.UI.*.\nDEFINE VARIABLE o AS Widget2 NO-UNDO.\no = NEW Widget2().\nMESSAGE o:Anything.\n",
    );
    assert_eq!(project.generate().code, Some(0));
    let (_, found) = project.findings();
    assert!(
        !codes(&found).contains(&"LINT0001") && !codes(&found).contains(&"SEM0004"),
        "{found:?}"
    );
}

/// `Demo.Prim`: an interface that no other assembly can name.
fn primitives_library() -> Vec<u8> {
    let handle = TypeSpec::interface("Demo.Prim", "IHandle`1")
        .generic(&["T"])
        .non_public();
    build(&AssemblySpec::new("Demo.Prim", vec![handle])).bytes
}

/// A control as the GUI libraries write one: it implements interfaces that are
/// not public, of its own assembly and of a sibling.
fn forms_library() -> Vec<u8> {
    let visible = TypeSpec::interface("Demo.Forms", "IVisible").with_method(MethodSpec::new(
        "Ping",
        SigType::Void,
        vec![],
    ));
    let layout = TypeSpec::interface("Demo.Forms", "ILayout").non_public();
    // Lists no `IVisible` on the class: the public interface comes through this one.
    let hidden = TypeSpec::interface("Demo.Forms", "IHidden")
        .implementing(SigType::class("Demo.Forms.IVisible"))
        .non_public();
    let native = TypeSpec::class("Demo.Forms", "Native").non_public();
    let ole = TypeSpec::interface("", "IOle").nested_in(3);
    let handle = || SigType::Generic("Demo.Prim.IHandle`1".to_string(), vec![SigType::Str]);
    let control = TypeSpec::class("Demo.Forms", "Control")
        .with_method(MethodSpec::constructor(vec![]))
        .implementing(SigType::class("Demo.Forms.ILayout"))
        .implementing(SigType::class("Demo.Forms.IHidden"))
        .implementing(SigType::class("Demo.Forms.Native+IOle"))
        .implementing(handle());
    // The same interface name, in an assembly that nothing reads.
    let panel = TypeSpec::class("Demo.Forms", "Panel")
        .with_method(MethodSpec::constructor(vec![]))
        .implementing(SigType::class("Demo.Unread.IThing"));
    build(
        &AssemblySpec::new(
            "Demo.Forms",
            vec![visible, layout, hidden, native, ole, control, panel],
        )
        .referencing("Demo.Prim.IHandle`1", "Demo.Prim")
        .referencing("Demo.Unread.IThing", "Demo.Unread"),
    )
    .bytes
}

#[test]
fn an_interface_that_is_not_public_leaves_the_member_check_on() {
    let project = Project::new(
        "DEFINE VARIABLE c AS Demo.Forms.Control NO-UNDO.\n\
         DEFINE VARIABLE p AS Demo.Forms.Panel NO-UNDO.\n\
         c = NEW Demo.Forms.Control().\n\
         p = NEW Demo.Forms.Panel().\n\
         c:Ping().\n\
         c:NoSuchMember().\n\
         p:NoSuchMember().\n",
    );
    let root = project.root();
    write(
        &root.join("assemblies/Demo.Prim.dll"),
        &primitives_library(),
    );
    write(&root.join("assemblies/Demo.Forms.dll"), &forms_library());
    write(
        &root.join("assemblies.xml"),
        br#"<references>
  <assembly name="mscorlib"/>
  <assembly name="Demo.Prim"/>
  <assembly name="Demo.Forms"/>
</references>
"#,
    );
    let generated = project.generate();
    assert_eq!(generated.code, Some(0), "{}", generated.stderr);

    let (result, found) = project.findings();
    assert_eq!(codes(&found), ["SEM0004"], "{}", result.stdout);
    assert!(found[0].1.contains("Demo.Forms.Control"), "{}", found[0].1);
}
