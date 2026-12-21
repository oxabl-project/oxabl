//! `Referent::search`: the other files of a workspace that can name a
//! referent, in the order a client lists them.

use std::path::{Path, PathBuf};

use oxabl_pipeline::{LintPipeline, PipelineConfig, Referent, ReverseGraph};
use oxabl_workspace::InMemoryFileSystem;

const CLASS: &str = "/proj/app/Big.cls";

const CLASS_TEXT: &str = "CLASS app.Big:\n    METHOD PUBLIC INTEGER m(INPUT a AS INTEGER):\n        RETURN a.\n    END METHOD.\nEND CLASS.\n";

const CALLER: &str = "DEFINE VARIABLE o AS CLASS app.Big NO-UNDO.\no = NEW app.Big().\n";

/// Callers in an order that is neither the order of the paths nor the order
/// of their bytes: `-` is below `/` as a byte and above it as a component.
const CALLERS: &[&str] = &[
    "/proj/z.p",
    "/proj/app-old/c.p",
    "/proj/p10.p",
    "/proj/app.p",
    "/proj/p2.p",
    "/proj/app/c.p",
    "/proj/a.p",
];

fn paths(found: &[PathBuf]) -> Vec<&str> {
    found.iter().map(|path| path.to_str().unwrap()).collect()
}

fn setup() -> (ReverseGraph, Referent) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(CLASS), CLASS_TEXT);
    let mut units = vec![PathBuf::from(CLASS)];
    for caller in CALLERS {
        fs.insert(PathBuf::from(caller), CALLER);
        units.push(PathBuf::from(caller));
    }
    let config = PipelineConfig {
        include_paths: vec![PathBuf::from("/proj")],
        ..PipelineConfig::default()
    };
    let run = LintPipeline::new(&config, &fs).with_known_files(&units);
    let graph = ReverseGraph::build(&run, &units);
    let handle = run.with_file(CLASS);
    let expansion = handle.expand(CLASS_TEXT);
    let file_of = |_| None;
    let navigation = handle
        .navigation(&expansion, &file_of)
        .expect("the class preprocesses");
    let at = CLASS_TEXT.find("Big:").unwrap();
    let referent = navigation
        .referent_at(Path::new(CLASS), u32::try_from(at).unwrap())
        .expect("the class name is a referent");
    (graph, referent)
}

// The declaring file comes first, then the callers in the order of their
// paths, without the file that asked.
#[test]
fn a_search_lists_the_declaring_file_and_then_the_callers_in_path_order() {
    let (graph, referent) = setup();
    let found = referent.search(&graph, Path::new("/proj/p2.p"), usize::MAX);
    assert_eq!(
        paths(&found.units),
        [
            CLASS,
            "/proj/a.p",
            "/proj/app/c.p",
            "/proj/app-old/c.p",
            "/proj/app.p",
            "/proj/p10.p",
            "/proj/z.p",
        ]
    );
    assert!(found.gaps.is_empty(), "{:?}", found.gaps);
}

// A cut at the limit keeps the declaring file and the first callers, and says
// how many files it left out.
#[test]
fn a_search_cut_at_the_limit_keeps_the_first_files() {
    let (graph, referent) = setup();
    let found = referent.search(&graph, Path::new("/proj/p2.p"), 3);
    assert_eq!(paths(&found.units), [CLASS, "/proj/a.p", "/proj/app/c.p"]);
    assert_eq!(found.gaps.len(), 1, "{:?}", found.gaps);
    assert!(
        found.gaps[0].reason.contains("3 of the 7"),
        "{:?}",
        found.gaps
    );
}

mod table_field_flags {
    use std::fs;
    use std::path::Path;

    use oxabl_pipeline::{
        ConfigOverrides, LintPipeline, Occurrence, PipelineConfig, UnitReferences,
    };
    use oxabl_workspace::RealFileSystem;

    const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
        ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 10\n\n\
        ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 20\n\n\
        ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
        INDEX-FIELD \"CustNum\" ASCENDING\n\n.\n";

    const MAIN: &str = "FIND FIRST customer EXCLUSIVE-LOCK NO-ERROR.\n\
        customer.CustNa = \"x\".\n\
        DISPLAY customer.CustName.\n\
        DISPLAY customer.CustNam.\n\
        {rd.i}\n";

    const INCLUDE: &str = "DISPLAY customer.CustNa.\n";

    /// The unit's references of the `.df` field `CustName`, with the text of
    /// each place.
    fn references() -> Vec<(String, Occurrence)> {
        references_of(MAIN, "customer.CustName", "customer.".len())
    }

    /// The unit's references of the referent at `needle` of `main` (plus
    /// `skip` bytes), with the text of each place.
    fn references_of(main_text: &str, needle: &str, skip: usize) -> Vec<(String, Occurrence)> {
        let tmp = tempfile::TempDir::new().unwrap();
        let root: &Path = tmp.path();
        fs::write(root.join("schema.df"), DF).unwrap();
        fs::write(root.join("main.p"), main_text).unwrap();
        fs::write(root.join("rd.i"), INCLUDE).unwrap();
        fs::write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n",
        )
        .unwrap();
        let (mut config, warnings) =
            PipelineConfig::resolve(&root.join("main.p"), &ConfigOverrides::default());
        assert!(warnings.is_empty(), "{warnings:?}");
        config.include_paths = vec![root.to_path_buf()];
        let fs = RealFileSystem;
        let run = LintPipeline::new(&config, &fs);
        let main = root.join("main.p");
        let handle = run.with_file(&main);
        let expansion = handle.expand(main_text);
        let file_of = |_| None;
        let navigation = handle
            .navigation(&expansion, &file_of)
            .expect("the program preprocesses");
        let at = main_text.find(needle).unwrap() + skip;
        let referent = navigation
            .referent_at(&main, u32::try_from(at).unwrap())
            .expect("the field is a referent");
        let UnitReferences { occurrences, .. } = navigation.references(&referent);
        occurrences
            .into_iter()
            .filter(|found| !found.declaration)
            .map(|found| {
                let span = found.place.span.expect("a use has a span");
                let text = fs::read_to_string(&found.place.path).unwrap();
                let written = text[span.start as usize..span.end as usize].to_string();
                (written, found)
            })
            .collect()
    }

    // The place of an abbreviated use is the name as written (`CustNa`), as the place of
    // a full use is.
    // The flag is about the written text: a prefix is abbreviated, the name in
    // full is not, and an include's place carries it too.
    #[test]
    fn an_abbreviated_use_is_flagged_and_a_full_use_is_not() {
        let uses = references();
        let flag = |text: &str| {
            uses.iter()
                .find(|(written, _)| written.ends_with(text))
                .map(|(_, found)| found.abbreviated)
        };
        assert_eq!(flag("CustNa"), Some(true), "{uses:?}");
        assert_eq!(flag("CustNam"), Some(true), "{uses:?}");
        assert_eq!(flag("CustName"), Some(false), "{uses:?}");
    }

    #[test]
    fn a_use_in_an_include_is_listed_at_the_include() {
        let uses = references();
        let in_include: Vec<_> = uses
            .iter()
            .filter(|(_, found)| found.place.path.ends_with("rd.i"))
            .collect();
        assert!(!in_include.is_empty(), "{uses:?}");
        assert!(
            in_include.iter().all(|(_, found)| found.abbreviated),
            "{uses:?}"
        );
    }

    #[test]
    fn an_assignment_target_is_a_write_and_a_read_is_not() {
        let uses = references();
        let target = uses
            .iter()
            .find(|(written, found)| written == "CustNa" && found.place.path.ends_with("main.p"))
            .unwrap();
        assert!(target.1.write, "{uses:?}");
        let read_in_include = uses
            .iter()
            .find(|(written, found)| written == "CustNa" && found.place.path.ends_with("rd.i"))
            .unwrap();
        assert!(!read_in_include.1.write, "{uses:?}");
        let full = uses
            .iter()
            .find(|(written, _)| written.ends_with("CustName"))
            .unwrap();
        assert!(!full.1.write, "{uses:?}");
    }

    // `write` and `abbreviated` describe database names only: a variable that
    // an assignment changes is no write of this kind.
    #[test]
    fn a_variable_has_neither_flag() {
        let uses = references_of(
            "DEFINE VARIABLE total AS INTEGER NO-UNDO.\ntotal = 1.\nDISPLAY total.\n",
            "total = 1",
            0,
        );
        assert!(!uses.is_empty(), "{uses:?}");
        assert!(
            uses.iter()
                .all(|(_, found)| !found.write && !found.abbreviated),
            "{uses:?}"
        );
    }
}
