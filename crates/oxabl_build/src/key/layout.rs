//! Where each unit compiles from: its PROPATH, its compile name, and whether
//! it compiles at all.

use std::collections::BTreeMap;
use std::fs::File;
use std::io::{self, Read};

use oxabl_workspace::RcodePlace;

use rustc_hash::FxHashMap;

use super::own_directory;
use crate::config::{BuildSettings, BuildWorkspace};
use crate::paths::propath::{
    CompileMode, Placement, Search, base_directory, canonical_entry, derive_base, is_class_unit,
    place,
};
use crate::paths::{Declared, PathMap, declared_name};
use crate::refresh::{Outcome, parallel};

/// One unit's place in the build.
#[derive(Debug)]
pub struct Placed {
    /// The index of its PROPATH in [`Layout::propaths`]; `None` when its
    /// package directory does not match the class it declares.
    pub propath: Option<usize>,
    pub class: bool,
    /// What a class unit's own text says about its name; `Absent` for a
    /// unit that is not a class.
    pub declared: Declared,
    /// The class name taken from the compile name, for a class unit whose
    /// text does not give it and that has exactly one possible package root.
    pub derived: Option<String>,
    pub placement: Placement,
}

impl Placed {
    /// The name the class has: the one its text gives, else the derived one.
    pub fn class_name(&self) -> Option<&str> {
        self.declared.name().or(self.derived.as_deref())
    }
}

impl Placed {
    fn is_own_directory(&self) -> bool {
        matches!(
            self.placement,
            Placement::Compiles {
                mode: CompileMode::OwnDirectory,
                ..
            }
        )
    }
}

/// The placements of all units, by position in `Outcome::units`.
#[derive(Debug)]
pub struct Layout {
    /// The distinct unit PROPATHs; a PROPATH id is an index into it. The
    /// first `shared` are the PROPATHs of the units that compile by their path
    /// below a PROPATH entry; the rest are the own-directory PROPATHs, each
    /// used by the classes of one directory only.
    pub propaths: Vec<Vec<String>>,
    /// How many of `propaths` are shared. A check across PROPATH ids counts
    /// these only: an own-directory PROPATH adds no unit that a name could
    /// resolve differently for.
    pub shared: usize,
    pub units: Vec<Placed>,
    /// The positions of the units that compile from their own directory.
    pub own: Vec<usize>,
}

/// How much of a class unit `declared_of` reads first.
const HEAD_BYTES: u64 = 4096;

/// What the text of `source` says about its class name. The statement is
/// almost always in the head, so the head is read, decoded and lexed first,
/// cut at its last line end so that no name or character is cut in two; a
/// head that shows no statement gives the answer for the whole text. A plan
/// asks this of every class unit.
fn declared_of(mut source: impl Read) -> io::Result<Declared> {
    let mut bytes = Vec::new();
    (&mut source).take(HEAD_BYTES).read_to_end(&mut bytes)?;
    if bytes.len() as u64 == HEAD_BYTES
        && let Some(cut) = bytes.iter().rposition(|byte| *byte == b'\n')
    {
        let declared = declared_name(&String::from_utf8_lossy(&bytes[..cut]));
        if declared != Declared::Absent {
            return Ok(declared);
        }
    }
    source.read_to_end(&mut bytes)?;
    Ok(declared_name(&String::from_utf8_lossy(&bytes)))
}

fn read_declared(paths: &PathMap, unit: &str) -> Declared {
    File::open(paths.absolute(unit))
        .and_then(declared_of)
        .unwrap_or(Declared::Absent)
}

/// The stem r-code of `name` lands at, lower-cased: r-code is often deployed
/// to case-insensitive systems.
fn stem(name: &str) -> String {
    let stem = match name.rsplit_once('.') {
        Some((stem, extension)) if !extension.contains('/') => stem,
        _ => name,
    };
    stem.to_ascii_lowercase()
}

/// Skips every unit of a group that shares an output with another, except the
/// one with the smallest path. Fails for a group with a class of
/// `[build].entry_classes`: listing a class must not take the r-code of a unit.
fn skip_collisions(outcome: &Outcome, units: &mut [Placed]) -> Result<(), String> {
    let mut groups: BTreeMap<String, Vec<usize>> = BTreeMap::new();
    for (at, placed) in units.iter().enumerate() {
        if let Placement::Compiles { output, .. } = &placed.placement {
            groups.entry(stem(output)).or_default().push(at);
        }
    }
    for group in groups.values_mut().filter(|group| group.len() > 1) {
        group.sort_by(|a, b| {
            let (a, b) = (outcome.units[*a], outcome.units[*b]);
            outcome.name(a).cmp(outcome.name(b))
        });
        let listed = group.iter().position(|at| units[*at].is_own_directory());
        if let Some(listed) = listed {
            let other = if listed == 0 { group[1] } else { group[0] };
            return Err(own_directory::shares_output(
                outcome.name(outcome.units[group[listed]]),
                outcome.name(outcome.units[other]),
            ));
        }
        let winner = outcome.name(outcome.units[group[0]]).to_string();
        for at in &group[1..] {
            units[*at].placement = Placement::Skipped(format!("output-collision: {winner}"));
        }
    }
    Ok(())
}

/// Places every unit of `outcome`. Fails with a message when an entry of
/// `[build].entry_classes` cannot compile from its own directory.
pub fn lay_out(
    outcome: &Outcome,
    paths: &PathMap,
    search: &Search,
    settings: &BuildSettings,
) -> Result<Layout, String> {
    let declared: Vec<Declared> = parallel::map(&outcome.units, |id| {
        let path = outcome.name(*id);
        if is_class_unit(path) {
            read_declared(paths, path)
        } else {
            Declared::Absent
        }
    });
    let work: Vec<usize> = (0..outcome.units.len()).collect();
    let derived: Vec<Option<(String, String)>> = parallel::map(&work, |at| {
        let path = outcome.name(outcome.units[*at]);
        match is_class_unit(path) && declared[*at].name().is_none() {
            true => derive_base(search, paths, path),
            false => None,
        }
    });
    let mut by_base: FxHashMap<String, usize> = FxHashMap::default();
    let mut ids: FxHashMap<Vec<String>, usize> = FxHashMap::default();
    let mut propaths: Vec<Vec<String>> = Vec::new();
    let mut staged: Vec<(Option<usize>, Result<String, String>)> = Vec::new();
    for ((id, declared), derived) in outcome.units.iter().zip(&declared).zip(&derived) {
        let path = outcome.name(*id);
        let base = match (declared, derived) {
            (Declared::Name(_), _) | (_, None) => base_directory(path, declared.name()),
            (_, Some((base, _))) => Ok(base.clone()),
        };
        let propath = base.as_ref().ok().map(|base| {
            *by_base.entry(base.clone()).or_insert_with(|| {
                let propath = search.propath(paths, base);
                *ids.entry(propath.clone()).or_insert_with(|| {
                    propaths.push(propath);
                    propaths.len() - 1
                })
            })
        });
        staged.push((propath, base));
    }
    let is_file = |canonical: &str| {
        std::fs::metadata(paths.absolute(canonical)).is_ok_and(|meta| meta.is_file())
    };
    let placements = parallel::map(&work, |at| {
        let path = outcome.name(outcome.units[*at]);
        let placement = match &staged[*at] {
            (Some(propath), Ok(base)) => place(
                path,
                base,
                &search.own_entries(paths, base),
                declared[*at].name().is_some() || derived[*at].is_some(),
                &propaths[*propath],
                is_file,
            ),
            (_, Err(reason)) => Placement::Skipped(reason.clone()),
            (None, Ok(_)) => unreachable!("a base directory has a PROPATH"),
        };
        match placement {
            Placement::Compiles { .. } if search.beside_source() && crate::paths::windows::is_library_or_absolute(path) => {
                Placement::Skipped("outside-root: r-code beside the source needs a source below the workspace root".to_string())
            }
            Placement::Compiles { name, mode, .. } if search.beside_source() => {
                Placement::Compiles {
                    name,
                    output: path.to_string(),
                    mode,
                }
            }
            placement => placement,
        }
    });
    let mut units: Vec<Placed> = placements
        .into_iter()
        .zip(staged)
        .zip(declared)
        .zip(derived)
        .zip(&outcome.units)
        .map(
            |((((placement, (propath, _)), declared), derived), id)| Placed {
                propath,
                class: is_class_unit(outcome.name(*id)),
                declared,
                derived: derived.map(|(_, name)| name),
                placement,
            },
        )
        .collect();
    let shared = propaths.len();
    let context = own_directory::Context {
        outcome,
        paths,
        search,
        listed: &settings.entry_classes,
        excludes: &settings.excludes,
    };
    let own = own_directory::apply(&context, &mut propaths, &mut units)?;
    skip_collisions(outcome, &mut units)?;
    Ok(Layout {
        propaths,
        shared,
        units,
        own,
    })
}

/// The PROPATH search of the workspace, with the worker's DLC default entries
/// `defaults` last. Fails on an include path with no portable form.
pub fn search(
    workspace: &BuildWorkspace,
    paths: &PathMap,
    defaults: Vec<String>,
) -> Result<Search, String> {
    let sources = &workspace.config.workspace.sources;
    let include = sources
        .include_paths
        .iter()
        .map(|entry| canonical_entry(paths, &workspace.config.build.libraries, entry))
        .collect::<Result<Vec<_>, _>>()
        .map_err(|message| format!("[workspace.sources].include_paths: {message}"))?;
    Ok(Search::new(
        sources.root_relative_include_paths.clone(),
        include,
        defaults,
        workspace.config.build.rcode == RcodePlace::BesideSource,
    ))
}

/// What the paths and the configuration alone say about each unit.
pub struct Skips {
    /// Why each unit cannot compile where it is, by position in
    /// `Outcome::units`.
    pub reasons: Vec<Option<String>>,
    /// The positions of the units that compile from their own directory.
    pub own: Vec<usize>,
}

/// Why each unit of `outcome` cannot compile where it is, from the paths and
/// the configuration alone. The DLC default entries come after every
/// workspace entry, so they cannot hold or shadow a unit under the root; a
/// unit outside the root is never judged. `Ok(None)` when the include paths
/// are unusable, `Err` with the message when an entry of
/// `[build].entry_classes` cannot compile from its own directory.
pub fn skips(workspace: &BuildWorkspace, outcome: &Outcome) -> Result<Option<Skips>, String> {
    let settings = &workspace.settings;
    let paths = PathMap::new(&settings.root, settings.dlc.as_deref());
    let Ok(search) = search(workspace, &paths, Vec::new()) else {
        return Ok(None);
    };
    let layout = lay_out(outcome, &paths, &search, settings)?;
    let reasons = layout
        .units
        .into_iter()
        .zip(&outcome.units)
        .map(|(placed, id)| match placed.placement {
            Placement::Skipped(reason)
                if !crate::paths::windows::is_library_or_absolute(outcome.name(*id)) =>
            {
                Some(reason)
            }
            _ => None,
        })
        .collect();
    Ok(Some(Skips {
        reasons,
        own: layout.own,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A source that counts the bytes read from it.
    struct Counted<'a> {
        bytes: &'a [u8],
        read: usize,
    }

    impl Read for Counted<'_> {
        fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
            let n = (&self.bytes[self.read..]).read(buffer)?;
            self.read += n;
            Ok(n)
        }
    }

    fn declared(text: &str) -> (Declared, usize) {
        let mut source = Counted {
            bytes: text.as_bytes(),
            read: 0,
        };
        let declared = declared_of(&mut source).expect("a read from memory");
        (declared, source.read)
    }

    #[test]
    fn a_class_named_in_its_head_is_read_no_further() {
        let body = "  METHOD PUBLIC VOID Run():\n    MESSAGE \"é\".\n  END METHOD.\n".repeat(2_000);
        let text = format!("CLASS app.Foo:\n{body}END CLASS.\n");
        let (name, read) = declared(&text);
        assert_eq!(name, Declared::Name("app.Foo".to_string()));
        assert_eq!(read as u64, HEAD_BYTES);
    }

    #[test]
    fn the_answer_is_the_one_of_the_whole_text_wherever_the_header_is() {
        let headers = [
            "CLASS app.sub.Foo:\n",
            "&IF DEFINED(X) &THEN\nCLASS app.sub.Foo:\n&ENDIF\n",
            "CLASS app.sub.&IF TRUE &THEN Foo &ENDIF:\n",
            "MESSAGE \"no class\".\n",
        ];
        for header in headers {
            for padding in [0, 100, 4070, 4085, 4090, 4094, 4095, 4096, 4097, 9000] {
                let text = format!("/*{}*/\n{header}END CLASS.\n", "é".repeat(padding / 2));
                let whole = declared_name(&text);
                assert_eq!(declared(&text).0, whole, "{header:?} after {padding}");
            }
            // A block comment open at the cut.
            let text = format!("/*\n{}*/\n{header}", "x\n".repeat(3_000));
            assert_eq!(declared(&text).0, declared_name(&text), "{header:?}");
        }
    }
}
