//! Protocol-aware ABL shadow workspace model for deterministic simulation.
//!
//! Maintains a ground-truth model of disk files, open editor buffers, and
//! queued watcher events across procedures, classes with inheritance, shared
//! variable producers/consumers, and nested includes (both inside the root and
//! in an external include directory outside the root).

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};

/// Fixed set of logical file slots in the simulated workspace.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum FileSlot {
    AlphaP,
    BetaP,
    CallerP,
    ConsumerP,
    ProducerP,
    TempP,
    BaseCls,
    SubACls,
    SubBCls,
    ExtraCls,
    CommonI,
    NestedI,
    ExtTopI,
    ExtLeafI,
}

impl FileSlot {
    /// All slots in deterministic order.
    pub const ALL: [FileSlot; 14] = [
        FileSlot::AlphaP,
        FileSlot::BetaP,
        FileSlot::CallerP,
        FileSlot::ConsumerP,
        FileSlot::ProducerP,
        FileSlot::TempP,
        FileSlot::BaseCls,
        FileSlot::SubACls,
        FileSlot::SubBCls,
        FileSlot::ExtraCls,
        FileSlot::CommonI,
        FileSlot::NestedI,
        FileSlot::ExtTopI,
        FileSlot::ExtLeafI,
    ];

    /// Procedure slots suitable for program-reference and call queries.
    pub const PROCEDURES: [FileSlot; 5] = [
        FileSlot::AlphaP,
        FileSlot::BetaP,
        FileSlot::CallerP,
        FileSlot::ConsumerP,
        FileSlot::ProducerP,
    ];

    /// Slots that may be deleted or renamed without breaking base class anchors.
    pub const MUTABLE_LIFECYCLE: [FileSlot; 4] = [
        FileSlot::TempP,
        FileSlot::ExtraCls,
        FileSlot::BetaP,
        FileSlot::NestedI,
    ];

    /// Workspace-relative (or `../ext_inc/`-relative) spelling for the slot.
    pub const fn rel_path(self) -> &'static str {
        match self {
            FileSlot::AlphaP => "alpha.p",
            FileSlot::BetaP => "beta.p",
            FileSlot::CallerP => "caller.p",
            FileSlot::ConsumerP => "consumer.p",
            FileSlot::ProducerP => "producer.p",
            FileSlot::TempP => "temp.p",
            FileSlot::BaseCls => "Base.cls",
            FileSlot::SubACls => "SubA.cls",
            FileSlot::SubBCls => "SubB.cls",
            FileSlot::ExtraCls => "Extra.cls",
            FileSlot::CommonI => "common.i",
            FileSlot::NestedI => "nested.i",
            FileSlot::ExtTopI => "../ext_inc/ext_top.i",
            FileSlot::ExtLeafI => "../ext_inc/ext_leaf.i",
        }
    }

    /// Document key used with `Session::set_buffer` and `close_buffer`.
    pub const fn buffer_key(self) -> &'static str {
        self.rel_path()
    }

    pub const fn is_include(self) -> bool {
        matches!(
            self,
            FileSlot::CommonI | FileSlot::NestedI | FileSlot::ExtTopI | FileSlot::ExtLeafI
        )
    }

    pub const fn is_class(self) -> bool {
        matches!(
            self,
            FileSlot::BaseCls | FileSlot::SubACls | FileSlot::SubBCls | FileSlot::ExtraCls
        )
    }

    pub const fn is_in_root(self) -> bool {
        !matches!(self, FileSlot::ExtTopI | FileSlot::ExtLeafI)
    }

    /// Concrete canonical filesystem path under `root` (or sibling `ext_inc`).
    pub fn abs_path(self, root: &Path) -> PathBuf {
        match self {
            FileSlot::ExtTopI => root
                .parent()
                .expect("workspace root has parent")
                .join("ext_inc/ext_top.i"),
            FileSlot::ExtLeafI => root
                .parent()
                .expect("workspace root has parent")
                .join("ext_inc/ext_leaf.i"),
            other => root.join(other.rel_path()),
        }
    }

    /// How many variants [`render`](Self::render) tells apart: five texts, and
    /// each of them again with other comments and white space.
    pub const VARIANTS: usize = 10;

    /// Synthesize a valid (or deliberately broken, for error recovery) ABL text
    /// for `self` given a small variant index. A variant from 5 is the text of
    /// the variant 5 below it with a comment at the end of its first line and
    /// a second space at its first space: the same tokens, so the pass keeps
    /// the parts of the files that read it (`docs/design/workspace-pass.md`,
    /// "Token-equal edits").
    pub fn render(self, variant: u8) -> String {
        let text = self.render_base(variant % 5);
        if variant < 5 {
            return text;
        }
        text.replacen(' ', "  ", 1)
            .replacen('\n', " /* edited */\n", 1)
    }

    fn render_base(self, variant: u8) -> String {
        match self {
            FileSlot::AlphaP => match variant % 4 {
                0 => "DEFINE VARIABLE lvAlpha AS INTEGER NO-UNDO.\n\
                      DEFINE VARIABLE oAlphaErr AS Progress.Lang.AppError NO-UNDO.\n\
                      PROCEDURE DoAlpha:\n  MESSAGE \"alpha\" lvAlpha oAlphaErr:GetMessage(1).\n\
                      END PROCEDURE.\n"
                    .to_owned(),
                1 => "{common.i}\nRUN beta.p.\n\
                      PROCEDURE DoAlpha:\n  MESSAGE incCommon.\nEND PROCEDURE.\n"
                    .to_owned(),
                2 => "{ext_top.i}\n\
                      PROCEDURE DoAlpha:\n  MESSAGE incExtLeaf.\nEND PROCEDURE.\n"
                    .to_owned(),
                _ => "DEFINE VARIABLE brokenAlpha AS .\nMESSAGE 1.\n".to_owned(),
            },
            FileSlot::BetaP => match variant % 4 {
                0 => "PROCEDURE DoBeta:\n  MESSAGE \"beta\".\nEND PROCEDURE.\n".to_owned(),
                1 => "RUN alpha.p.\nPROCEDURE DoBeta:\n  MESSAGE \"beta2\".\nEND PROCEDURE.\n"
                    .to_owned(),
                2 => "{nested.i}\nPROCEDURE DoBeta:\n  MESSAGE incNested.\nEND PROCEDURE.\n"
                    .to_owned(),
                _ => "MESSAGE \"beta-plain\".\n".to_owned(),
            },
            FileSlot::CallerP => match variant % 5 {
                0 => "{common.i}\n\
                      DEFINE VARIABLE oBase AS Base NO-UNDO.\n\
                      DEFINE VARIABLE lvItem AS CHARACTER NO-UNDO.\n\
                      RUN alpha.p.\n\
                      oBase = NEW Base().\n\
                      oBase:RunWork().\n\
                      MESSAGE lvItem incCommon.\n"
                    .to_owned(),
                1 => "{nested.i}\n\
                      DEFINE VARIABLE oSub AS SubA NO-UNDO.\n\
                      DEFINE VARIABLE lvItem AS CHARACTER NO-UNDO.\n\
                      RUN alpha.p.\n\
                      RUN beta.p.\n\
                      oSub = NEW SubA().\n\
                      oSub:RunWork().\n\
                      MESSAGE lvItem incNested.\n"
                    .to_owned(),
                2 => "{ext_top.i}\n\
                      DEFINE VARIABLE lvItem AS CHARACTER NO-UNDO.\n\
                      RUN temp.p.\n\
                      MESSAGE lvItem incExtLeaf.\n"
                    .to_owned(),
                3 => "DEFINE VARIABLE lvItem AS CHARACTER NO-UNDO.\n\
                      DEFINE VARIABLE oExtra AS Extra NO-UNDO.\n\
                      oExtra = NEW Extra().\n\
                      MESSAGE lvItem.\n"
                    .to_owned(),
                _ => "DEFINE VARIABLE lvItem AS CHARACTER NO-UNDO.\n\
                      DEFINE VARIABLE brokenCaller AS .\n\
                      MESSAGE lvItem.\n"
                    .to_owned(),
            },
            FileSlot::ConsumerP => match variant % 3 {
                0 => "DEFINE SHARED VARIABLE gcFlag AS CHARACTER NO-UNDO.\nMESSAGE gcFlag.\n"
                    .to_owned(),
                1 => "DEFINE SHARED VARIABLE gcFlag AS CHARACTER NO-UNDO.\n\
                      RUN alpha.p.\nMESSAGE gcFlag.\n"
                    .to_owned(),
                _ => "DEFINE VARIABLE lvLocal AS CHARACTER NO-UNDO.\nMESSAGE lvLocal.\n".to_owned(),
            },
            FileSlot::ProducerP => match variant % 3 {
                0 => "DEFINE NEW SHARED VARIABLE gcFlag AS CHARACTER NO-UNDO.\n\
                      gcFlag = \"on\".\n"
                    .to_owned(),
                1 => "DEFINE VARIABLE gcFlag AS CHARACTER NO-UNDO.\ngcFlag = \"off\".\n".to_owned(),
                _ => "DEFINE NEW SHARED VARIABLE gcFlag AS CHARACTER NO-UNDO.\n\
                      {common.i}\ngcFlag = \"inc\".\n"
                    .to_owned(),
            },
            FileSlot::TempP => match variant % 3 {
                0 => "RUN alpha.p.\nMESSAGE \"temp-a\".\n".to_owned(),
                1 => "{ext_top.i}\nMESSAGE incExtTop.\n".to_owned(),
                _ => "MESSAGE \"temp-plain\".\n".to_owned(),
            },
            FileSlot::BaseCls => match variant % 3 {
                0 => "CLASS Base:\n  METHOD PUBLIC VOID RunWork():\n    MESSAGE \"base\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                1 => "CLASS Base:\n  METHOD PUBLIC VOID RunWork():\n    MESSAGE \"base-v2\".\n  END METHOD.\n  METHOD PUBLIC INTEGER CountItems():\n    RETURN 1.\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                _ => "CLASS Base:\n  {common.i}\n  METHOD PUBLIC VOID RunWork():\n    MESSAGE incCommon.\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
            },
            FileSlot::SubACls => match variant % 3 {
                0 => "CLASS SubA INHERITS Base:\n  DEFINE PRIVATE VARIABLE oSubErr AS Progress.Lang.SysError NO-UNDO.\n  METHOD PUBLIC OVERRIDE VOID RunWork():\n    MESSAGE \"subA\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                1 => "CLASS SubA:\n  METHOD PUBLIC VOID RunWork():\n    MESSAGE \"standaloneA\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                _ => "CLASS SubA INHERITS Base:\n  METHOD PUBLIC OVERRIDE VOID RunWork():\n    RUN alpha.p.\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
            },
            FileSlot::SubBCls => match variant % 3 {
                0 => "CLASS SubB INHERITS Base:\n  METHOD PUBLIC OVERRIDE VOID RunWork():\n    MESSAGE \"subB\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                1 => "CLASS SubB INHERITS SubA:\n  METHOD PUBLIC OVERRIDE VOID RunWork():\n    MESSAGE \"subB-of-A\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                _ => "CLASS SubB:\n  METHOD PUBLIC VOID OnlyB():\n    MESSAGE \"onlyB\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
            },
            FileSlot::ExtraCls => match variant % 3 {
                0 => "CLASS Extra INHERITS Base:\n  METHOD PUBLIC VOID ExtraWork():\n    MESSAGE \"extra\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                1 => "CLASS Extra INHERITS SubA:\n  METHOD PUBLIC VOID ExtraWork():\n    MESSAGE \"extra-subA\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
                _ => "CLASS Extra:\n  METHOD PUBLIC VOID ExtraWork():\n    MESSAGE \"extra-alone\".\n  END METHOD.\nEND CLASS.\n"
                    .to_owned(),
            },
            FileSlot::CommonI => match variant % 3 {
                0 => "DEFINE VARIABLE incCommon AS INTEGER NO-UNDO.\n\
                      DEFINE VARIABLE oIncErr AS Progress.Lang.ProError NO-UNDO.\n"
                    .to_owned(),
                1 => "{ext_top.i}\nDEFINE VARIABLE incCommon AS INTEGER NO-UNDO.\n".to_owned(),
                _ => "DEFINE VARIABLE incCommon AS CHARACTER NO-UNDO.\n".to_owned(),
            },
            FileSlot::NestedI => match variant % 2 {
                0 => "{common.i}\nDEFINE VARIABLE incNested AS INTEGER NO-UNDO.\n".to_owned(),
                _ => "{ext_top.i}\nDEFINE VARIABLE incNested AS INTEGER NO-UNDO.\n".to_owned(),
            },
            FileSlot::ExtTopI => match variant % 2 {
                0 => "{ext_leaf.i}\nDEFINE VARIABLE incExtTop AS INTEGER NO-UNDO.\n".to_owned(),
                _ => "DEFINE VARIABLE incExtTop AS INTEGER NO-UNDO.\n".to_owned(),
            },
            FileSlot::ExtLeafI => match variant % 3 {
                0 => "DEFINE VARIABLE incExtLeaf AS INTEGER NO-UNDO.\n".to_owned(),
                1 => "DEFINE VARIABLE incExtLeaf AS CHARACTER NO-UNDO.\n".to_owned(),
                _ => "DEFINE VARIABLE incExtLeaf AS INTEGER NO-UNDO.\nRUN alpha.p.\n".to_owned(),
            },
        }
    }
}

/// A queued filesystem watcher notification waiting to be delivered to the daemon.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WatchEvent {
    pub slot: FileSlot,
    pub path: PathBuf,
    pub kind: WatchEventKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WatchEventKind {
    Created,
    Changed,
    Deleted,
}

/// Ground-truth state of the simulated workspace and editor buffers.
pub struct SimWorld {
    pub root: PathBuf,
    pub ext_inc: PathBuf,
    pub disk: BTreeMap<FileSlot, String>,
    pub buffers: BTreeMap<FileSlot, String>,
    pub pending_watch: Vec<WatchEvent>,
    pub watching_files: bool,
}

impl SimWorld {
    /// Initialize a workspace on disk with `oxabl.toml` and baseline ABL files.
    pub fn initialize(base_dir: &Path) -> Self {
        let root = base_dir.join("workspace");
        let ext_inc = base_dir.join("ext_inc");
        std::fs::create_dir_all(&root).expect("create workspace root");
        std::fs::create_dir_all(&ext_inc).expect("create external include dir");
        std::fs::write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"dst\"\n\
             [workspace.sources]\ninclude_paths = [\".\", \"../ext_inc\"]\n",
        )
        .expect("write oxabl.toml");

        let mut world = SimWorld {
            root,
            ext_inc,
            disk: BTreeMap::new(),
            buffers: BTreeMap::new(),
            pending_watch: Vec::new(),
            watching_files: true,
        };

        // Seed the core files so every cross-file feature is active immediately.
        let initial: [(FileSlot, u8); 12] = [
            (FileSlot::AlphaP, 0),
            (FileSlot::BetaP, 0),
            (FileSlot::CallerP, 0),
            (FileSlot::ConsumerP, 0),
            (FileSlot::ProducerP, 0),
            (FileSlot::BaseCls, 0),
            (FileSlot::SubACls, 0),
            (FileSlot::SubBCls, 0),
            (FileSlot::CommonI, 0),
            (FileSlot::NestedI, 0),
            (FileSlot::ExtTopI, 0),
            (FileSlot::ExtLeafI, 0),
        ];
        for (slot, variant) in initial {
            let text = slot.render(variant);
            let path = slot.abs_path(&world.root);
            std::fs::write(&path, &text).expect("write initial file");
            world.disk.insert(slot, text);
        }
        world
    }

    /// Effective text of `slot` as an analysis sees it (open buffer over disk).
    pub fn effective_text(&self, slot: FileSlot) -> Option<&str> {
        self.buffers
            .get(&slot)
            .or_else(|| self.disk.get(&slot))
            .map(String::as_str)
    }

    /// Slots that currently exist either on disk or as an open buffer.
    pub fn existing_slots(&self) -> Vec<FileSlot> {
        FileSlot::ALL
            .into_iter()
            .filter(|slot| self.disk.contains_key(slot) || self.buffers.contains_key(slot))
            .collect()
    }

    /// Compute the transitive include paths referenced by `slot` as
    /// `buffer_dependencies` sees them: `slot` uses its open buffer text, and
    /// included files are read from disk (`db.config().fs`).
    pub fn expected_buffer_dependencies(&self, slot: FileSlot) -> BTreeSet<PathBuf> {
        let mut out = BTreeSet::new();
        let Some(root_text) = self.effective_text(slot) else {
            return out;
        };
        let mut stack = direct_includes_in(root_text);
        let mut visited = BTreeSet::new();
        visited.insert(slot);
        while let Some(inc_slot) = stack.pop() {
            if !visited.insert(inc_slot) {
                continue;
            }
            let Some(text) = self.disk.get(&inc_slot) else {
                continue;
            };
            out.insert(inc_slot.abs_path(&self.root));
            stack.extend(direct_includes_in(text));
        }
        out
    }

    /// The root files whose analysis uses a built-in type: the root names one in its own text,
    /// or an include that it expands does (each text is the open buffer, else the disk text, as
    /// the workspace pass reads it). The pass lists the files on disk, so a file that only an
    /// open buffer holds has no fact. The workspace files write a built-in type as
    /// `Progress.Lang.<Name>` and nothing else spells one.
    pub fn expected_built_in_users(&self) -> BTreeSet<FileSlot> {
        let names_one = |text: &str| text.contains("Progress.Lang.");
        let mut users = BTreeSet::new();
        for &slot in self.disk.keys() {
            if slot.is_include() || !slot.is_in_root() {
                continue;
            }
            let Some(text) = self.effective_text(slot) else {
                continue;
            };
            let mut found = names_one(text);
            let mut stack = direct_includes_in(text);
            let mut visited = BTreeSet::new();
            while !found && let Some(include) = stack.pop() {
                if !visited.insert(include) {
                    continue;
                }
                if let Some(text) = self.effective_text(include) {
                    found = names_one(text);
                    stack.extend(direct_includes_in(text));
                }
            }
            if found {
                users.insert(slot);
            }
        }
        users
    }

    /// Whether `path` would be retained by the `WatchScope` rule:
    /// inside `root`, inside `ext_inc`, or read/depended on by the session.
    pub fn watch_scope_retains(&self, path: &Path, read_or_dep: &dyn Fn(&Path) -> bool) -> bool {
        path.starts_with(&self.root) || path.starts_with(&self.ext_inc) || read_or_dep(path)
    }
}

fn direct_includes_in(text: &str) -> Vec<FileSlot> {
    let mut found = Vec::new();
    for (needle, slot) in [
        ("{common.i}", FileSlot::CommonI),
        ("{nested.i}", FileSlot::NestedI),
        ("{ext_top.i}", FileSlot::ExtTopI),
        ("{ext_leaf.i}", FileSlot::ExtLeafI),
    ] {
        if text.contains(needle) {
            found.push(slot);
        }
    }
    found
}
