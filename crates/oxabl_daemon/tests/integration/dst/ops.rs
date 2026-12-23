//! Weighted operation generator for daemon deterministic simulation testing.

use super::rng::SimRng;
use super::world::{FileSlot, SimWorld};

/// How queued `didChangeWatchedFiles` events are delivered to the daemon.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WatchDelivery {
    /// Deliver every queued watch event in order.
    All,
    /// Deliver only the first queued event, leaving the rest delayed.
    PartialFirst,
    /// Deliver queued events in reversed order.
    Reversed,
    /// Deliver every queued event twice (duplicate notifications).
    Duplicated,
}

/// Which cancellation path to exercise in-process.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CancelKind {
    /// Displace a held workspace pass with a concurrent buffer edit.
    PassEditRace,
    /// Cancel a references query via its `AtomicBool` cancel flag.
    CancelledReferences,
    /// Cancel a subtype hierarchy query via its `AtomicBool` cancel flag.
    CancelledSubtypes,
    /// Trigger a `salsa::Cancelled` unwind on a snapshot via a concurrent write.
    SalsaWriteCancel,
}

/// One deterministic step in a daemon simulation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SimOp {
    OpenBuffer {
        slot: FileSlot,
        unsaved_variant: Option<u8>,
    },
    EditBuffer {
        slot: FileSlot,
        variant: u8,
    },
    SaveBuffer {
        slot: FileSlot,
    },
    CloseBuffer {
        slot: FileSlot,
    },
    WriteDisk {
        slot: FileSlot,
        variant: u8,
    },
    DeleteDisk {
        slot: FileSlot,
    },
    RenameDisk {
        from: FileSlot,
        to: FileSlot,
    },
    DeliverWatch {
        mode: WatchDelivery,
    },
    ToggleFileWatch,
    QueryImpact {
        slot: FileSlot,
    },
    QuerySymbols {
        needle: &'static str,
    },
    QueryReferences {
        slot: FileSlot,
    },
    QueryIncomingCalls {
        slot: FileSlot,
    },
    QuerySubtypes {
        slot: FileSlot,
    },
    QueryCompletion {
        slot: FileSlot,
    },
    QueryOutline {
        slot: FileSlot,
    },
    CancelInFlight {
        kind: CancelKind,
    },
    Reindex,
    /// The daemon ends and a new one starts from the store of the workspace
    /// index. It hears of no change that was made before it started.
    Restart {
        /// The editor opens its buffers again.
        keep_buffers: bool,
    },
}

const SYMBOL_NEEDLES: [&str; 6] = ["", "Run", "Base", "Sub", "alpha", "Do"];

/// Draw one valid operation given the current `world` state.
pub fn generate_op(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    if rng.gen_bool(1, 16) {
        return SimOp::Restart {
            keep_buffers: rng.gen_bool(1, 2),
        };
    }
    let roll = rng.gen_range(100);
    if roll < 14 {
        return gen_open_buffer(rng, world);
    }
    if roll < 30 {
        return gen_edit_buffer(rng, world);
    }
    if roll < 36 {
        return gen_save_buffer(rng, world);
    }
    if roll < 43 {
        return gen_close_buffer(rng, world);
    }
    if roll < 54 {
        return gen_write_disk(rng, world);
    }
    if roll < 59 {
        return gen_delete_disk(rng, world);
    }
    if roll < 63 {
        return gen_rename_disk(rng, world);
    }
    if roll < 71 {
        return gen_deliver_watch(rng, world);
    }
    if roll < 73 {
        return SimOp::ToggleFileWatch;
    }
    if roll < 79 {
        let existing = world.existing_slots();
        let slot = *rng.choose(&existing);
        return SimOp::QueryImpact { slot };
    }
    if roll < 83 {
        let needle = *rng.choose(&SYMBOL_NEEDLES);
        return SimOp::QuerySymbols { needle };
    }
    if roll < 87 {
        let slot = *rng.choose(&FileSlot::PROCEDURES);
        return SimOp::QueryReferences { slot };
    }
    if roll < 90 {
        let slot = *rng.choose(&FileSlot::PROCEDURES);
        return SimOp::QueryIncomingCalls { slot };
    }
    if roll < 93 {
        let slot = if rng.gen_bool(1, 2) {
            FileSlot::BaseCls
        } else {
            FileSlot::SubACls
        };
        return SimOp::QuerySubtypes { slot };
    }
    if roll < 96 {
        return gen_completion_or_outline(rng, world);
    }
    if roll < 99 {
        let kind = *rng.choose(&[
            CancelKind::PassEditRace,
            CancelKind::CancelledReferences,
            CancelKind::CancelledSubtypes,
            CancelKind::SalsaWriteCancel,
        ]);
        return SimOp::CancelInFlight { kind };
    }
    SimOp::Reindex
}

fn gen_open_buffer(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    let closed: Vec<FileSlot> = FileSlot::ALL
        .into_iter()
        .filter(|s| !world.buffers.contains_key(s))
        .collect();
    if closed.is_empty() {
        return gen_edit_buffer(rng, world);
    }
    let slot = *rng.choose(&closed);
    let unsaved_variant = if !world.disk.contains_key(&slot) || rng.gen_bool(1, 3) {
        Some(rng.gen_range(FileSlot::VARIANTS) as u8)
    } else {
        None
    };
    SimOp::OpenBuffer {
        slot,
        unsaved_variant,
    }
}

fn gen_edit_buffer(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    let open: Vec<FileSlot> = world.buffers.keys().copied().collect();
    if open.is_empty() {
        return gen_open_buffer(rng, world);
    }
    let slot = *rng.choose(&open);
    SimOp::EditBuffer {
        slot,
        variant: rng.gen_range(FileSlot::VARIANTS) as u8,
    }
}

fn gen_save_buffer(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    let open: Vec<FileSlot> = world.buffers.keys().copied().collect();
    if open.is_empty() {
        return gen_open_buffer(rng, world);
    }
    SimOp::SaveBuffer {
        slot: *rng.choose(&open),
    }
}

fn gen_close_buffer(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    let open: Vec<FileSlot> = world.buffers.keys().copied().collect();
    if open.is_empty() {
        return gen_open_buffer(rng, world);
    }
    SimOp::CloseBuffer {
        slot: *rng.choose(&open),
    }
}

fn gen_write_disk(rng: &mut SimRng, _world: &SimWorld) -> SimOp {
    let slot = *rng.choose(&FileSlot::ALL);
    SimOp::WriteDisk {
        slot,
        variant: rng.gen_range(FileSlot::VARIANTS) as u8,
    }
}

fn gen_delete_disk(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    let deletable: Vec<FileSlot> = FileSlot::MUTABLE_LIFECYCLE
        .into_iter()
        .filter(|s| world.disk.contains_key(s))
        .collect();
    if deletable.is_empty() {
        return gen_write_disk(rng, world);
    }
    SimOp::DeleteDisk {
        slot: *rng.choose(&deletable),
    }
}

fn gen_rename_disk(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    // Rename between TempP and BetaP, or ExtraCls and SubBCls (same extension).
    let pairs = [
        (FileSlot::TempP, FileSlot::BetaP),
        (FileSlot::BetaP, FileSlot::TempP),
        (FileSlot::ExtraCls, FileSlot::SubBCls),
        (FileSlot::SubBCls, FileSlot::ExtraCls),
    ];
    let candidates: Vec<(FileSlot, FileSlot)> = pairs
        .into_iter()
        .filter(|(from, to)| world.disk.contains_key(from) && !world.disk.contains_key(to))
        .collect();
    if candidates.is_empty() {
        return gen_delete_disk(rng, world);
    }
    let (from, to) = *rng.choose(&candidates);
    SimOp::RenameDisk { from, to }
}

fn gen_deliver_watch(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    if world.pending_watch.is_empty() {
        let existing = world.existing_slots();
        return SimOp::QueryImpact {
            slot: *rng.choose(&existing),
        };
    }
    let mode = *rng.choose(&[
        WatchDelivery::All,
        WatchDelivery::PartialFirst,
        WatchDelivery::Reversed,
        WatchDelivery::Duplicated,
    ]);
    SimOp::DeliverWatch { mode }
}

fn gen_completion_or_outline(rng: &mut SimRng, world: &SimWorld) -> SimOp {
    let open: Vec<FileSlot> = world
        .buffers
        .keys()
        .copied()
        .filter(|s| !s.is_include())
        .collect();
    if open.is_empty() {
        return gen_open_buffer(rng, world);
    }
    let slot = *rng.choose(&open);
    if rng.gen_bool(1, 2) {
        SimOp::QueryCompletion { slot }
    } else {
        SimOp::QueryOutline { slot }
    }
}
