//! The answers to the questions of a stopped program: `list variables`, `list parameters`,
//! `list buffers`, `list temp-tables`, `list datasets`, `GET-FIELDS`, `GET-ARRAY`,
//! `GET-CLASS-INFO` and `show watch`. Written from `docs/design/debugger.md`; it shares no code
//! with `oxabl_debug`.
//!
//! The questions are about the selected frame: `ctx` is its index in the stack of the machine,
//! and `None` is a frame that has no data (the wrapper).

use super::data::{Loc, Slot};
use super::declare::{BufferEntry, Visibility, is_class_type};
use super::machine::Machine;
use super::val::{Val, holds_object, wire, wrap_rows};

const OBJECT_CLASS: &str = "Progress.Lang.Object";
const UNAVAILABLE: &str = "** Unavailable **";

fn reply(code: &str, rows: &str) -> String {
    wrap_rows(&format!("{code};\n{rows}\0"))
}

// The class of an object value, for the text `<id>  (Class <name>)`.
fn value_text(machine: &Machine, value: &Val) -> String {
    match value {
        Val::Obj(id) => wire(value, machine.object_class(*id)),
        other => wire(other, None),
    }
}

// An array, an object and a property with a getter only are read-only in the frames, a scalar
// is not.
fn access_of(slot: &Slot) -> &'static str {
    if slot.extent > 0 || holds_object(&slot.ty) || slot.counter.is_some() {
        "R"
    } else {
        "RW"
    }
}

/// Where a member lives: its object, its layer and its place in the layer. Reading a member that
/// has a getter runs it.
#[derive(Clone, Copy)]
struct Owner {
    object: usize,
    layer: usize,
    slot: usize,
}

fn shown_value(machine: &Machine, slot: &Slot, owner: Option<Owner>) -> String {
    if slot.extent > 0 {
        // Observed: listing an array property runs no getter.
        return format!("[{}]", slot.extent);
    }
    if let Some(owner) = owner
        && let Some(value) = machine.read_member(owner.object, owner.layer, owner.slot)
    {
        return value_text(machine, &value);
    }
    value_text(machine, slot.values.first().unwrap_or(&Val::Unknown))
}

fn variable_row(machine: &Machine, slot: &Slot, owner: Option<Owner>) -> String {
    let (ty, class) = if is_class_type(&slot.ty) {
        (OBJECT_CLASS, slot.ty.as_str())
    } else {
        (slot.ty.as_str(), "?")
    };
    format!(
        "{};{ty};{class};{};{};{};{};\n",
        slot.name,
        if slot.property { "P" } else { "V" },
        slot.extent,
        access_of(slot),
        shown_value(machine, slot, owner)
    )
}

// The members of the object of a frame that its code can see: the members of its own class and
// the members of its bases that are not private.
fn visible_members<'a>(machine: &'a Machine, id: u32, own_class: &str) -> Vec<(Owner, &'a Slot)> {
    let Some(object) = machine.world.object_index(id) else {
        return Vec::new();
    };
    let mut out = Vec::new();
    // The members of the class of the frame and of its bases: a method of a base class does not
    // list the members of a derived class of its object (observed on 12.8.9).
    let top = machine.world.objects[object]
        .layers
        .iter()
        .position(|entry| entry.class == own_class)
        .unwrap_or(usize::MAX);
    for (layer, entry) in machine.world.objects[object].layers.iter().enumerate() {
        if layer > top {
            break;
        }
        for (index, slot) in entry.slots.iter().enumerate() {
            if slot.visibility != Visibility::Private || entry.class == own_class {
                let owner = Owner {
                    object,
                    layer,
                    slot: index,
                };
                out.push((owner, slot));
            }
        }
    }
    out
}

fn class_of_source(machine: &Machine, ctx: usize) -> String {
    machine.stack.get(ctx).map_or_else(String::new, |frame| {
        machine.sources[frame.source]
            .class_name
            .clone()
            .unwrap_or_default()
    })
}

pub fn list_variables(machine: &Machine, ctx: Option<usize>) -> String {
    let mut rows = String::new();
    let Some((ctx, frame)) = ctx.and_then(|ctx| Some((ctx, machine.stack.get(ctx)?))) else {
        return reply("MSG_VARIABLES", &rows);
    };
    for slot in frame.locals.iter().filter(|slot| slot.mode.is_none()) {
        rows.push_str(&variable_row(machine, slot, None));
    }
    if let Some(id) = frame.this {
        for name in ["Next-Sibling", "Prev-Sibling"] {
            rows.push_str(&format!("{name};{OBJECT_CLASS};{OBJECT_CLASS};P;0;R;?;\n"));
        }
        let own = class_of_source(machine, ctx);
        for (owner, slot) in visible_members(machine, id, &own) {
            rows.push_str(&variable_row(machine, slot, Some(owner)));
        }
    } else if machine.sources[frame.source].class_name.is_none() {
        for slot in machine
            .world
            .programs
            .get(&frame.source)
            .into_iter()
            .flatten()
        {
            rows.push_str(&variable_row(machine, slot, None));
        }
    }
    reply("MSG_VARIABLES", &rows)
}

pub fn list_parameters(machine: &Machine, ctx: Option<usize>) -> String {
    let mut rows = String::new();
    let frame = ctx.and_then(|ctx| machine.stack.get(ctx));
    for slot in frame.iter().flat_map(|frame| &frame.locals) {
        let Some(mode) = &slot.mode else { continue };
        if mode.ends_with("TABLE") {
            rows.push_str(&format!("{mode};{};UNKNOWN;0;R;...;\n", slot.name));
            continue;
        }
        let ty = if is_class_type(&slot.ty) {
            OBJECT_CLASS
        } else {
            slot.ty.as_str()
        };
        rows.push_str(&format!(
            "{mode};{};{ty};{};{};{};\n",
            slot.name,
            slot.extent,
            access_of(slot),
            shown_value(machine, slot, None)
        ));
    }
    reply("MSG_PARAMETERS", &rows)
}

pub fn list_buffers(machine: &Machine, ctx: Option<usize>) -> String {
    let mut rows = String::new();
    if let Some(frame) = ctx.and_then(|ctx| machine.stack.get(ctx)) {
        for entry in &machine.sources[frame.source].decls.buffer_order {
            match entry {
                BufferEntry::Implicit(name) => {
                    rows.push_str(&format!("{name};IMPLICIT TEMP-TABLE ;\n"));
                }
                BufferEntry::Explicit { name, table } => {
                    rows.push_str(&format!("{name};EXPLICIT TEMP-TABLE (for {table});\n"));
                }
            }
        }
    }
    reply("MSG_BUFFERS", &rows)
}

pub fn list_temp_tables(machine: &Machine, ctx: Option<usize>) -> String {
    let mut rows = String::new();
    if let Some(frame) = ctx.and_then(|ctx| machine.stack.get(ctx)) {
        for table in &machine.sources[frame.source].decls.tables {
            rows.push_str(&format!("{};TEMP-TABLE;\n", table.name));
        }
    }
    reply("MSG_TEMPTABLES", &rows)
}

pub fn list_datasets(machine: &Machine, ctx: Option<usize>) -> String {
    let mut rows = String::new();
    if let Some(frame) = ctx.and_then(|ctx| machine.stack.get(ctx)) {
        for dataset in &machine.sources[frame.source].decls.datasets {
            rows.push_str(&format!("{};DATASET;\n", dataset.name));
        }
    }
    reply("MSG_DATASETS", &rows)
}

/// `GET-FIELDS buffer`: the fields of the current record. A buffer with no record, or an
/// explicit buffer, shows `** Unavailable **`.
pub fn get_fields(machine: &Machine, ctx: Option<usize>, buffer: &str) -> String {
    let error = format!("MSG_FIELDS_ERR;{buffer} is an invalid buffer reference\n\0");
    let Some(frame) = ctx.and_then(|ctx| machine.stack.get(ctx)) else {
        return error;
    };
    let decls = &machine.sources[frame.source].decls;
    let Some(table) = decls.table_of_buffer(buffer) else {
        return error;
    };
    let table_index = decls
        .tables
        .iter()
        .position(|entry| entry.name == table.name)
        .unwrap_or(0);
    let record = match decls.table(buffer) {
        Some(_) => machine.world.records.get(&(frame.source, table_index)),
        None => None,
    };
    let mut rows = String::new();
    for (index, (name, ty)) in table.fields.iter().enumerate() {
        match record.and_then(|record| record.get(index)) {
            Some(value) => rows.push_str(&format!("{name};{ty};RW;{};\n", wire(value, None))),
            None => rows.push_str(&format!("{name};{ty};R;{UNAVAILABLE};\n")),
        }
    }
    wrap_rows(&format!("MSG_FIELDS;{buffer};\n{rows}\0"))
}

/// `GET-ARRAY expression`.
pub fn get_array(machine: &Machine, ctx: Option<usize>, expression: &str) -> String {
    let error = format!(
        "MSG_ARRAY_ERR;{expression} is not an array, is not in scope, or is ambiguous;\n\0"
    );
    let Some(ctx) = ctx else { return error };
    let Some((loc, 0)) = machine.locate(expression, ctx) else {
        return error;
    };
    let Some(slot) = machine.slot(loc).filter(|slot| slot.extent > 0) else {
        return error;
    };
    // Observed: `GET-ARRAY` of an array property runs its indexed getter once for each item.
    if let Loc::Member {
        object,
        layer,
        slot: place,
    } = loc
    {
        for _ in 0..slot.extent {
            machine.read_member(object, layer, place);
        }
    }
    let mut rows = String::new();
    for (index, value) in slot.values.iter().enumerate() {
        rows.push_str(&format!(
            "{};W;{};\n",
            index + 1,
            value_text(machine, value)
        ));
    }
    wrap_rows(&format!("MSG_ARRAY;{expression};\n{rows}\0"))
}

fn member_row(machine: &Machine, slot: &Slot, owner: Owner) -> String {
    format!(
        "{};{};{};{};{};{};",
        if slot.property { "P" } else { "V" },
        slot.name,
        slot.ty,
        slot.visibility.code(),
        access_of(slot),
        shown_value(machine, slot, Some(owner))
    )
}

// The class of an expression that names an object, and the object: the type that the variable
// or member declares, which is what the AVM shows at depth 0.
fn object_of(machine: &Machine, ctx: usize, expression: &str) -> Option<(String, u32)> {
    let (loc, elem) = machine.locate(expression, ctx)?;
    let Val::Obj(id) = machine.read(loc, elem)? else {
        return None;
    };
    let ty = match loc {
        Loc::Field { .. } => return None,
        other => machine.slot(other)?.ty.clone(),
    };
    Some((ty, id))
}

// The classes from a type to the root, the type first.
fn chain_of(machine: &Machine, id: u32, ty: &str) -> Vec<String> {
    let Some(at) = machine.world.object_index(id) else {
        return vec![ty.to_string(), OBJECT_CLASS.to_string()];
    };
    let layers = &machine.world.objects[at].layers;
    let mut chain: Vec<String> = layers
        .iter()
        .rev()
        .map(|layer| layer.class.clone())
        .collect();
    if let Some(from) = chain.iter().position(|class| class == ty) {
        chain.drain(..from);
    }
    chain.push(OBJECT_CLASS.to_string());
    chain
}

/// `GET-CLASS-INFO expression [DEPTH n]`.
pub fn get_class_info(
    machine: &Machine,
    ctx: Option<usize>,
    expression: &str,
    depth: usize,
) -> String {
    let error = format!("MSG_CLASSINFO_ERR;{expression} is an invalid object reference\n\0");
    let Some(ctx) = ctx else { return error };
    let Some((ty, id)) = object_of(machine, ctx, expression) else {
        return error;
    };
    let chain = chain_of(machine, id, &ty);
    let Some(class) = chain.get(depth) else {
        return error;
    };
    let base = chain.get(depth + 1);
    let mut text = format!(
        "MSG_CLASSINFO;{depth};{expression};{class};{};{};",
        if base.is_some() { "Y" } else { "N" },
        base.map_or("NULL", String::as_str)
    );
    if base.is_none() && class == OBJECT_CLASS {
        text.push_str(&format!(
            "P;Next-Sibling;{OBJECT_CLASS};1;R;?;P;Prev-Sibling;{OBJECT_CLASS};1;R;?;"
        ));
    } else {
        text.push_str(&members_of(machine, id, class));
    }
    wrap_rows(&format!("{text}\n\0"))
}

// The members that a class declares: properties and variables, by access code.
fn members_of(machine: &Machine, id: u32, class: &str) -> String {
    let Some(object) = machine.world.object_index(id) else {
        return String::new();
    };
    let Some(layer) = machine.world.objects[object]
        .layers
        .iter()
        .position(|layer| layer.class == class)
    else {
        return String::new();
    };
    let mut slots: Vec<(usize, &Slot)> = machine.world.objects[object].layers[layer]
        .slots
        .iter()
        .enumerate()
        .collect();
    slots.sort_by_key(|(_, slot)| slot.visibility.code());
    slots
        .into_iter()
        .map(|(slot, entry)| {
            let owner = Owner {
                object,
                layer,
                slot,
            };
            member_row(machine, entry, owner)
        })
        .collect()
}

// A watched expression: its type, access and value in the selected frame.
pub(super) fn watched(
    machine: &Machine,
    ctx: Option<usize>,
    expression: &str,
) -> (String, &'static str, String) {
    let unknown = ("UNKNOWN".to_string(), "R", UNAVAILABLE.to_string());
    let Some(ctx) = ctx else { return unknown };
    if let Some(found) = dataset_attribute(machine, ctx, expression) {
        return found;
    }
    let Some((loc, elem)) = machine.locate(expression, ctx) else {
        return unknown;
    };
    // Reading a property runs its getter, as the AVM's `watch` does.
    let value = match loc {
        Loc::Member {
            object,
            layer,
            slot,
        } => machine
            .read_member(object, layer, slot)
            .filter(|_| elem == 0),
        _ => None,
    }
    .or_else(|| machine.read(loc, elem));
    let Some(value) = value else {
        return unknown;
    };
    let ty = match loc {
        Loc::Field { .. } => field_type(machine, ctx, expression),
        other => machine.slot(other).map(|slot| slot.ty.clone()),
    };
    let ty = ty.unwrap_or_else(|| "UNKNOWN".to_string());
    // A property that has a getter only is read-only.
    let access = match machine.slot(loc) {
        Some(slot) if slot.counter.is_some() => "R",
        _ => "RW",
    };
    (ty, access, value_text(machine, &value))
}

pub(super) fn field_type(machine: &Machine, ctx: usize, expression: &str) -> Option<String> {
    let (buffer, field) = expression.split_once('.')?;
    let source = machine.stack.get(ctx)?.source;
    let table = machine.sources[source].decls.table_of_buffer(buffer)?;
    table
        .fields
        .iter()
        .find(|(name, _)| name.eq_ignore_ascii_case(field))
        .map(|(_, ty)| ty.clone())
}

// `dataset:NUM-BUFFERS` and the other attributes that the AVM reads from a dataset name.
fn dataset_attribute(
    machine: &Machine,
    ctx: usize,
    expression: &str,
) -> Option<(String, &'static str, String)> {
    let (name, attribute) = expression.split_once(':')?;
    let source = machine.stack.get(ctx)?.source;
    let dataset = machine.sources[source]
        .decls
        .datasets
        .iter()
        .find(|dataset| dataset.name.eq_ignore_ascii_case(name))?;
    let (ty, value) = match attribute.to_ascii_uppercase().as_str() {
        "NUM-BUFFERS" => ("INTEGER", dataset.tables.len().to_string()),
        "NUM-RELATIONS" => ("INTEGER", dataset.relations.to_string()),
        "ERROR" => ("LOGICAL", "no".to_string()),
        "NAME" => ("CHARACTER", wire(&Val::Str(dataset.name.clone()), None)),
        _ => return None,
    };
    Some((ty.to_string(), "RW", value))
}

/// `show watch`: every watched expression, read in the selected frame.
pub fn show_watch(machine: &Machine, ctx: Option<usize>) -> String {
    let mut rows = String::new();
    for (index, expression) in machine.world.watches.iter().enumerate() {
        let (ty, access, value) = watched(machine, ctx, expression);
        rows.push_str(&format!(
            "{};{expression};{ty};0;{access};{value};\n",
            index + 1
        ));
    }
    reply("MSG_WATCHPOINTS", &rows)
}
