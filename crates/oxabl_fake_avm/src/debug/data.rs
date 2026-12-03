//! The data of the fake's model: the values of variables, parameters, class members and the
//! current record of each temp-table, and the rules that read and write them. Names are found as
//! the AVM finds them in a frame: the locals of the unit, the members of `THIS-OBJECT`, then the
//! variables of the program.

use std::cell::RefCell;
use std::collections::HashMap;

use super::declare::{Param, Var, Visibility};
use super::machine::Machine;
use super::val::{Val, arithmetic, coerce, default_of, literal};

/// A variable, a parameter or a class member, with its values (one for a scalar).
#[derive(Debug, Clone)]
pub struct Slot {
    pub name: String,
    pub ty: String,
    pub extent: usize,
    pub visibility: Visibility,
    pub property: bool,
    /// The layer and slot of the variable that the getter of this property counts its reads in:
    /// a variable of the class of the property or of one of its base classes.
    pub counter: Option<(usize, usize)>,
    /// The layer and slot of the variable that the setter of this property counts its runs in.
    pub setter: Option<(usize, usize)>,
    pub values: Vec<Val>,
    /// The mode of a parameter.
    pub mode: Option<String>,
}

fn initial_of(var: &Var) -> Val {
    let default = default_of(&var.ty);
    match var.initial.as_deref().and_then(literal) {
        Some(value) if var.extent == 0 => coerce(value, &var.ty),
        _ => default,
    }
}

impl Slot {
    pub fn from_var(var: &Var) -> Slot {
        Slot {
            name: var.name.clone(),
            ty: var.ty.clone(),
            extent: var.extent,
            visibility: var.visibility,
            property: var.property,
            counter: None,
            setter: None,
            values: vec![initial_of(var); var.extent.max(1)],
            mode: None,
        }
    }

    pub fn from_param(param: &Param, value: Option<Val>) -> Slot {
        let default = default_of(&param.ty);
        Slot {
            name: param.name.clone(),
            ty: param.ty.clone(),
            extent: param.extent,
            visibility: Visibility::Public,
            property: false,
            counter: None,
            setter: None,
            values: vec![value.unwrap_or(default); param.extent.max(1)],
            mode: Some(param.mode.clone()),
        }
    }
}

/// The members that one class of an object's chain declares.
#[derive(Debug, Clone)]
pub struct Layer {
    pub class: String,
    pub slots: Vec<Slot>,
}

#[derive(Debug, Clone)]
pub struct Object {
    pub id: u32,
    /// The root class first, the class of the object last.
    pub layers: Vec<Layer>,
}

impl Object {
    pub fn class(&self) -> &str {
        self.layers
            .last()
            .map_or("Progress.Lang.Object", |l| &l.class)
    }
}

/// Where a value lives.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Loc {
    Local {
        frame: usize,
        slot: usize,
    },
    Program {
        source: usize,
        slot: usize,
    },
    Member {
        object: usize,
        layer: usize,
        slot: usize,
    },
    Field {
        source: usize,
        table: usize,
        field: usize,
    },
}

const OBJECT_ID_FIRST: u32 = 1002;

#[derive(Debug, Default)]
pub struct World {
    pub objects: Vec<Object>,
    pub programs: HashMap<usize, Vec<Slot>>,
    // The current record of a table, by source and table index.
    pub records: HashMap<(usize, usize), Vec<Val>>,
    pub watches: Vec<String>,
    pub handle_objs: Vec<super::handle::HandleObj>,
    // The getters that the last answer ran: (object, layer, counter slot). `settle_getters`
    // counts them once the answer is built, so a row that lists the counter shows the value
    // from before the answer, as the AVM's rows do.
    pub(super) getter_runs: RefCell<Vec<(usize, usize, usize)>>,
    next_object: u32,
}

impl World {
    pub fn next_object_id(&mut self) -> u32 {
        let id = OBJECT_ID_FIRST + self.next_object;
        self.next_object += 1;
        id
    }

    pub fn object_index(&self, id: u32) -> Option<usize> {
        self.objects.iter().position(|object| object.id == id)
    }
}

// Splits a path at the `:` that are outside brackets.
fn segments(path: &str) -> Vec<&str> {
    let mut out = Vec::new();
    let mut depth = 0_u32;
    let mut start = 0;
    for (at, character) in path.char_indices() {
        match character {
            '[' => depth += 1,
            ']' => depth = depth.saturating_sub(1),
            ':' if depth == 0 => {
                out.push(&path[start..at]);
                start = at + 1;
            }
            _ => {}
        }
    }
    out.push(&path[start..]);
    out
}

// `name[expr]` as the name and the text of the index.
fn split_index(segment: &str) -> (&str, Option<&str>) {
    match segment.split_once('[') {
        Some((name, rest)) => (name, rest.strip_suffix(']')),
        None => (segment, None),
    }
}

impl Machine {
    /// Reads the value of an expression: a literal, a path, or `a op b`.
    pub fn eval(&self, text: &str, ctx: usize) -> Option<Val> {
        let parts = super::statement::tokens(text);
        match parts.as_slice() {
            [one] => self.atom(one, ctx),
            [left, op, right] => arithmetic(&self.atom(left, ctx)?, op, &self.atom(right, ctx)?),
            _ => None,
        }
    }

    fn atom(&self, text: &str, ctx: usize) -> Option<Val> {
        if let Some(value) = literal(text) {
            return Some(value);
        }
        let (loc, elem) = self.locate(text, ctx)?;
        self.read(loc, elem)
    }

    /// The slot of a location.
    pub fn slot(&self, loc: Loc) -> Option<&Slot> {
        match loc {
            Loc::Local { frame, slot } => self.stack.get(frame)?.locals.get(slot),
            Loc::Program { source, slot } => self.world.programs.get(&source)?.get(slot),
            Loc::Member {
                object,
                layer,
                slot,
            } => self
                .world
                .objects
                .get(object)?
                .layers
                .get(layer)?
                .slots
                .get(slot),
            Loc::Field { .. } => None,
        }
    }

    pub fn read(&self, loc: Loc, elem: usize) -> Option<Val> {
        if let Loc::Field {
            source,
            table,
            field,
        } = loc
        {
            return self
                .world
                .records
                .get(&(source, table))?
                .get(field)
                .cloned();
        }
        self.slot(loc)?.values.get(elem).cloned()
    }

    fn slot_mut(&mut self, loc: Loc) -> Option<&mut Slot> {
        match loc {
            Loc::Local { frame, slot } => self.stack.get_mut(frame)?.locals.get_mut(slot),
            Loc::Program { source, slot } => self.world.programs.get_mut(&source)?.get_mut(slot),
            Loc::Member {
                object,
                layer,
                slot,
            } => self
                .world
                .objects
                .get_mut(object)?
                .layers
                .get_mut(layer)?
                .slots
                .get_mut(slot),
            Loc::Field { .. } => None,
        }
    }

    /// Writes a value, as the type of the place holds it. `false` when there is no such place.
    pub fn write(&mut self, loc: Loc, elem: usize, value: Val) -> bool {
        if let Loc::Field {
            source,
            table,
            field,
        } = loc
        {
            let Some(cell) = self
                .world
                .records
                .get_mut(&(source, table))
                .and_then(|record| record.get_mut(field))
            else {
                return false;
            };
            *cell = value;
            return true;
        }
        let Some(slot) = self.slot_mut(loc) else {
            return false;
        };
        let value = coerce(value, &slot.ty);
        match slot.values.get_mut(elem) {
            Some(cell) => {
                *cell = value;
                true
            }
            None => false,
        }
    }

    // The name in the frame `ctx`: its locals, the members of its object, the variables of its
    // program (a class has members and no program variables).
    // `skip_parameters` is the word `VARIABLE` of `assign`, which finds a local or a variable of
    // the program and never a parameter (observed on 12.8.9: with a parameter and a variable of
    // the program named `p`, `assign VARIABLE p` set the variable, and `display p` read the
    // parameter).
    fn find_name(&self, name: &str, ctx: usize, skip_parameters: bool) -> Option<Loc> {
        let frame = self.stack.get(ctx)?;
        if let Some(slot) = frame.locals.iter().position(|slot| {
            slot.name.eq_ignore_ascii_case(name) && !(skip_parameters && slot.mode.is_some())
        }) {
            return Some(Loc::Local { frame: ctx, slot });
        }
        if let Some(id) = frame.this {
            return self.find_lexical_member(id, name, frame.source);
        }
        let slots = self.world.programs.get(&frame.source)?;
        let slot = slots
            .iter()
            .position(|slot| slot.name.eq_ignore_ascii_case(name))?;
        Some(Loc::Program {
            source: frame.source,
            slot,
        })
    }

    fn find_member(&self, id: u32, name: &str) -> Option<Loc> {
        self.find_member_up_to(id, name, usize::MAX)
    }

    // A plain name in a method is read in the class of the method: the members of a derived
    // class are not in its scope (observed on 12.8.9: in a method of a base class, `Tag` was the
    // base class's own variable while `THIS-OBJECT:Tag` was the property of the derived class).
    fn find_lexical_member(&self, id: u32, name: &str, source: usize) -> Option<Loc> {
        let own = self.sources[source].class_name.as_deref().unwrap_or("");
        let object = self.world.object_index(id)?;
        let top = self.world.objects[object]
            .layers
            .iter()
            .position(|layer| layer.class.eq_ignore_ascii_case(own))
            .unwrap_or(usize::MAX);
        self.find_member_up_to(id, name, top)
    }

    fn find_member_up_to(&self, id: u32, name: &str, top: usize) -> Option<Loc> {
        let object = self.world.object_index(id)?;
        let layers = &self.world.objects[object].layers;
        for (layer, entry) in layers.iter().enumerate().rev() {
            if layer > top {
                continue;
            }
            if let Some(slot) = entry
                .slots
                .iter()
                .position(|slot| slot.name.eq_ignore_ascii_case(name))
            {
                return Some(Loc::Member {
                    object,
                    layer,
                    slot,
                });
            }
        }
        None
    }

    fn element(&self, text: Option<&str>, ctx: usize) -> Option<usize> {
        let Some(text) = text else { return Some(0) };
        match self.eval(text, ctx)? {
            Val::Int(number) if number >= 1 => usize::try_from(number - 1).ok(),
            _ => None,
        }
    }

    /// The place that a path names in the frame `ctx`, and the element of an array.
    pub fn locate(&self, path: &str, ctx: usize) -> Option<(Loc, usize)> {
        self.locate_with(path, ctx, false)
    }

    /// The place that `assign VARIABLE` names: a parameter is not a match.
    pub fn locate_variable(&self, path: &str, ctx: usize) -> Option<(Loc, usize)> {
        self.locate_with(path, ctx, true)
    }

    fn locate_with(&self, path: &str, ctx: usize, skip_parameters: bool) -> Option<(Loc, usize)> {
        let parts = segments(path.trim());
        let (mut loc, mut elem, mut holder) =
            self.first_segment(parts.first()?, ctx, skip_parameters)?;
        for part in &parts[1..] {
            let id = match holder.take() {
                Some(id) => id,
                None => match self.read(loc, elem)? {
                    Val::Obj(id) => id,
                    _ => return None,
                },
            };
            let (name, index) = split_index(part);
            loc = self.find_member(id, name)?;
            elem = self.element(index, ctx)?;
        }
        if holder.is_some() {
            return None;
        }
        Some((loc, elem))
    }

    // The first segment: `THIS-OBJECT` (no place, only the object), `table.field`, or a name.
    fn first_segment(
        &self,
        part: &str,
        ctx: usize,
        skip_parameters: bool,
    ) -> Option<(Loc, usize, Option<u32>)> {
        if part.eq_ignore_ascii_case("THIS-OBJECT") {
            let id = self.stack.get(ctx)?.this?;
            return Some((Loc::Program { source: 0, slot: 0 }, 0, Some(id)));
        }
        if let Some((table, field)) = part.split_once('.') {
            let loc = self.find_field(table, field, ctx)?;
            return Some((loc, 0, None));
        }
        let (name, index) = split_index(part);
        let loc = self.find_name(name, ctx, skip_parameters)?;
        Some((loc, self.element(index, ctx)?, None))
    }

    fn find_field(&self, buffer: &str, field: &str, ctx: usize) -> Option<Loc> {
        let source = self.stack.get(ctx)?.source;
        let decls = &self.sources[source].decls;
        let table = decls.table_of_buffer(buffer)?;
        let table_index = decls
            .tables
            .iter()
            .position(|entry| entry.name == table.name)?;
        // An explicit buffer has no record of its own in the model.
        decls.table(buffer)?;
        let field = table
            .fields
            .iter()
            .position(|(name, _)| name.eq_ignore_ascii_case(field))?;
        Some(Loc::Field {
            source,
            table: table_index,
            field,
        })
    }

    /// `target = expression` in the frame `ctx`. `false` when the model cannot do it.
    pub fn assign(&mut self, target: &str, expression: &str, ctx: usize) -> bool {
        let Some(value) = self.eval(expression, ctx) else {
            return false;
        };
        let Some((loc, elem)) = self.locate(target, ctx) else {
            return false;
        };
        self.write(loc, elem, value)
    }

    /// `CREATE table`: a new current record with the default of each field.
    pub fn create_record(&mut self, table: &str, ctx: usize) {
        let Some(source) = self.stack.get(ctx).map(|frame| frame.source) else {
            return;
        };
        let decls = &self.sources[source].decls;
        let Some(index) = decls
            .tables
            .iter()
            .position(|entry| entry.name.eq_ignore_ascii_case(table))
        else {
            return;
        };
        let record = decls.tables[index]
            .fields
            .iter()
            .map(|(_, ty)| default_of(ty))
            .collect();
        self.world.records.insert((source, index), record);
    }

    /// The slots of a program: its variables outside every unit.
    pub fn program_slots(source: &super::source::Source) -> Vec<Slot> {
        source
            .decls
            .vars
            .iter()
            .filter(|var| var.unit == 0)
            .map(Slot::from_var)
            .collect()
    }

    /// The locals of a unit: its parameters, bound to the arguments by position, and its
    /// variables.
    pub fn unit_locals(&self, source: usize, unit: usize, args: &[Option<Val>]) -> Vec<Slot> {
        let decls = &self.sources[source].decls;
        let mut locals: Vec<Slot> = decls
            .params
            .iter()
            .filter(|param| param.unit == unit)
            .enumerate()
            .map(|(at, param)| {
                let input = param.mode.starts_with("INPUT");
                let value = args.get(at).cloned().flatten().filter(|_| input);
                Slot::from_param(param, value)
            })
            .collect();
        locals.extend(
            decls
                .vars
                .iter()
                .filter(|var| var.unit == unit && unit != 0)
                .map(Slot::from_var),
        );
        locals
    }

    /// A new object of a class, with the members of the class and of its bases. `None` when a
    /// class file is not found.
    pub fn create_object(&mut self, class: &str) -> Option<u32> {
        let mut names = Vec::new();
        let mut next = Some(class.to_string());
        for _ in 0..16 {
            let Some(name) = next.take() else { break };
            let at = self.class_source(&name)?;
            next = self.sources[at].base_class.clone();
            names.push((name, at));
        }
        let mut layers: Vec<Layer> = Vec::new();
        // The variables of each class, to find the counter of a getter or a setter: the class
        // of the property first, then its bases.
        let mut declared: Vec<Vec<&Var>> = Vec::new();
        for (name, at) in names.into_iter().rev() {
            let vars: Vec<&Var> = self.sources[at]
                .decls
                .vars
                .iter()
                .filter(|var| var.unit == 0)
                .collect();
            let slots: Vec<Slot> = vars.iter().map(|var| Slot::from_var(var)).collect();
            declared.push(vars);
            layers.push(Layer { class: name, slots });
        }
        for (layer, vars) in declared.iter().enumerate() {
            let place = |counter: &Option<String>| {
                let counter = counter.as_ref()?;
                (0..=layer).rev().find_map(|at| {
                    declared[at]
                        .iter()
                        .position(|other| other.name.eq_ignore_ascii_case(counter))
                        .map(|slot| (at, slot))
                })
            };
            for (slot, var) in layers[layer].slots.iter_mut().zip(vars) {
                slot.counter = place(&var.getter_counter);
                slot.setter = place(&var.setter_counter);
            }
        }
        let id = self.world.next_object_id();
        self.world.objects.push(Object { id, layers });
        Some(id)
    }

    /// Counts the getters that the answer just built ran.
    pub fn settle_getters(&mut self) {
        let runs: Vec<(usize, usize, usize)> =
            self.world.getter_runs.borrow_mut().drain(..).collect();
        for (object, layer, slot) in runs {
            let value = self
                .world
                .objects
                .get_mut(object)
                .and_then(|object| object.layers.get_mut(layer))
                .and_then(|layer| layer.slots.get_mut(slot))
                .and_then(|slot| slot.values.first_mut());
            if let Some(Val::Int(count)) = value {
                *count += 1;
            }
        }
    }

    /// The value that reading a slot of a member gives: what the getter of a property returns
    /// (the counter plus one, which the answer's end counts), and the stored value otherwise.
    pub fn read_member(&self, object: usize, layer: usize, slot: usize) -> Option<Val> {
        let entry = self.world.objects.get(object)?.layers.get(layer)?;
        let slot = entry.slots.get(slot)?;
        let Some((counter_layer, counter)) = slot.counter else {
            return slot.values.first().cloned();
        };
        let held = self.world.objects.get(object)?.layers.get(counter_layer)?;
        let Some(Val::Int(count)) = held.slots.get(counter)?.values.first() else {
            return None;
        };
        self.world
            .getter_runs
            .borrow_mut()
            .push((object, counter_layer, counter));
        Some(Val::Int(count + 1))
    }

    /// The class of the object with an id.
    pub fn object_class(&self, id: u32) -> Option<&str> {
        let at = self.world.object_index(id)?;
        Some(self.world.objects[at].class())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn machine(program: &str) -> Machine {
        let dir = std::env::temp_dir().join(format!("fake-avm-data-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join(format!(
            "{:x}.p",
            program.len() * 31 + program.bytes().map(usize::from).sum::<usize>()
        ));
        std::fs::write(&path, program).unwrap();
        Machine::start(path.to_str().unwrap(), Vec::new()).unwrap()
    }

    fn run_all(machine: &mut Machine) {
        for _ in 0..200 {
            if machine.execute().ended {
                return;
            }
        }
    }

    #[test]
    fn a_program_variable_takes_literals_and_sums() {
        let mut machine = machine(
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDEFINE VARIABLE c AS CHARACTER NO-UNDO.\nDEFINE VARIABLE a AS INTEGER NO-UNDO EXTENT 3.\ni = 1.\ni = i + 4.\nc = \"x\" + \"y\".\na[2] = 7.\n",
        );
        run_all(&mut machine);
        assert_eq!(machine.eval("i", 0), None, "the stack is empty at the end");
    }
}
