//! The call stack of the fake debugger and the rules that move it one statement at a time.
//!
//! Stopped means "about to run the statement of `line`". A call leaves the caller on its call
//! line until the callee returns, then the caller moves on to its next statement, as the AVM does
//! (the rest of the `RUN` line is skipped).

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::time::Duration;

use super::data::{Slot, World};
use super::source::{Source, UnitKind};
use super::statement::{Arg, ArgMode, Effect, Run, parse};
use super::val::Val;
use super::wire::same_file;

#[derive(Debug, Clone)]
pub struct Frame {
    pub source: usize,
    pub unit: usize,
    /// 0 before the first statement of the program.
    pub line: u32,
    /// The parameters and the variables of the unit.
    pub locals: Vec<Slot>,
    /// The object of a method or a constructor.
    pub this: Option<u32>,
}

impl Frame {
    fn at(source: usize, unit: usize, line: u32) -> Frame {
        Frame {
            source,
            unit,
            line,
            locals: Vec::new(),
            this: None,
        }
    }
}

/// What one statement did besides moving the stack.
#[derive(Debug, Default)]
pub struct Outcome {
    pub printed: Option<String>,
    pub pause: Option<Duration>,
    /// The time of a statement that does not read the debug connection while it runs.
    pub block: Option<Duration>,
    /// The program ended.
    pub ended: bool,
}

pub struct Machine {
    pub(super) sources: Vec<Source>,
    pub stack: Vec<Frame>,
    pub world: World,
    // The persistent procedure that a handle variable names.
    handles: HashMap<String, usize>,
    // The procedure that a trigger of an event runs, and the source it is in.
    triggers: HashMap<String, (String, usize)>,
    propath: Vec<PathBuf>,
    // What `top` gives when the program has ended and the stack is empty.
    floor: Frame,
    // The method that the wrapper has still to call.
    invoke: Option<Invoke>,
    // Set while the AVM is stopped at line 1 of the class of a method launch, before any of its
    // statements: the frame of that line is the only one.
    arriving: bool,
}

// A class method of the wrapper's `DYNAMIC-INVOKE`, and the object it runs on.
struct Invoke {
    class: String,
    method: String,
    this: Option<u32>,
}

impl Machine {
    /// A machine stopped before the first statement of `target`.
    pub fn start(target: &str, propath: Vec<PathBuf>) -> Result<Machine, String> {
        let invoke = target
            .split_once(':')
            .filter(|(kind, _)| matches!(*kind, "static-method" | "new-method"))
            .and_then(|(kind, rest)| Some((kind == "new-method", rest.split_once(':')?)));
        let file = match &invoke {
            Some((_, (class, _))) => {
                super::on_propath(&format!("{}.cls", class.replace('.', "/")), &propath)
            }
            None => target.to_string(),
        };
        let source =
            Source::load(&file, &propath).ok_or_else(|| format!("{file} was not found. (293)"))?;
        let mut world = World::default();
        world.programs.insert(0, Machine::program_slots(&source));
        let mut machine = Machine {
            sources: vec![source],
            stack: vec![Frame::at(0, 0, 0)],
            world,
            handles: HashMap::new(),
            triggers: HashMap::new(),
            propath,
            floor: Frame::at(0, 0, 0),
            invoke: None,
            arriving: false,
        };
        if let Some((instance, (class, method))) = invoke {
            machine.start_method(class, method, instance)?;
        }
        Ok(machine)
    }

    // What the wrapper does with a method target: `NEW` of the class for an instance method, and
    // then the method. The first stop of a real AVM is at line 1 of the class, or of its topmost
    // base class, before any statement.
    fn start_method(&mut self, class: &str, method: &str, instance: bool) -> Result<(), String> {
        let this = match instance {
            true => Some(
                self.create_object(class)
                    .ok_or_else(|| format!("{class} cannot be created"))?,
            ),
            false => None,
        };
        let top = self.top_base_class(class);
        self.stack = vec![Frame::at(top, 0, 1)];
        self.arriving = true;
        self.invoke = Some(Invoke {
            class: class.to_string(),
            method: method.to_string(),
            this,
        });
        Ok(())
    }

    fn top_base_class(&mut self, class: &str) -> usize {
        let mut next = self.class_source(class);
        let mut top = 0;
        // Bounded, so that a class that inherits itself ends the walk.
        for _ in 0..16 {
            let Some(at) = next else { break };
            top = at;
            next = match self.sources[at].base_class.clone() {
                Some(base) => self.class_source(&base),
                None => None,
            };
        }
        top
    }

    // The class is loaded. A static method is called at once; an object is made first, and its
    // constructor returns to the wrapper.
    fn leave_class_line(&mut self) {
        self.stack.clear();
        match self
            .invoke
            .as_ref()
            .and_then(|invoke| Some((invoke.class.clone(), invoke.this?)))
        {
            Some((class, this)) => {
                self.call_constructor(&class, this, Vec::new());
            }
            None => self.run_invoke(),
        }
    }

    #[must_use]
    pub fn source(&self, index: usize) -> &Source {
        &self.sources[index]
    }

    /// The index of the source for a path, loading it when it is not loaded yet. `None` for a
    /// file that does not exist.
    pub fn source_for_path(&mut self, path: &str) -> Option<usize> {
        if let Some(at) = self.sources.iter().position(|source| source.path == path) {
            return Some(at);
        }
        // The AVM finds an include on the PROPATH, which has the directory it runs in.
        let mut dirs = vec![self.sources[0].directory().to_path_buf()];
        dirs.extend(self.propath.iter().cloned());
        let source = Source::load(path, &dirs)?;
        let at = self.sources.len();
        self.world
            .programs
            .insert(at, Machine::program_slots(&source));
        self.sources.push(source);
        Some(at)
    }

    /// Where the AVM sets a breakpoint that is asked for in `path` at `line`: the file and the
    /// line in it, which moves to the next line that runs a statement. A file that is known by
    /// its name counts, whatever its directory. `None` when no file by that name has such a line.
    /// The flag is set for a line of an include that the AVM lists elsewhere
    /// (`Source::places_elsewhere`): the line is then the one asked for.
    pub fn place_breakpoint(&mut self, path: &str, line: u32) -> Option<(String, u32, bool)> {
        let known = self.sources.iter().find_map(|source| {
            source
                .files()
                .into_iter()
                .filter(|file| same_file(path, file))
                // R-code with no debug list has no line of the unit to stop at.
                .filter(|file| {
                    !source
                        .rcode
                        .as_ref()
                        .is_some_and(|rcode| rcode.listing.is_none() && *file == source.path)
                })
                .find_map(
                    |file| match source.places_elsewhere(file, line).is_empty() {
                        true => source
                            .first_exec_in(file, line)
                            .map(|moved| (file.to_string(), moved, false)),
                        false => Some((file.to_string(), line, true)),
                    },
                )
        });
        if known.is_some() {
            return known;
        }
        // A file that no program has run yet: an include or a program that the AVM reads when it
        // is asked.
        let at = self.resolve_path(path)?;
        let source = self.source(at);
        if source
            .rcode
            .as_ref()
            .is_some_and(|rcode| rcode.listing.is_none())
        {
            return None;
        }
        Some((
            source.path.clone(),
            source.first_exec_in(&source.path, line)?,
            false,
        ))
    }

    /// Whether a breakpoint asked for in `file` at `from` is listed as line `listed`.
    pub fn is_listed_elsewhere(&self, file: &str, from: u32, listed: u32) -> bool {
        self.sources.iter().any(|source| {
            source
                .places_elsewhere(file, from)
                .iter()
                .any(|&(line, _)| line == listed)
        })
    }

    /// The source of a path as the AVM resolves it: as it is, or relative to the directory of the
    /// program or to an entry of the PROPATH.
    pub fn resolve_path(&mut self, path: &str) -> Option<usize> {
        if Path::new(path).is_absolute() {
            return self.source_for_path(path);
        }
        self.find_file_named(0, path)
    }

    #[must_use]
    pub fn depth(&self) -> usize {
        self.stack.len()
    }

    #[must_use]
    pub fn top(&self) -> &Frame {
        self.stack.last().unwrap_or(&self.floor)
    }

    /// Runs the statement the top frame is about to run.
    pub fn execute(&mut self) -> Outcome {
        // In the wrapper: it calls the method.
        if self.stack.is_empty() {
            self.run_invoke();
            return Outcome {
                ended: self.stack.is_empty(),
                ..Outcome::default()
            };
        }
        let top = self.top().clone();
        if top.line == 0 {
            return self.enter_main(top.source);
        }
        if std::mem::take(&mut self.arriving) {
            self.leave_class_line();
            return Outcome::default();
        }
        let effect = parse(self.sources[top.source].text(top.line));
        let mut outcome = Outcome::default();
        let called = match effect {
            Effect::Message(text) => {
                outcome.printed = Some(text);
                false
            }
            Effect::Pause(time) => {
                outcome.pause = Some(time);
                false
            }
            Effect::Block(time) => {
                outcome.block = Some(time);
                false
            }
            Effect::Quit => {
                self.stack.clear();
                outcome.ended = true;
                return outcome;
            }
            effect => self.call(&top, effect),
        };
        if !called {
            self.advance();
        }
        // With a method still to call, an empty stack is a stop in the wrapper.
        outcome.ended = self.stack.is_empty() && self.invoke.is_none();
        outcome
    }

    fn run_invoke(&mut self) {
        if let Some(Invoke {
            class,
            method,
            this,
        }) = self.invoke.take()
        {
            self.push_method(class, &method, this, Vec::new());
        }
    }

    // The virtual step from "before the program" to its first statement.
    fn enter_main(&mut self, source: usize) -> Outcome {
        let first = self.sources[source].first_exec_of(0);
        match first {
            Some(line) => {
                let top = self.stack.len() - 1;
                self.stack[top].line = line;
                Outcome::default()
            }
            None => {
                self.stack.clear();
                Outcome {
                    ended: true,
                    ..Outcome::default()
                }
            }
        }
    }

    // Moves the top frame past its current statement. The `END` line of a procedure, method or
    // constructor returns to the caller, which then moves past its call.
    fn advance(&mut self) {
        let Some(top) = self.stack.last().cloned() else {
            return;
        };
        let source = &self.sources[top.source];
        let unit = &source.units[top.unit];
        let returns = unit.kind != UnitKind::Main && top.line == unit.last;
        let next = match returns {
            true => None,
            false => source.next_exec_after(top.line),
        };
        match next {
            Some(line) => {
                let at = self.stack.len() - 1;
                self.stack[at].line = line;
            }
            None => {
                self.stack.pop();
                if !self.stack.is_empty() {
                    self.advance();
                }
            }
        }
    }

    // The values of the arguments of a call, evaluated in the caller's frame. An argument that is
    // not an input, or that the model cannot read, is `None`.
    fn arg_values(&self, args: &[Arg]) -> Vec<Option<Val>> {
        let ctx = self.stack.len().saturating_sub(1);
        args.iter()
            .map(|arg| match arg.mode {
                ArgMode::Output => None,
                _ => self.eval(&arg.expr, ctx),
            })
            .collect()
    }

    // Pushes the frame that the statement calls. `false` when it calls nothing that has a
    // statement to run.
    fn call(&mut self, caller: &Frame, effect: Effect) -> bool {
        let ctx = self.stack.len().saturating_sub(1);
        match effect {
            Effect::Run(run) => self.call_run(caller, run),
            Effect::New {
                class,
                variable,
                args,
            } => self.call_new(&class, variable.as_deref(), &args),
            Effect::Method {
                variable,
                name,
                args,
            } => self.call_method(&variable, &name, &args),
            Effect::Super { args } => self.call_super(caller, &args),
            Effect::Assign(pairs) => {
                for (target, expression) in pairs {
                    self.assign(&target, &expression, ctx);
                }
                false
            }
            Effect::Create { table } => {
                self.create_record(&table, ctx);
                false
            }
            Effect::CreateQuery { variable } => {
                self.create_query(&variable, ctx);
                false
            }
            Effect::BufferHandle { variable, table } => {
                self.buffer_handle(&variable, &table, ctx);
                false
            }
            Effect::Apply { event } => self.call_trigger(&event),
            Effect::OnTrigger { event, procedure } => {
                self.triggers
                    .insert(event.to_ascii_lowercase(), (procedure, caller.source));
                false
            }
            Effect::None
            | Effect::Message(_)
            | Effect::Pause(_)
            | Effect::Block(_)
            | Effect::Quit => false,
        }
    }

    fn call_run(&mut self, caller: &Frame, run: Run) -> bool {
        let values = self.arg_values(&run.args);
        let owner = match &run.handle {
            Some(handle) => self.handles.get(&handle.to_ascii_lowercase()).copied(),
            None => Some(caller.source),
        };
        if let Some(owner) = owner
            && let Some(unit) = self.sources[owner].find_unit(&run.name, &[UnitKind::Procedure])
        {
            return self.push(owner, unit, None, values);
        }
        if run.handle.is_some() {
            return false;
        }
        let Some(found) = self.find_file(caller.source, &run.name) else {
            return false;
        };
        if let Some(variable) = run.persistent_set {
            self.handles.insert(variable.to_ascii_lowercase(), found);
        }
        self.push(found, 0, None, values)
    }

    // `NEW Class(args)`: the object exists, and the variable holds it, before its constructor
    // runs.
    fn call_new(&mut self, class: &str, variable: Option<&str>, args: &[Arg]) -> bool {
        let ctx = self.stack.len().saturating_sub(1);
        let values = self.arg_values(args);
        let Some(id) = self.create_object(class) else {
            return false;
        };
        if let Some(variable) = variable
            && let Some((loc, elem)) = self.locate(variable, ctx)
        {
            self.write(loc, elem, Val::Obj(id));
        }
        self.call_constructor(class, id, values)
    }

    fn call_constructor(&mut self, class: &str, this: u32, values: Vec<Option<Val>>) -> bool {
        let Some(at) = self.class_source(class) else {
            return false;
        };
        // The constructor of `pk.Name` is `Name`.
        let name = class.rsplit('.').next().unwrap_or(class);
        match self.sources[at].find_unit(name, &[UnitKind::Constructor]) {
            Some(unit) => self.push(at, unit, Some(this), values),
            None => false,
        }
    }

    fn call_method(&mut self, variable: &str, name: &str, args: &[Arg]) -> bool {
        let ctx = self.stack.len().saturating_sub(1);
        let values = self.arg_values(args);
        let Some((loc, elem)) = self.locate(variable, ctx) else {
            return false;
        };
        if let Some(Val::Handle(id)) = self.read(loc, elem) {
            self.handle_method(id, name, &values);
            return false;
        }
        let Some(Val::Obj(id)) = self.read(loc, elem) else {
            return false;
        };
        let Some(class) = self.object_class(id).map(str::to_string) else {
            return false;
        };
        self.push_method(class, name, Some(id), values)
    }

    // The method of the class, or the nearest one that a base class has.
    fn push_method(
        &mut self,
        class: String,
        name: &str,
        this: Option<u32>,
        values: Vec<Option<Val>>,
    ) -> bool {
        let mut next = Some(class);
        for _ in 0..16 {
            let Some(class) = next.take() else {
                return false;
            };
            let Some(at) = self.class_source(&class) else {
                return false;
            };
            let source = &self.sources[at];
            if let Some(unit) = source.find_overload(name, UnitKind::Method, values.len()) {
                return self.push(at, unit, this, values);
            }
            next = self.sources[at].base_class.clone();
        }
        false
    }

    fn call_super(&mut self, caller: &Frame, args: &[Arg]) -> bool {
        let values = self.arg_values(args);
        let (Some(base), Some(this)) =
            (self.sources[caller.source].base_class.clone(), caller.this)
        else {
            return false;
        };
        self.call_constructor(&base, this, values)
    }

    fn call_trigger(&mut self, event: &str) -> bool {
        let Some((procedure, at)) = self.triggers.get(&event.to_ascii_lowercase()).cloned() else {
            return false;
        };
        match self.sources[at].find_unit(&procedure, &[UnitKind::Procedure]) {
            Some(unit) => self.push(at, unit, None, Vec::new()),
            None => false,
        }
    }

    // A unit with no statement to run is not entered: the call returns at once.
    fn push(
        &mut self,
        source: usize,
        unit: usize,
        this: Option<u32>,
        args: Vec<Option<Val>>,
    ) -> bool {
        match self.sources[source].first_exec_of(unit) {
            Some(line) => {
                let locals = self.unit_locals(source, unit, &args);
                self.stack.push(Frame {
                    source,
                    unit,
                    line,
                    locals,
                    this,
                });
                true
            }
            None => false,
        }
    }

    pub(super) fn class_source(&mut self, class: &str) -> Option<usize> {
        let file = format!("{}.cls", class.replace('.', "/"));
        self.find_file_named(0, &file)
    }

    fn find_file(&mut self, from: usize, name: &str) -> Option<usize> {
        let file = match name.contains('.') {
            true => name.to_string(),
            false => format!("{name}.p"),
        };
        self.find_file_named(from, &file)
    }

    // The directory of the calling source, the directory of the program, then the PROPATH.
    fn find_file_named(&mut self, from: usize, file: &str) -> Option<usize> {
        let mut places: Vec<PathBuf> = vec![self.sources[from].directory().to_path_buf()];
        places.push(self.sources[0].directory().to_path_buf());
        places.extend(self.propath.iter().cloned());
        for place in places {
            let path = place.join(file);
            if let Some(text) = path.to_str()
                && Path::new(text).is_file()
            {
                return self.source_for_path(text);
            }
        }
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write(dir: &Path, name: &str, text: &str) -> String {
        let path = dir.join(name);
        std::fs::write(&path, text).unwrap();
        path.to_str().unwrap().to_string()
    }

    fn directory(label: &str) -> PathBuf {
        let dir =
            std::env::temp_dir().join(format!("fake-avm-machine-{label}-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    #[test]
    fn a_call_returns_to_the_line_after_the_call() {
        let dir = directory("call");
        let main = write(
            &dir,
            "a.p",
            "PROCEDURE sub1:\n    i = 1.\nEND PROCEDURE.\nRUN sub1.\nj = 2.\n",
        );
        let mut machine = Machine::start(&main, Vec::new()).unwrap();
        machine.execute();
        assert_eq!(machine.top().line, 4);
        machine.execute();
        assert_eq!(machine.depth(), 2);
        assert_eq!(machine.top().line, 2);
        machine.execute();
        assert_eq!(machine.top().line, 3);
        machine.execute();
        assert_eq!((machine.depth(), machine.top().line), (1, 5));
        assert!(machine.execute().ended);
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
