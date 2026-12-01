//! The handles of the fake's model: a query and a buffer, with the attributes that `display`
//! reads (`docs/design/debugger.md`, "Handles"). A method name is no attribute: the AVM answers
//! it with an error and runs nothing, and so does the fake.

use super::machine::Machine;
use super::val::Val;

#[derive(Debug, Clone)]
pub struct HandleObj {
    pub id: u32,
    pub kind: &'static str,
    /// The table of a buffer.
    pub table: String,
    pub prepare: String,
    pub buffers: i64,
    pub open: bool,
}

impl Machine {
    // The variable `name` in the frame `ctx` holds `value`.
    fn hold_handle(&mut self, variable: &str, ctx: usize, value: Val) {
        if let Some((loc, elem)) = self.locate(variable, ctx) {
            self.write(loc, elem, value);
        }
    }

    fn new_handle(&mut self, kind: &'static str, table: &str) -> u32 {
        let id = self.world.next_object_id();
        self.world.handle_objs.push(HandleObj {
            id,
            kind,
            table: table.to_string(),
            prepare: String::new(),
            buffers: 0,
            open: false,
        });
        id
    }

    /// `CREATE QUERY variable`.
    pub fn create_query(&mut self, variable: &str, ctx: usize) {
        let id = self.new_handle("QUERY", "");
        self.hold_handle(variable, ctx, Val::Handle(id));
    }

    /// `variable = BUFFER table:HANDLE`.
    pub fn buffer_handle(&mut self, variable: &str, table: &str, ctx: usize) {
        let id = self.new_handle("BUFFER", table);
        self.hold_handle(variable, ctx, Val::Handle(id));
    }

    /// `handle:SET-BUFFERS(...)`, `:QUERY-PREPARE(...)` and `:QUERY-OPEN()`.
    pub fn handle_method(&mut self, id: u32, name: &str, values: &[Option<Val>]) {
        let Some(handle) = self.world.handle_objs.iter_mut().find(|h| h.id == id) else {
            return;
        };
        match name.to_ascii_uppercase().as_str() {
            "SET-BUFFERS" => {
                let count = values
                    .iter()
                    .filter(|value| matches!(value, Some(Val::Handle(_))))
                    .count();
                handle.buffers = i64::try_from(count).unwrap_or(0);
            }
            "QUERY-PREPARE" => {
                if let Some(Some(Val::Str(text))) = values.first() {
                    handle.prepare.clone_from(text);
                }
            }
            "QUERY-OPEN" => handle.open = true,
            _ => {}
        }
    }

    /// The value of an attribute of a handle, as the AVM's `display` gives it. `None` for a name
    /// that is no attribute, such as a method.
    pub fn handle_attribute(&self, id: u32, attribute: &str, ctx: usize) -> Option<Val> {
        let handle = self.world.handle_objs.iter().find(|h| h.id == id)?;
        let name = attribute.to_ascii_uppercase();
        let text = |value: &str| Some(Val::Str(value.to_string()));
        if name == "TYPE" {
            return text(handle.kind);
        }
        match (handle.kind, name.as_str()) {
            ("QUERY", "NAME") => text(""),
            ("QUERY", "IS-OPEN") => Some(Val::Bool(handle.open)),
            ("QUERY", "PREPARE-STRING") => text(&handle.prepare),
            ("QUERY", "NUM-BUFFERS") => Some(Val::Int(handle.buffers)),
            ("QUERY", "NUM-RESULTS" | "CURRENT-RESULT-ROW") => Some(Val::Int(0)),
            ("QUERY", "QUERY-OFF-END" | "FORWARD-ONLY") => Some(Val::Bool(false)),
            ("QUERY", "UNIQUE-ID") => Some(Val::Int(i64::from(handle.id))),
            ("BUFFER", "NAME" | "TABLE") => text(&handle.table),
            ("BUFFER", "DBNAME") => text("PROGRESST"),
            ("BUFFER", "AVAILABLE") => Some(Val::Bool(self.has_record(&handle.table, ctx))),
            ("BUFFER", "NUM-FIELDS") => self.field_count(&handle.table, ctx),
            _ => None,
        }
    }

    fn has_record(&self, table: &str, ctx: usize) -> bool {
        let Some(frame) = self.stack.get(ctx) else {
            return false;
        };
        let decls = &self.sources[frame.source].decls;
        decls
            .tables
            .iter()
            .position(|entry| entry.name.eq_ignore_ascii_case(table))
            .is_some_and(|at| self.world.records.contains_key(&(frame.source, at)))
    }

    fn field_count(&self, table: &str, ctx: usize) -> Option<Val> {
        let frame = self.stack.get(ctx)?;
        let table = self.sources[frame.source].decls.table_of_buffer(table)?;
        i64::try_from(table.fields.len()).ok().map(Val::Int)
    }
}
