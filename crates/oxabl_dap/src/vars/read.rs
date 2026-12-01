//! The questions to the AVM that the variables of a frame need, and the items that its answers
//! make. The client asks about the selected frame, so a caller selects the frame first
//! (`handlers::at_frame`).
//!
//! A hover or a watch must never run program code. `plan` decides what `evaluate` may send, from
//! the lists of the frame and from what the Variables view showed (`docs/design/debugger.md`,
//! "`evaluate`").

use std::collections::BTreeSet;

use oxabl_debug::{
    Answers, AssignKind, Client, Link, MemberKind, NamedKind, Parameter, SessionError, State,
    Value, Variable, Watchpoint,
};

use super::Handles;
use super::expr::{self, Reference, base_name};
use super::item::{Element, Expand, Item};

/// How many different expressions that `evaluate` hands to `watch` in a session. The AVM has no
/// command that removes a watch, and it reads every watch again at every `show watch`, so the
/// number is bounded.
pub const WATCHES_MAX: usize = 64;

/// How many watches the attributes of datasets may take, besides those of `evaluate`: opening a
/// dataset takes two (`NUM-BUFFERS` and `NUM-RELATIONS`).
pub const DATASET_WATCHES_MAX: usize = 16;

/// The expressions that this session has handed to `watch`.
///
/// The AVM keeps a watch for the life of the session and reads it again, in the frame that is
/// selected then, at every `show watch`. A watch that names a variable of a procedure would run
/// a getter in the frame of a method where that name is a property. So the session also keeps the
/// root name of each watch, and a read checks that name against the lists of the frame it is
/// about to read in (`bind`).
#[derive(Debug, Default)]
pub struct Watches {
    seen: BTreeSet<String>,
    datasets: BTreeSet<String>,
    roots: BTreeSet<String>,
    bound: Bound,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Budget {
    Evaluate,
    Dataset,
}

/// What the lists of the frame in the next read say about the watches the session already holds.
#[derive(Debug, Default, PartialEq, Eq)]
enum Bound {
    /// Nobody has checked a frame: a read fails closed.
    #[default]
    Unchecked,
    Clear,
    /// The name of a watched root that the frame does not show as a local handle, a parameter or
    /// a dataset: it can be a property, or a class name that the AVM reads as a static member.
    Unsafe(String),
}

impl Watches {
    fn has(&self, expression: &str) -> bool {
        self.seen.contains(expression) || self.datasets.contains(expression)
    }

    // The set and the limit that a watch of this budget counts against.
    fn account(&mut self, budget: Budget) -> (&mut BTreeSet<String>, usize) {
        match budget {
            Budget::Evaluate => (&mut self.seen, WATCHES_MAX),
            Budget::Dataset => (&mut self.datasets, DATASET_WATCHES_MAX),
        }
    }

    /// Checks the watches of the session against the lists of the frame that the next read is
    /// about. Call it before each `evaluate` or `children` that may read a watch. With no lists
    /// (`None`) the frame is not known and the next read is refused.
    pub fn bind(&mut self, frame: Option<&FrameData>) {
        self.bound = match frame {
            None => Bound::Unchecked,
            Some(data) => self
                .roots
                .iter()
                .find(|root| !data.is_safe_root(root))
                .map_or(Bound::Clear, |root| Bound::Unsafe(root.clone())),
        };
    }

    /// Binds the watches to the frame and says whether a read in it is allowed (see `refusal`).
    /// `setVariable`, the read-back of its value and the opening of a handle ask before they send:
    /// they send no watch, and a test of D6b showed that `assign` and `display` do not read the
    /// watches again (only `show watch` does), but a frame that this check refuses stays closed
    /// for every read that goes through the AVM.
    ///
    /// # Errors
    ///
    /// The reason that the frame is closed.
    pub fn check(&mut self, frame: Option<&FrameData>) -> Result<(), String> {
        self.bind(frame);
        self.refusal().map_or(Ok(()), Err)
    }

    // The reason that a read in the bound frame is refused: the AVM would read every watch of the
    // session in that frame, and a getter would run.
    fn refusal(&self) -> Option<String> {
        match &self.bound {
            Bound::Clear => None,
            Bound::Unchecked => Some("the frame was not checked for watches".to_string()),
            Bound::Unsafe(root) => Some(format!(
                "{root} is watched, and this frame does not show it as a local handle, a \
                 parameter or a dataset, so it can be a property or a class: the AVM reads every \
                 watch again at each read, and code would run. Watches cannot be removed, so no \
                 expression that needs a watch can be read in this frame"
            )),
        }
    }
}

/// What the AVM lists for one frame. A stop reads it once for each frame that the editor asks
/// about: the lists give the scopes, and they say what `evaluate` may read.
#[derive(Debug, Clone, Default)]
pub struct FrameData {
    pub parameters: Vec<Parameter>,
    pub variables: Vec<Variable>,
    pub buffers: Vec<NamedKind>,
    pub temp_tables: Vec<NamedKind>,
    pub datasets: Vec<NamedKind>,
}

/// The lists that make the scopes of one frame.
#[derive(Debug, Default)]
pub struct Scopes {
    pub parameters: Vec<Item>,
    pub locals: Vec<Item>,
    pub this_object: Vec<Item>,
    pub buffers: Vec<Item>,
    pub temp_tables: Vec<Item>,
    pub datasets: Vec<Item>,
}

/// A page of children and how many the node has.
#[derive(Debug, Default)]
pub struct Children {
    pub items: Vec<Item>,
    pub total: usize,
    /// The children that are data members and not properties, all of them and not only the page:
    /// the view keeps them, and `evaluate` answers from them (reading one runs no code).
    pub data_members: Vec<Item>,
}

const OBJECT_ROOT: &str = "Progress.Lang.Object";

// Why a member that shares its name is not read. The AVM reads a plain name in the class of the
// frame, where a local or a parameter of that name comes first, and `THIS-OBJECT:name` in the
// class of the object, where a property of a derived class can have the name of a member of the
// class of the frame (`debugger.md`, "Names").
const SHARED_NAME: &str = "shares its name with another row of this frame (a local, a parameter \
    or another member), so the AVM would read that row: the plain name is the only form that is \
    read in the class of the frame, and THIS-OBJECT:name is read in the class of the object";

// Why a local or a parameter that shares its name with another row of its frame is not set, and
// why a local that shares it with a parameter is not opened. The AVM answers a name for one row
// (a parameter before a variable, a local before a variable of the program; `debugger.md`, "Set
// a variable"), and the reads and the read-back of a set name no word, so the adapter could not
// tell which row it shows or changes.
const SHARED_ROW: &str = "shares its name with another row of this frame: the AVM answers a name \
    for one row only (a parameter before a variable, a local before a variable of the program), \
    so the adapter cannot tell which row it would show or set";

// In the frame of a method, `list variables` gives the locals, then the members of
// `THIS-OBJECT` from the root class down. The root class is the first of them: its two
// properties (observed on 12.8.9, always the first rows of the members, in a method, a
// constructor and a static method) mark where they begin.
fn members_start(rows: &[Variable]) -> Option<usize> {
    rows.iter().position(|row| {
        row.name == "Next-Sibling"
            && row.type_name == OBJECT_ROOT
            && row.class.as_deref() == Some(OBJECT_ROOT)
    })
}

// The two properties of the root class are links between objects and are not shown.
fn is_root_link(row: &Variable) -> bool {
    matches!(row.name.as_str(), "Next-Sibling" | "Prev-Sibling")
}

fn split_variables(rows: &[Variable]) -> (Vec<Item>, Vec<Item>) {
    let Some(start) = members_start(rows) else {
        return (rows.iter().map(Item::from_local).collect(), Vec::new());
    };
    let locals = rows[..start].iter().map(Item::from_local).collect();
    let members = rows[start..]
        .iter()
        .filter(|row| !is_root_link(row))
        .map(Item::from_this_member)
        .collect();
    (locals, members)
}

// The entries of a list of buffers, temp-tables or datasets. A buffer's own kind is its text
// (`IMPLICIT TEMP-TABLE`, with the blank the AVM leaves after it taken off).
fn named_items(rows: &[NamedKind], what: Option<&str>, expand: fn(String) -> Expand) -> Vec<Item> {
    rows.iter()
        .map(|row| {
            let shown = what.unwrap_or_else(|| row.kind.trim());
            Item::named(&row.name, shown, expand(row.name.clone()))
        })
        .collect()
}

impl FrameData {
    /// The scopes of the frame.
    #[must_use]
    pub fn scopes(&self) -> Scopes {
        let (mut locals, mut this_object) = split_variables(&self.variables);
        let mut parameters: Vec<Item> = self.parameters.iter().map(Item::from_parameter).collect();
        self.forbid_shared_names(&mut parameters, &mut locals, &mut this_object);
        Scopes {
            parameters,
            locals,
            this_object,
            buffers: named_items(&self.buffers, None, Expand::Buffer),
            temp_tables: named_items(&self.temp_tables, Some("TEMP-TABLE"), Expand::Buffer),
            datasets: named_items(&self.datasets, Some("DATASET"), Expand::Dataset),
        }
    }

    // Refuses a name that the AVM could resolve to a property (`setVariable` and the opening of a
    // handle). The AVM reads a plain name in the class of the frame and `THIS-OBJECT:name` in the
    // class of the object (observed on 12.8.9: in a method of a base class, `THIS-OBJECT:Tag` ran
    // the setter and the getter of a property `Tag` of the derived class that the frame does not
    // list), so a member is named with its plain name, and only when no other row of the frame
    // has that name (a local would be taken for it). A local or a parameter that has the name of a
    // property of the frame is refused as well. A local that hides a property was set correctly in
    // the run, but only with the right word: `assign VARIABLE` for a parameter ran the setter.
    fn forbid_shared_names(
        &self,
        parameters: &mut [Item],
        locals: &mut [Item],
        members: &mut [Item],
    ) {
        let lower = |name: &str| name.to_ascii_lowercase();
        let properties: BTreeSet<String> = self
            .variables
            .iter()
            .filter(|row| row.kind == MemberKind::Property)
            .map(|row| lower(&row.name))
            .collect();
        for item in parameters.iter_mut().chain(locals.iter_mut()) {
            if properties.contains(&lower(&item.name)) {
                item.forbid(
                    "has the name of a property of this object: the AVM could run the setter of \
                     the property, so it is not set",
                );
            }
        }
        for item in parameters.iter_mut() {
            if self.shares_name(&item.name) {
                item.forbid(SHARED_ROW);
            }
        }
        // A local that a parameter shares its name with is not what a read names: `GET-ARRAY p`
        // gave the parameter (`debugger.md`, "Set a variable"), so the row opens as the reason.
        for item in locals.iter_mut() {
            if !self.shares_name(&item.name) {
                continue;
            }
            if self.parameter(&item.name).is_some() {
                item.refuse_reads(SHARED_ROW);
            } else {
                item.forbid(SHARED_ROW);
            }
        }
        for item in members.iter_mut() {
            if self.shares_name(&item.name) {
                item.refuse_reads(SHARED_NAME);
            }
        }
    }

    // Whether more than one row of the frame (a local, a parameter or a member) has the name.
    // The adapter names a member by its plain name, so it could be reading another row, and a
    // read-back names no word, so it could be reading the row that was not set.
    pub(super) fn shares_name(&self, name: &str) -> bool {
        let same = |other: &str| other.eq_ignore_ascii_case(name);
        let rows = self.variables.iter().filter(|row| same(&row.name)).count()
            + self.parameters.iter().filter(|row| same(&row.name)).count();
        rows > 1
    }

    /// The members of `THIS-OBJECT` that are variables and not properties, as the scope shows
    /// them, with the name that the adapter sends (the plain name). A member whose name another
    /// row of the frame has is left out: a read of it is refused.
    #[must_use]
    pub fn this_object_data_members(&self) -> Vec<Item> {
        let Some(start) = members_start(&self.variables) else {
            return Vec::new();
        };
        self.variables[start..]
            .iter()
            .filter(|row| row.kind == MemberKind::Variable && !self.shares_name(&row.name))
            .map(Item::from_this_member)
            .collect()
    }

    // A local of the frame: a variable of a procedure or main block, or a local of a method (the
    // rows before the members of `THIS-OBJECT`). A local is never a property.
    fn local(&self, name: &str) -> Option<&Variable> {
        let end = members_start(&self.variables).unwrap_or(self.variables.len());
        self.variables[..end]
            .iter()
            .find(|variable| variable.name.eq_ignore_ascii_case(name))
    }

    pub(super) fn parameter(&self, name: &str) -> Option<&Parameter> {
        self.parameters
            .iter()
            .find(|parameter| parameter.name.eq_ignore_ascii_case(name))
    }

    pub(super) fn variable(&self, name: &str) -> Option<&Variable> {
        self.variables
            .iter()
            .find(|variable| variable.name.eq_ignore_ascii_case(name))
    }

    // Whether a watched root name is, in this frame, a form that the AVM reads with no code: a
    // local variable of type `HANDLE`, a parameter of type `HANDLE` or a dataset. The name of a
    // variable can be a property in another frame, and a name that the frame does not list can
    // be a class that the AVM loads.
    fn is_safe_root(&self, name: &str) -> bool {
        let handle = |type_name: &str| type_name.eq_ignore_ascii_case("HANDLE");
        match self.variable(name) {
            Some(_) => self
                .local(name)
                .is_some_and(|row| row.kind == MemberKind::Variable && handle(&row.type_name)),
            None => {
                self.is_dataset(name)
                    || self
                        .parameter(name)
                        .is_some_and(|parameter| handle(&parameter.type_name))
            }
        }
    }

    /// Whether the name is a temp-table, or a buffer of one. A database buffer runs the write
    /// triggers of its table when a field is assigned, so `setVariable` does not set its fields.
    #[must_use]
    pub fn is_temp_table(&self, name: &str) -> bool {
        let same = |row: &NamedKind| row.name.eq_ignore_ascii_case(name);
        self.temp_tables.iter().any(same)
            || self
                .buffers
                .iter()
                .any(|row| same(row) && row.kind.to_ascii_uppercase().contains("TEMP-TABLE"))
    }

    /// Writes the value that was set into the kept lists: the row of a variable (a local or a
    /// member, by its plain name) or of a parameter. An item of an array and a field have no row.
    pub fn note_set(&mut self, word: Option<AssignKind>, target: &str, value: &Value) {
        let rows = word != Some(AssignKind::Parameter);
        if rows {
            if let Some(row) = self
                .variables
                .iter_mut()
                .find(|row| row.name.eq_ignore_ascii_case(target))
            {
                row.value = value.clone();
            }
        } else if let Some(row) = self
            .parameters
            .iter_mut()
            .find(|row| row.name.eq_ignore_ascii_case(target))
        {
            row.value = value.clone();
        }
    }

    /// Writes `value` into every row of a variable or a parameter that has the name, so that a
    /// frame that lists one name twice shows no row with a value that a set may have changed.
    pub fn note_unread(&mut self, name: &str, value: &Value) {
        for row in self
            .variables
            .iter_mut()
            .filter(|row| row.name.eq_ignore_ascii_case(name))
        {
            row.value = value.clone();
        }
        for row in self
            .parameters
            .iter_mut()
            .filter(|row| row.name.eq_ignore_ascii_case(name))
        {
            row.value = value.clone();
        }
    }

    /// Whether this frame lists the storage that a target names, so that a value set in another
    /// frame may have changed it: a variable or a parameter of the same name, or a temp-table of
    /// the field. A name that a property of the frame shares is left out: it is not read.
    #[must_use]
    pub fn lists(&self, word: Option<AssignKind>, target: &str) -> bool {
        let end = target.find(['[', '.']).unwrap_or(target.len());
        let base = &target[..end];
        let property = self
            .variables
            .iter()
            .any(|row| row.kind == MemberKind::Property && row.name.eq_ignore_ascii_case(base));
        if property {
            return false;
        }
        match word {
            Some(AssignKind::Field) => self.is_temp_table(base),
            Some(AssignKind::Parameter) => self.parameter(base).is_some(),
            Some(AssignKind::Variable) | None => self.variable(base).is_some(),
        }
    }

    pub(super) fn is_buffer(&self, name: &str) -> bool {
        let named = |rows: &[NamedKind]| rows.iter().any(|row| row.name.eq_ignore_ascii_case(name));
        named(&self.buffers)
            || named(&self.temp_tables)
            || self.parameter(name).is_some_and(|parameter| {
                Item::from_parameter(parameter).expand == Expand::Buffer(parameter.name.clone())
            })
    }

    fn is_dataset(&self, name: &str) -> bool {
        self.datasets
            .iter()
            .any(|row| row.name.eq_ignore_ascii_case(name))
            || self.parameter(name).is_some_and(|parameter| {
                Item::from_parameter(parameter).expand == Expand::Dataset(parameter.name.clone())
            })
    }
}

/// Runs a question about a frame: selects the frame, asks, and selects the newest frame again,
/// so that the AVM is as the stop left it. The newest frame needs no move.
///
/// A move can fail after some of its steps: the AVM then sits on a frame that is neither the one
/// asked for nor the newest. The call goes back to the newest frame whatever happened, and when
/// it cannot, it ends the session (`Client::abandon`): every later answer would be about another
/// frame than the one that the editor named.
///
/// # Errors
///
/// The error of the move, of the question, or of the move back (in that order).
pub fn at_frame<L: Link, T>(
    client: &mut Client<L>,
    frame: usize,
    ask: impl FnOnce(&mut Client<L>) -> Result<T, SessionError>,
) -> Result<T, SessionError> {
    if frame == 0 {
        return ask(client);
    }
    let answer = match client.select_frame(frame) {
        Ok(()) => ask(client),
        Err(error) => Err(error),
    };
    match client.select_frame(0) {
        Ok(()) => answer,
        Err(error) => {
            client.abandon();
            Err(answer.err().unwrap_or(error))
        }
    }
}

/// The lists of the selected frame.
///
/// # Errors
///
/// A `SessionError` of the first question that failed.
pub fn fetch_frame<L: Link>(client: &mut Client<L>) -> Result<FrameData, SessionError> {
    Ok(FrameData {
        parameters: client.parameters()?,
        variables: client.variables()?,
        buffers: client.buffers()?,
        temp_tables: client.temp_tables()?,
        datasets: client.datasets()?,
    })
}

// The text of an error frame about a value (a name that is not an object, an array that is not
// in scope). Only while the session is stopped and in step: an error that ended the session is
// the session's error, and the caller ends the program.
fn avm_text<L: Link>(client: &Client<L>, error: SessionError) -> Result<String, SessionError> {
    match error {
        SessionError::Avm { text, .. } if client.state() == State::Stopped => Ok(text),
        other => Err(other),
    }
}

// What the AVM says when it cannot answer a question about a value shows in the view, as
// `vscode-abl` shows it.
fn error_children(text: String) -> Children {
    let mut item = Item::named("error", &text, Expand::None);
    item.kind = "data";
    Children {
        items: vec![item],
        total: 1,
        data_members: Vec::new(),
    }
}

/// The children of a node that expands, from `start`, at most `limit` of them.
///
/// # Errors
///
/// A `SessionError` that ends the call (the session is closed, or the AVM did not answer). An
/// error text of the AVM about the value is an item named `error`.
pub fn children<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    expand: &Expand,
    window: (usize, usize),
) -> Result<Children, SessionError> {
    let (start, limit) = window;
    let found = match expand {
        Expand::None => Ok(Children::default()),
        Expand::Buffer(name) => fields(client, name, start, limit),
        Expand::Array {
            expr, element, set, ..
        } => array(client, expr, element, *set, (start, limit)),
        Expand::Handle(name) => handle(client, watches, name, start, limit),
        Expand::Object { expr, depth } => object(client, expr, *depth, start, limit),
        Expand::Dataset(name) => dataset(client, watches, name, start, limit),
        Expand::Refused(reason) => Ok(error_children(reason.clone())),
    };
    match found {
        Err(error) => avm_text(client, error).map(error_children),
        ok => ok,
    }
}

fn fields<L: Link>(
    client: &mut Client<L>,
    buffer: &str,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let rows = client.fields(buffer)?;
    let items = rows
        .iter()
        .skip(start)
        .take(limit)
        .map(|field| Item::from_field(field, buffer))
        .collect();
    Ok(Children {
        items,
        total: rows.len(),
        data_members: Vec::new(),
    })
}

fn array<L: Link>(
    client: &mut Client<L>,
    expression: &str,
    element: &Element,
    set: Option<AssignKind>,
    (start, limit): (usize, usize),
) -> Result<Children, SessionError> {
    let rows = client.array(expression)?;
    let items = rows
        .iter()
        .skip(start)
        .take(limit)
        .map(|row| Item::from_array_item(row, expression, element, set))
        .collect();
    Ok(Children {
        items,
        total: rows.len(),
        data_members: Vec::new(),
    })
}

fn object<L: Link>(
    client: &mut Client<L>,
    expression: &str,
    depth: u32,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let info = client.class_info(expression, (depth > 0).then_some(depth))?;
    let mut items: Vec<Item> = info
        .members
        .iter()
        .map(|member| Item::from_member(member, expression))
        .collect();
    let data_members = items
        .iter()
        .zip(&info.members)
        .filter(|(_, member)| member.kind == MemberKind::Variable)
        .map(|(item, _)| item.clone())
        .collect();
    if let Some(base) = &info.base {
        items.push(Item::base_class(base, expression, depth));
    }
    let total = items.len();
    Ok(Children {
        items: items.into_iter().skip(start).take(limit).collect(),
        total,
        data_members,
    })
}

// The attributes that `display` gives for a handle of each type, as they were read on 12.8.9 from
// a handle of that type: each gave its value and ran no program code (`docs/design/debugger.md`,
// "Handles"). A method name with no parentheses gives no value, so no method is listed. `TYPE`
// comes first for every type; a type that is not here shows `TYPE` and `NAME`.
const HANDLE_TABLE: [(&str, &[(&str, &str)]); 9] = [
    (
        "QUERY",
        &[
            ("NAME", "CHARACTER"),
            ("IS-OPEN", "LOGICAL"),
            ("PREPARE-STRING", "CHARACTER"),
            ("NUM-BUFFERS", "INTEGER"),
            ("NUM-RESULTS", "INTEGER"),
            ("CURRENT-RESULT-ROW", "INTEGER"),
            ("QUERY-OFF-END", "LOGICAL"),
            ("FORWARD-ONLY", "LOGICAL"),
            ("UNIQUE-ID", "INTEGER"),
        ],
    ),
    (
        "BUFFER",
        &[
            ("NAME", "CHARACTER"),
            ("TABLE", "CHARACTER"),
            ("DBNAME", "CHARACTER"),
            ("AVAILABLE", "LOGICAL"),
            ("RECID", "INT64"),
            ("ROWID", "ROWID"),
            ("NUM-FIELDS", "INTEGER"),
            ("RECORD-LENGTH", "INTEGER"),
        ],
    ),
    (
        "PROCEDURE",
        &[
            ("NAME", "CHARACTER"),
            ("FILE-NAME", "CHARACTER"),
            ("PERSISTENT", "LOGICAL"),
            ("PROXY", "LOGICAL"),
            ("REMOTE", "LOGICAL"),
            ("PRIVATE-DATA", "CHARACTER"),
            ("INTERNAL-ENTRIES", "CHARACTER"),
            ("UNIQUE-ID", "INTEGER"),
        ],
    ),
    (
        "FRAME",
        &[
            ("NAME", "CHARACTER"),
            ("ROW", "DECIMAL"),
            ("COLUMN", "DECIMAL"),
            ("VISIBLE", "LOGICAL"),
            ("WIDTH-CHARS", "DECIMAL"),
        ],
    ),
    (
        "TEMP-TABLE",
        &[("NAME", "CHARACTER"), ("DEFAULT-BUFFER-HANDLE", "HANDLE")],
    ),
    (
        "DATASET",
        &[("NAME", "CHARACTER"), ("NUM-BUFFERS", "INTEGER")],
    ),
    (
        "BUFFER-FIELD",
        &[
            ("NAME", "CHARACTER"),
            ("DATA-TYPE", "CHARACTER"),
            ("LABEL", "CHARACTER"),
            ("BUFFER-VALUE", "CHARACTER"),
        ],
    ),
    (
        "PSEUDO-WIDGET",
        &[
            ("BATCH-MODE", "LOGICAL"),
            ("NUMERIC-FORMAT", "CHARACTER"),
            ("DATE-FORMAT", "CHARACTER"),
            ("CPINTERNAL", "CHARACTER"),
        ],
    ),
    ("SOCKET", &[]),
];

const HANDLE_FALLBACK: &[(&str, &str)] = &[("NAME", "CHARACTER")];

// An attribute that may ask an AppServer when the handle is the proxy of a persistent procedure
// that runs there (not tried: D6b read only a local procedure). It is read only after `PROXY` and
// `REMOTE` were read and are both `no`; a handle that does not answer them, or answers `yes`,
// shows the other attributes only.
const REMOTE_RISK: [(&str, &str); 1] = [("PROCEDURE", "INTERNAL-ENTRIES")];
const REMOTE_GATES: [&str; 2] = ["PROXY", "REMOTE"];

fn reaches_a_server(type_name: &str, attribute: &str) -> bool {
    REMOTE_RISK.iter().any(|(kind, name)| {
        kind.eq_ignore_ascii_case(type_name) && name.eq_ignore_ascii_case(attribute)
    })
}

fn attributes_of(type_name: &str) -> &'static [(&'static str, &'static str)] {
    HANDLE_TABLE
        .iter()
        .find(|(name, _)| name.eq_ignore_ascii_case(type_name))
        .map_or(HANDLE_FALLBACK, |(_, attributes)| attributes)
}

// The attributes of a handle that is a local variable or a parameter: `display` reads each one,
// with no watch kept. The caller opens only a handle that is not a member of an object: a
// property that holds a handle runs its getter when the AVM reads it.
fn handle<L: Link>(
    client: &mut Client<L>,
    watches: &Watches,
    name: &str,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    if let Some(text) = watches.refusal() {
        return Ok(error_children(text));
    }
    let type_expression = format!("{name}:TYPE");
    let answers = client.displays(std::slice::from_ref(&type_expression))?;
    let Some(Value::Text(type_name)) = answers.value_of(&type_expression).map(|row| &row.value)
    else {
        let text = answers.errors.first().map_or_else(
            || format!("{name} has no value that the AVM can read"),
            |(text, _)| text.clone(),
        );
        return Ok(error_children(text));
    };
    let type_name = type_name.clone();
    let listed = attributes_of(&type_name);
    let near: Vec<&(&str, &str)> = listed
        .iter()
        .filter(|(attribute, _)| !reaches_a_server(&type_name, attribute))
        .collect();
    let expression_of = |attribute: &str| format!("{name}:{attribute}");
    let expressions: Vec<String> = near
        .iter()
        .map(|(attribute, _)| expression_of(attribute))
        .collect();
    let rest = client.displays(&expressions)?;
    let local = REMOTE_GATES.iter().all(|gate| {
        matches!(
            rest.value_of(&expression_of(gate)).map(|row| &row.value),
            Some(Value::Bare(text)) if text.eq_ignore_ascii_case("no")
        )
    });
    let far_expressions: Vec<String> = listed
        .iter()
        .filter(|(attribute, _)| reaches_a_server(&type_name, attribute))
        .map(|(attribute, _)| expression_of(attribute))
        .collect();
    let far = if local && !far_expressions.is_empty() {
        Some(client.displays(&far_expressions)?)
    } else {
        None
    };
    let mut items = vec![handle_item("TYPE", "CHARACTER", &type_expression, &answers)];
    for (attribute, ty) in listed {
        let expression = expression_of(attribute);
        let from = if reaches_a_server(&type_name, attribute) {
            far.as_ref()
        } else {
            Some(&rest)
        };
        if let Some(from) = from
            && from.value_of(&expression).is_some()
        {
            items.push(handle_item(attribute, ty, &expression, from));
        }
    }
    let total = items.len();
    Ok(Children {
        items: items.into_iter().skip(start).take(limit).collect(),
        total,
        data_members: Vec::new(),
    })
}

fn handle_item(attribute: &str, ty: &str, expression: &str, answers: &Answers) -> Item {
    let value = answers
        .value_of(expression)
        .map_or(Value::Unknown, |row| row.value.clone());
    let mut item = Item::typed(attribute, expression.to_string(), ty, None, &value);
    item.read_only = true;
    item
}

// The attributes of a dataset that the AVM reads through a watch (its buffers cannot be listed:
// observed on 12.8.9, `GET-BUFFER-HANDLE(n)` gives no value).
const DATASET_ATTRIBUTES: [&str; 2] = ["NUM-BUFFERS", "NUM-RELATIONS"];

fn dataset<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    name: &str,
    start: usize,
    limit: usize,
) -> Result<Children, SessionError> {
    let mut items = Vec::new();
    for attribute in DATASET_ATTRIBUTES.iter().skip(start).take(limit) {
        let expression = format!("{name}:{attribute}");
        let item = match watch(client, watches, &expression, Budget::Dataset)? {
            Ok(row) if !is_unavailable(&row.value) => {
                let mut item = Item::typed(attribute, expression, &row.type_name, None, &row.value);
                item.read_only = true;
                item
            }
            Ok(_) => Item::named(attribute, "not available", Expand::None),
            Err(text) => Item::named(attribute, &text, Expand::None),
        };
        items.push(item);
    }
    Ok(Children {
        items,
        total: DATASET_ATTRIBUTES.len(),
        data_members: Vec::new(),
    })
}

/// `** Unavailable **` (with the blanks as the AVM puts them, or without).
fn is_unavailable(value: &Value) -> bool {
    match value {
        Value::Bare(text) => text.trim_matches(['*', ' ']) == "Unavailable",
        _ => false,
    }
}

// The row of the watch list for an expression. The expression is handed to `watch` once for the
// session. A watch that the AVM or the bound refuses is a text, not an error of the session.
fn watch<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    expression: &str,
    budget: Budget,
) -> Result<Result<Watchpoint, String>, SessionError> {
    if let Some(reason) = watches.refusal() {
        return Ok(Err(reason));
    }
    let rows = if watches.has(expression) {
        client.watchpoints()?
    } else {
        let (seen, limit) = watches.account(budget);
        if seen.len() >= limit {
            return Ok(Err(format!(
                "this session already watches {limit} different expressions, and the AVM cannot remove a watch"
            )));
        }
        let rows = match client.watch(expression) {
            Err(error) => return avm_text(client, error).map(Err),
            Ok(rows) => rows,
        };
        let (seen, _) = watches.account(budget);
        seen.insert(expression.to_string());
        if let Some((root, _)) = expression.split_once(':') {
            watches.roots.insert(root.to_ascii_lowercase());
        }
        rows
    };
    // A newer row is the one that holds the value now.
    let row = rows
        .into_iter()
        .rev()
        .find(|row| row.expression == expression);
    Ok(row.ok_or_else(|| format!("the AVM did not list {expression}")))
}

/// What `evaluate` does with an expression, decided from the lists of the frame.
#[derive(Debug)]
pub enum Plan {
    /// The lists answer: no question is needed.
    Answer(Box<Item>),
    /// The AVM reads it as a watch. Only a form that can never be a property in any frame (a
    /// field of a buffer, an attribute of a handle or a dataset) is sent: a watch stays for the
    /// session and the AVM reads it again in every frame.
    Watch,
    /// An item of an array that is a variable, read with `GET-ARRAY` (a question that is asked
    /// once and not kept).
    ArrayItem {
        array: String,
        element: Element,
        index: usize,
    },
    /// The reason that the adapter does not send it.
    Refuse(String),
}

// The attributes of a handle that the adapter reads. A method with no parentheses, or an unknown
// name, gives `UNKNOWN` and runs nothing (observed on 12.8.9), and these attributes give their
// value. The list is short on purpose: any other member is refused.
const HANDLE_ATTRIBUTES: [&str; 16] = [
    "AVAILABLE",
    "CURRENT-RESULT-ROW",
    "DBNAME",
    "FILE-NAME",
    "INTERNAL-ENTRIES",
    "NAME",
    "NUM-FIELDS",
    "NUM-RESULTS",
    "PERSISTENT",
    "PRIVATE-DATA",
    "QUERY-OFF-END",
    "RECID",
    "RECORD-LENGTH",
    "ROWID",
    "TABLE",
    "TYPE",
];

// The attributes of a dataset name that the AVM reads (observed on 12.8.9).
const DATASET_READ_ATTRIBUTES: [&str; 5] = [
    "ERROR",
    "NAME",
    "NUM-BUFFERS",
    "NUM-RELATIONS",
    "NUM-TOP-BUFFERS",
];

fn is_one_of(list: &[&str], name: &str) -> bool {
    list.iter().any(|entry| entry.eq_ignore_ascii_case(name))
}

fn not_in_frame(name: &str) -> Plan {
    Plan::Refuse(format!(
        "{name} is not a variable, parameter, buffer, temp-table or dataset of this frame"
    ))
}

/// Decides what to do with a valid expression (`expr::validate` passed it) in a frame.
///
/// Observed on 12.8.9: the AVM runs the getter of a property at each read (`watch`, `show watch`,
/// `GET-CLASS-INFO`, `list variables` in a method), and the static constructor and the static
/// getters of a class that a path such as `Pkg.Stat:Prop` names. It runs no method that has no
/// parentheses, and no keyword or function. It keeps a watch for the session and reads every
/// watch again, in the frame that is selected, at each `show watch` (the experiment of "What a
/// read runs", 9). So a name that was safe in one frame can be a property in another.
///
/// A watch is therefore sent only for a form that cannot be a property in any frame: a field of a
/// buffer, and an attribute of a handle or a dataset that the frame lists as a local or a
/// parameter. Everything else is answered from the lists of the frame and from what the Variables
/// view showed (a member of an object, only when the view showed it as a variable), or refused.
#[must_use]
pub fn plan(data: &FrameData, handles: &Handles, frame: usize, expression: &str) -> Plan {
    match expr::classify(expression) {
        Reference::Field { buffer } => {
            if data.is_buffer(buffer) {
                Plan::Watch
            } else {
                Plan::Refuse(format!(
                    "{buffer} is not a buffer or temp-table of this frame"
                ))
            }
        }
        Reference::Qualified => Plan::Refuse(
            "a qualified name or a class path is not read: it can load a class and run its \
             static code"
                .to_string(),
        ),
        _ => match split_index(expression) {
            Some((array, index)) => plan_item(plan_reference(data, handles, frame, array), index),
            None => plan_reference(data, handles, frame, expression),
        },
    }
}

// `name[3]` as `name` and 3. The index is a number: `expr::validate` refuses anything else.
fn split_index(text: &str) -> Option<(&str, usize)> {
    let inner = text.strip_suffix(']')?;
    let (array, index) = inner.rsplit_once('[')?;
    Some((array, index.parse().unwrap_or(usize::MAX)))
}

fn plan_reference(data: &FrameData, handles: &Handles, frame: usize, text: &str) -> Plan {
    match expr::classify(text) {
        Reference::Name { name, .. } => plan_name(data, name),
        Reference::Members { parts } => plan_members(data, handles, frame, &parts),
        Reference::Field { .. } | Reference::Qualified => not_in_frame(text),
    }
}

// An item of an array that the lists or the view show as a variable or a parameter. An array
// property would run its getter, so it is refused.
fn plan_item(array: Plan, index: usize) -> Plan {
    let Plan::Answer(item) = array else {
        return array;
    };
    match item.expand {
        Expand::Array {
            expr,
            element,
            extent,
            ..
        } if item.kind == "data" => {
            if (1..=extent).contains(&index) {
                Plan::ArrayItem {
                    array: expr,
                    element,
                    index,
                }
            } else {
                Plan::Refuse(format!("{} has {extent} items, not {index}", item.name))
            }
        }
        Expand::Array { .. } => Plan::Refuse(format!(
            "{} is an array property, so its items are not read: the getter would run",
            item.name
        )),
        _ => Plan::Refuse(format!(
            "{} is not an array variable, so its items are not read",
            item.name
        )),
    }
}

// A name that the lists show is answered from them, as the scopes show it: the value is the one
// that the AVM listed when the frame was read.
fn plan_name(data: &FrameData, name: &str) -> Plan {
    if let Some(parameter) = data.parameter(name) {
        return Plan::Answer(Box::new(Item::from_parameter(parameter)));
    }
    if let Some(variable) = data.variable(name) {
        return Plan::Answer(Box::new(Item::from_variable(variable, "")));
    }
    let table = |rows: &[NamedKind], what: Option<&str>, expand: fn(String) -> Expand| {
        rows.iter()
            .find(|row| row.name.eq_ignore_ascii_case(name))
            .map(|row| {
                let shown = what.unwrap_or_else(|| row.kind.trim());
                Plan::Answer(Box::new(Item::named(
                    &row.name,
                    shown,
                    expand(row.name.clone()),
                )))
            })
    };
    table(&data.buffers, None, Expand::Buffer)
        .or_else(|| table(&data.temp_tables, Some("TEMP-TABLE"), Expand::Buffer))
        .or_else(|| table(&data.datasets, Some("DATASET"), Expand::Dataset))
        .unwrap_or_else(|| not_in_frame(name))
}

fn plan_members(data: &FrameData, handles: &Handles, frame: usize, parts: &[&str]) -> Plan {
    let root_part = parts.first().copied().unwrap_or("");
    let root = base_name(root_part);
    if root.eq_ignore_ascii_case("THIS-OBJECT") {
        return plan_this_object(data, handles, frame, parts);
    }
    // A handle or a dataset takes one attribute.
    let one_member = parts.len() == 2 && !root_part.contains('[') && !parts[1].contains('[');
    if is_handle(data, root) {
        return plan_handle(data, root, one_member, parts);
    }
    if data.is_dataset(root) {
        return plan_attribute(one_member, parts, "a dataset", &DATASET_READ_ATTRIBUTES);
    }
    let is_object = match (data.variable(root), data.parameter(root)) {
        // A property that holds the object runs its getter on the way.
        (Some(variable), _) => {
            variable.kind == MemberKind::Variable
                && (variable.class.is_some() || variable.type_name == OBJECT_ROOT)
        }
        (None, Some(parameter)) => parameter.type_name == OBJECT_ROOT,
        (None, None) => return not_in_frame(root),
    };
    if !is_object {
        return Plan::Refuse(format!(
            "{root} is not an object, a handle or a dataset, so it has no members to read"
        ));
    }
    plan_view(handles, frame, root_part, &parts[1..])
}

// `THIS-OBJECT:member...`. The AVM reads `THIS-OBJECT:name` in the class of the object, so in a
// method of a base class it can reach a property of a derived class that has the name of a
// member of the base class, and run its getter. The member that the view showed is kept under
// its plain name, which the AVM reads in the class of the frame: the answer is that item, and
// what it opens to is asked with the plain name. A name that another row shares has no item.
fn plan_this_object(data: &FrameData, handles: &Handles, frame: usize, parts: &[&str]) -> Plan {
    let Some(first) = parts.get(1).copied() else {
        return not_in_frame("THIS-OBJECT");
    };
    let name = base_name(first);
    if data.shares_name(name) {
        return Plan::Refuse(format!("{name} {SHARED_NAME}"));
    }
    let Some(item) = handles.data_member(frame, name) else {
        return Plan::Refuse(format!(
            "THIS-OBJECT:{name} is not known to be a variable of its class: expand THIS-OBJECT \
             in the Variables view first (a property can run its code when it is read)"
        ));
    };
    if parts.len() == 2 {
        return Plan::Answer(Box::new(item.clone()));
    }
    plan_view(handles, frame, first, &parts[2..])
}

fn is_handle(data: &FrameData, name: &str) -> bool {
    match (data.variable(name), data.parameter(name)) {
        (Some(variable), _) => variable.type_name.eq_ignore_ascii_case("HANDLE"),
        (None, Some(parameter)) => parameter.type_name.eq_ignore_ascii_case("HANDLE"),
        (None, None) => false,
    }
}

// An attribute of a handle that is a local variable or a parameter. A handle that is a member of
// `THIS-OBJECT` can be a property: its getter would run when the AVM reads the handle.
fn plan_handle(data: &FrameData, root: &str, one_member: bool, parts: &[&str]) -> Plan {
    let local = data
        .local(root)
        .is_some_and(|variable| variable.kind == MemberKind::Variable);
    if local || (data.variable(root).is_none() && data.parameter(root).is_some()) {
        return plan_attribute(one_member, parts, "a handle", &HANDLE_ATTRIBUTES);
    }
    Plan::Refuse(format!(
        "{root} is a member of THIS-OBJECT, so it can be a property and its getter would run: \
         an attribute is read only for a handle that is a local variable or a parameter"
    ))
}

// A member path that the Variables view showed: every member of it must be a variable of its
// class, and the answer is the item that the view showed for the last one.
fn plan_view(handles: &Handles, frame: usize, root: &str, members: &[&str]) -> Plan {
    let mut path = root.to_string();
    let mut last = None;
    for part in members {
        let member = format!("{path}:{}", base_name(part));
        let Some(item) = handles.data_member(frame, &member) else {
            return Plan::Refuse(format!(
                "{member} is not known to be a variable of its class: expand its object in the \
                 Variables view first (a property can run its code when it is read)"
            ));
        };
        last = Some(item);
        path = format!("{path}:{part}");
    }
    match last {
        Some(item) => Plan::Answer(Box::new(item.clone())),
        None => not_in_frame(root),
    }
}

fn plan_attribute(one_member: bool, parts: &[&str], what: &str, allowed: &[&str]) -> Plan {
    match parts {
        [_, member] if one_member && is_one_of(allowed, member) => Plan::Watch,
        [_, member, ..] => Plan::Refuse(format!(
            "{member} is not an attribute that the adapter reads from {what}: a member of {what} \
             can be a method"
        )),
        _ => Plan::Refuse(format!("only one attribute of {what} is read")),
    }
}

/// The item that `plan` named with `Plan::ArrayItem`.
///
/// # Errors
///
/// A `SessionError` that ends the call; the inner `Err` is the reason that there is no value.
pub fn array_item<L: Link>(
    client: &mut Client<L>,
    array: &str,
    element: &Element,
    index: usize,
) -> Result<Result<Item, String>, SessionError> {
    let rows = match client.array(array) {
        Ok(rows) => rows,
        Err(error) => return avm_text(client, error).map(Err),
    };
    let row = rows
        .iter()
        .find(|row| usize::try_from(row.index).ok() == Some(index));
    Ok(row
        .map(|row| Item::from_array_item(row, array, element, None))
        .ok_or_else(|| format!("{array} has no item {index} in this frame")))
}

/// The value of an expression that `plan` said to watch, in the selected frame.
///
/// # Errors
///
/// A `SessionError` that ends the call; the inner `Err` is the reason that there is no value.
pub fn evaluate<L: Link>(
    client: &mut Client<L>,
    watches: &mut Watches,
    expression: &str,
) -> Result<Result<Item, String>, SessionError> {
    let row = match watch(client, watches, expression, Budget::Evaluate)? {
        Ok(row) => row,
        Err(text) => return Ok(Err(text)),
    };
    if is_unavailable(&row.value) {
        return Ok(Err(format!("{expression} has no value in this frame")));
    }
    Ok(Ok(Item::typed(
        expression,
        expression.to_string(),
        &row.type_name,
        None,
        &row.value,
    )))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    use oxabl_debug::{Access, BreakpointRequest, Event, MemberKind, ParameterMode, Resume};

    use super::super::scripted;
    use super::super::setvar::Setting;

    fn row(name: &str, ty: &str, class: Option<&str>, kind: MemberKind) -> Variable {
        Variable {
            name: name.into(),
            type_name: ty.into(),
            class: class.map(str::to_string),
            kind,
            extent: 0,
            access: Access::ReadWrite,
            value: Value::Bare("0".into()),
        }
    }

    fn root_links() -> [Variable; 2] {
        ["Next-Sibling", "Prev-Sibling"]
            .map(|name| row(name, OBJECT_ROOT, Some(OBJECT_ROOT), MemberKind::Property))
    }

    #[test]
    fn the_members_of_this_object_start_at_the_root_class() {
        let [next, prev] = root_links();
        let rows = vec![
            row("cOut", "CHARACTER", None, MemberKind::Variable),
            next,
            prev,
            row("Memo", "CHARACTER", None, MemberKind::Property),
        ];
        let (locals, members) = split_variables(&rows);
        assert_eq!(locals.len(), 1);
        assert_eq!(locals[0].name, "cOut");
        assert_eq!(members.len(), 1);
        assert_eq!(members[0].expr, "Memo");
    }

    // The rows of `list variables` in a static method of a class that has no base class, as
    // 12.8.9 gave them: the local, the two links of the root class, a static property and a
    // static variable.
    #[test]
    fn a_static_method_and_a_constructor_split_at_the_marker_too() {
        let [next, prev] = root_links();
        let rows = vec![
            row("iLoc", "INTEGER", None, MemberKind::Variable),
            next,
            prev,
            row("Prop", "INTEGER", None, MemberKind::Property),
            row("iStat", "INTEGER", None, MemberKind::Variable),
        ];
        let (locals, members) = split_variables(&rows);
        assert_eq!(locals.len(), 1);
        assert_eq!(
            members
                .iter()
                .map(|item| item.name.as_str())
                .collect::<Vec<_>>(),
            ["Prop", "iStat"]
        );
        let data = FrameData {
            variables: rows,
            ..FrameData::default()
        };
        let members = data.this_object_data_members();
        assert_eq!(members.len(), 1);
        assert_eq!(members[0].expr, "iStat");
    }

    #[test]
    fn a_frame_that_is_not_a_method_has_locals_only() {
        let rows = vec![row("iCount", "INTEGER", None, MemberKind::Variable)];
        let (locals, members) = split_variables(&rows);
        assert_eq!(locals.len(), 1);
        assert!(members.is_empty());
    }

    #[test]
    fn a_local_with_the_name_of_a_root_property_of_another_type_is_not_the_marker() {
        let rows = vec![row("Next-Sibling", "CHARACTER", None, MemberKind::Variable)];
        assert_eq!(members_start(&rows), None);
    }

    #[test]
    fn the_unavailable_marker_has_two_spellings() {
        assert!(is_unavailable(&Value::Bare("** Unavailable **".into())));
        assert!(is_unavailable(&Value::Bare("**Unavailable**".into())));
        assert!(!is_unavailable(&Value::Text("** Unavailable **".into())));
        assert!(!is_unavailable(&Value::Unknown));
    }

    fn frame_with(variables: Vec<Variable>) -> FrameData {
        FrameData {
            variables,
            datasets: vec![NamedKind {
                name: "dsOrder".into(),
                kind: "DATASET".into(),
            }],
            temp_tables: vec![NamedKind {
                name: "ttOrder".into(),
                kind: "TEMP-TABLE".into(),
            }],
            ..FrameData::default()
        }
    }

    fn is_watch(plan: &Plan) -> bool {
        matches!(plan, Plan::Watch)
    }

    fn refusal(plan: Plan) -> String {
        match plan {
            Plan::Refuse(text) => text,
            other => panic!("not refused: {other:?}"),
        }
    }

    fn array_row(name: &str, kind: MemberKind) -> Variable {
        let mut array = row(name, "INTEGER", None, kind);
        array.extent = 3;
        array.value = Value::Bare("[3]".into());
        array
    }

    fn object_row(name: &str, kind: MemberKind) -> Variable {
        row(name, OBJECT_ROOT, Some("Holder"), kind)
    }

    #[test]
    fn a_name_is_answered_from_the_lists_and_an_unlisted_name_is_refused() {
        let data = frame_with(vec![row("iCount", "INTEGER", None, MemberKind::Variable)]);
        let handles = Handles::default();
        let check = |text: &str| plan(&data, &handles, 0, text);
        assert!(matches!(check("iCount"), Plan::Answer(_)));
        assert!(matches!(check("ttOrder"), Plan::Answer(_)));
        // A keyword, a procedure or a class name has no value, and is not sent.
        assert!(refusal(check("DEFINE")).contains("not a variable"));
        assert!(refusal(check("sub1")).contains("not a variable"));
        assert!(refusal(check("noSuch[2]")).contains("not a variable"));
        // A class path would load the class and run its static constructor.
        assert!(refusal(check("Pkg.Stat:Prop")).contains("static"));
        assert!(refusal(check("noSuch:Prop")).contains("not a variable"));
    }

    #[test]
    fn a_field_of_a_buffer_of_the_frame_is_the_one_watch_of_a_buffer() {
        let data = frame_with(Vec::new());
        let handles = Handles::default();
        assert!(is_watch(&plan(&data, &handles, 0, "ttOrder.ordNum")));
        assert!(is_watch(&plan(&data, &handles, 0, "ttOrder.ordNum[2]")));
        let text = refusal(plan(&data, &handles, 0, "DICTDB.field"));
        assert!(text.contains("not a buffer"), "{text}");
    }

    // A watch stays for the session and the AVM reads it again in every frame, so an item of an
    // array is read with `GET-ARRAY` and never watched.
    #[test]
    fn an_item_of_an_array_variable_is_read_by_get_array_and_never_watched() {
        let data = frame_with(vec![
            array_row("aInt", MemberKind::Variable),
            row("iCount", "INTEGER", None, MemberKind::Variable),
        ]);
        let handles = Handles::default();
        let found = plan(&data, &handles, 0, "aInt[2]");
        let Plan::ArrayItem {
            array,
            element,
            index,
        } = found
        else {
            panic!("not an array item: {found:?}");
        };
        assert_eq!((array.as_str(), index), ("aInt", 2));
        assert_eq!(element, Element::Scalar("INTEGER".into()));
        assert!(refusal(plan(&data, &handles, 0, "aInt[4]")).contains("3 items"));
        assert!(refusal(plan(&data, &handles, 0, "aInt[0]")).contains("3 items"));
        assert!(refusal(plan(&data, &handles, 0, "iCount[2]")).contains("not an array"));
    }

    #[test]
    fn an_item_of_an_array_property_is_refused() {
        let [next, prev] = root_links();
        let data = frame_with(vec![next, prev, array_row("aProp", MemberKind::Property)]);
        let handles = Handles::default();
        let text = refusal(plan(&data, &handles, 0, "aProp[2]"));
        assert!(text.contains("array property"), "{text}");
        // THIS-OBJECT:aVar is a variable of the class, and is read once the view showed it.
        let mut handles = Handles::default();
        let data = frame_with(vec![
            root_links()[0].clone(),
            root_links()[1].clone(),
            array_row("aVar", MemberKind::Variable),
        ]);
        for item in data.this_object_data_members() {
            handles.note_data_member(0, item);
        }
        // The item is read with the plain name: `GET-ARRAY THIS-OBJECT:aVar` is read in the
        // class of the object.
        match plan(&data, &handles, 0, "THIS-OBJECT:aVar[3]") {
            Plan::ArrayItem {
                index: 3, array, ..
            } => assert_eq!(array, "aVar"),
            other => panic!("{other:?}"),
        }
    }

    // The AVM reads a plain name in the class of the frame and `THIS-OBJECT:name` in the class of
    // the object: no read of a member sends the second form, and a member that another row
    // shares the name of is not read at all.
    #[test]
    fn a_member_is_read_with_its_plain_name_or_not_at_all() {
        let [next, prev] = root_links();
        let mut object = row(
            "oTag",
            "Progress.Lang.Object",
            Some("Inner"),
            MemberKind::Variable,
        );
        object.value = Value::Bare("1004  (Class Inner)".into());
        let mut shared = row("aBoth", "INTEGER", None, MemberKind::Variable);
        shared.extent = 3;
        shared.value = Value::Bare("[3]".into());
        let mut local_shared = shared.clone();
        local_shared.kind = MemberKind::Variable;
        let mut own = array_row("aTag", MemberKind::Variable);
        own.extent = 3;
        let data = frame_with(vec![local_shared, next, prev, own, object, shared]);
        let scopes = data.scopes();
        let tag = named(&scopes.this_object, "aTag");
        assert_eq!(tag.expr, "aTag");
        assert!(matches!(&tag.expand, Expand::Array { expr, .. } if expr == "aTag"));
        let object = named(&scopes.this_object, "oTag");
        assert_eq!(
            object.expand,
            Expand::Object {
                expr: "oTag".into(),
                depth: 0
            }
        );
        // The member that a local shares its name with has a reason in place of children.
        let both = named(&scopes.this_object, "aBoth");
        assert!(
            matches!(&both.expand, Expand::Refused(reason) if reason.contains("shares its name"))
        );
        // The local of that name still opens: the plain name reads it.
        assert!(matches!(
            &named(&scopes.locals, "aBoth").expand,
            Expand::Array { expr, .. } if expr == "aBoth"
        ));
        let mut handles = Handles::default();
        let kept = data.this_object_data_members();
        assert!(kept.iter().all(|item| item.name != "aBoth"));
        for item in kept {
            handles.note_data_member(0, item);
        }
        match plan(&data, &handles, 0, "THIS-OBJECT:aTag[2]") {
            Plan::ArrayItem { array, .. } => assert_eq!(array, "aTag"),
            other => panic!("{other:?}"),
        }
        let text = refusal(plan(&data, &handles, 0, "THIS-OBJECT:aBoth[2]"));
        assert!(text.contains("shares its name"), "{text}");
        let text = refusal(plan(&data, &handles, 0, "THIS-OBJECT:aBoth"));
        assert!(text.contains("shares its name"), "{text}");
    }

    #[test]
    fn a_handle_gives_its_attributes_and_nothing_else() {
        let data = frame_with(vec![row("hQuery", "HANDLE", None, MemberKind::Variable)]);
        let handles = Handles::default();
        for attribute in ["NAME", "num-results", "AVAILABLE"] {
            assert!(
                is_watch(&plan(&data, &handles, 0, &format!("hQuery:{attribute}"))),
                "{attribute}"
            );
        }
        for member in ["GET-NEXT", "DELETE-ME", "BUFFER-RELEASE", "QUERY-CLOSE"] {
            let text = refusal(plan(&data, &handles, 0, &format!("hQuery:{member}")));
            assert!(text.contains("not an attribute"), "{member}: {text}");
        }
        assert!(!is_watch(&plan(&data, &handles, 0, "hQuery:NAME:Extra")));
    }

    #[test]
    fn a_handle_that_is_a_member_of_this_object_gives_no_attribute() {
        // A property that holds a handle runs its getter when the AVM reads the handle.
        let [next, prev] = root_links();
        let data = frame_with(vec![
            row("hLocal", "HANDLE", None, MemberKind::Variable),
            next,
            prev,
            row("hProp", "HANDLE", None, MemberKind::Property),
            row("hData", "HANDLE", None, MemberKind::Variable),
        ]);
        let handles = Handles::default();
        assert!(is_watch(&plan(&data, &handles, 0, "hLocal:NAME")));
        for name in ["hProp", "hData"] {
            let text = refusal(plan(&data, &handles, 0, &format!("{name}:NAME")));
            assert!(text.contains("member of THIS-OBJECT"), "{name}: {text}");
        }
        // A row of a property in a list that has no members: still not a handle to read.
        let data = frame_with(vec![row("hProp", "HANDLE", None, MemberKind::Property)]);
        assert!(!is_watch(&plan(&data, &handles, 0, "hProp:NAME")));
    }

    #[test]
    fn a_dataset_gives_its_attributes_and_nothing_else() {
        let data = frame_with(Vec::new());
        let handles = Handles::default();
        assert!(is_watch(&plan(&data, &handles, 0, "dsOrder:NUM-BUFFERS")));
        let text = refusal(plan(&data, &handles, 0, "dsOrder:GET-BUFFER-HANDLE"));
        assert!(text.contains("not an attribute"), "{text}");
    }

    #[test]
    fn a_member_of_an_object_is_answered_from_the_view_and_never_watched() {
        let data = frame_with(vec![
            object_row("oHolder", MemberKind::Variable),
            object_row("oProp", MemberKind::Property),
        ]);
        let mut handles = Handles::default();
        let unknown = refusal(plan(&data, &handles, 0, "oHolder:Hits"));
        assert!(unknown.contains("expand its object"), "{unknown}");
        // The view showed `Tag` as a variable of the class: the answer is the item it showed.
        let tag = Item::from_variable(&row("Tag", "CHARACTER", None, MemberKind::Variable), "");
        let tag = Item {
            expr: "oHolder:Tag".into(),
            value: "\"tag\"".into(),
            ..tag
        };
        handles.note_data_member(0, tag);
        for text in ["oHolder:Tag", "OHOLDER:tag"] {
            let Plan::Answer(item) = plan(&data, &handles, 0, text) else {
                panic!("{text} is not answered");
            };
            assert_eq!(item.value, "\"tag\"");
        }
        assert!(!is_watch(&plan(&data, &handles, 0, "oHolder:Hits")));
        // Each member of a path must be known, and the frame is part of the key.
        assert!(refusal(plan(&data, &handles, 0, "oHolder:Inner:Memo")).contains("oHolder:Inner"));
        for path in ["oHolder:Inner", "oHolder:Inner:Memo"] {
            let item = Item::from_variable(&row("x", "CHARACTER", None, MemberKind::Variable), "");
            handles.note_data_member(
                0,
                Item {
                    expr: path.into(),
                    ..item
                },
            );
        }
        assert!(matches!(
            plan(&data, &handles, 0, "oHolder:Inner:Memo"),
            Plan::Answer(_)
        ));
        assert!(!matches!(
            plan(&data, &handles, 1, "oHolder:Inner:Memo"),
            Plan::Answer(_)
        ));
        // The object that a property holds runs the getter on the way to its members.
        let item = Item::from_variable(&row("Tag", "CHARACTER", None, MemberKind::Variable), "");
        handles.note_data_member(
            0,
            Item {
                expr: "oProp:Tag".into(),
                ..item
            },
        );
        let text = refusal(plan(&data, &handles, 0, "oProp:Tag"));
        assert!(text.contains("not an object"), "{text}");
    }

    #[test]
    fn the_members_of_this_object_are_known_from_the_list_of_the_frame() {
        let [next, prev] = root_links();
        let data = frame_with(vec![
            next,
            prev,
            row("Tag", "CHARACTER", None, MemberKind::Variable),
            row("Memo", "CHARACTER", None, MemberKind::Property),
        ]);
        let mut handles = Handles::default();
        for item in data.this_object_data_members() {
            handles.note_data_member(0, item);
        }
        assert!(matches!(
            plan(&data, &handles, 0, "THIS-OBJECT:Tag"),
            Plan::Answer(_)
        ));
        // A property is never answered through THIS-OBJECT, and never watched.
        assert!(
            refusal(plan(&data, &handles, 0, "THIS-OBJECT:Memo")).contains("expand THIS-OBJECT")
        );
        // A property is shown from the list, as the scope shows it.
        assert!(matches!(plan(&data, &handles, 0, "Memo"), Plan::Answer(_)));
    }

    // The AVM reads every watch of a session in the frame it is on at each `show watch`.
    #[test]
    fn a_watch_that_names_a_property_in_the_frame_blocks_every_read_there() {
        let (mut client, script) = scripted::stopped();
        let mut watches = Watches::default();
        // A watch of an attribute of the handle `hItem`, which is a local of a procedure.
        script.feed(&["MSG_WATCHPOINTS;1;hItem:NAME;CHARACTER;0;R;\"x\";\n"]);
        let procedure = frame_with(vec![row("hItem", "HANDLE", None, MemberKind::Variable)]);
        watches.bind(Some(&procedure));
        let first = evaluate(&mut client, &mut watches, "hItem:NAME");
        assert!(matches!(first, Ok(Ok(_))), "{first:?}");
        let sent = script.sent().len();
        // In a method, `hItem` is a property: no command is sent, and the reason names it.
        let [next, prev] = root_links();
        let method = frame_with(vec![
            next,
            prev,
            row("hItem", "HANDLE", None, MemberKind::Property),
        ]);
        watches.bind(Some(&method));
        let blocked = evaluate(&mut client, &mut watches, "ttOrder.ordNum");
        let Ok(Err(reason)) = blocked else {
            panic!("a read in the frame was sent: {blocked:?}");
        };
        assert!(reason.contains("hitem"), "{reason}");
        assert_eq!(script.sent().len(), sent, "the AVM was not asked");
        // Where it is a variable again, the reads go on. A frame that was not checked blocks.
        watches.bind(Some(&procedure));
        assert_eq!(watches.refusal(), None);
        watches.bind(None);
        assert!(watches.refusal().is_some());
    }

    // A watched root that the frame does not show as a local handle, a parameter or a dataset can
    // be a class that the AVM reads as a static member, or a property that it does not list.
    #[test]
    fn a_watch_whose_root_the_frame_does_not_show_as_safe_blocks_every_read_there() {
        let (mut client, script) = scripted::stopped();
        let mut watches = Watches::default();
        script.feed(&["MSG_WATCHPOINTS;1;hLocal:NAME;CHARACTER;0;R;\"x\";\n"]);
        let procedure = frame_with(vec![row("hLocal", "HANDLE", None, MemberKind::Variable)]);
        watches.bind(Some(&procedure));
        assert!(matches!(
            evaluate(&mut client, &mut watches, "hLocal:NAME"),
            Ok(Ok(_))
        ));
        let sent = script.sent().len();
        let [next, prev] = root_links();
        let other_frames = [
            // The frame lists nothing of that name.
            ("not listed", FrameData::default()),
            // A variable that is not a handle.
            (
                "an integer",
                frame_with(vec![row("hLocal", "INTEGER", None, MemberKind::Variable)]),
            ),
            // A member of the class that is a variable, not a local.
            (
                "a member",
                frame_with(vec![
                    next.clone(),
                    prev.clone(),
                    row("hLocal", "HANDLE", None, MemberKind::Variable),
                ]),
            ),
        ];
        for (what, data) in &other_frames {
            watches.bind(Some(data));
            let blocked = evaluate(&mut client, &mut watches, "ttOrder.ordNum");
            assert!(matches!(blocked, Ok(Err(_))), "{what}: {blocked:?}");
            assert_eq!(script.sent().len(), sent, "{what}: the AVM was asked");
        }
        // A parameter of type HANDLE, and a dataset, are safe.
        let mut with_parameter = FrameData::default();
        with_parameter.parameters.push(Parameter {
            mode: ParameterMode::Input,
            name: "hLocal".into(),
            type_name: "HANDLE".into(),
            extent: 0,
            access: Access::ReadWrite,
            value: Value::Bare("0".into()),
        });
        watches.bind(Some(&with_parameter));
        assert_eq!(watches.refusal(), None);
        let mut with_dataset = FrameData::default();
        with_dataset.datasets.push(NamedKind {
            name: "hLocal".into(),
            kind: "DATASET".into(),
        });
        watches.bind(Some(&with_dataset));
        assert_eq!(watches.refusal(), None);
    }

    // The lists of a stopped session whose reply to a `break` is still due: the next error frame
    // closes the session, because the client cannot tell whose it is.
    fn stopped_with_a_break_reply_due() -> (Client<scripted::Script>, scripted::Script) {
        let (mut client, script) = scripted::stopped();
        assert!(client.resume(Resume::Continue).is_ok());
        let request = BreakpointRequest {
            path: "/work/a.p".into(),
            line: 30,
        };
        assert!(client.set_breakpoints(&[request]).is_ok());
        script.feed(&[
            "MSG_STATUS;\nStopped at 30 in a.p. (3061)\n",
            "MSG_ENTER;",
            &scripted::listing("a.p", 30),
        ]);
        let stop = client.wait_stop(Duration::from_secs(1));
        assert!(matches!(stop, Ok(Event::Stopped(_))), "{stop:?}");
        assert_eq!(client.state(), State::Stopped);
        (client, script)
    }

    #[test]
    fn an_error_frame_that_ends_the_session_is_not_a_child_of_the_view() {
        let (mut client, script) = stopped_with_a_break_reply_due();
        script.feed(&["MSG_ERROR;\nboom (1)\n"]);
        let found = children(
            &mut client,
            &mut Watches::default(),
            &Expand::Buffer("ttOrder".into()),
            (0, 10),
        );
        assert!(
            matches!(found, Err(SessionError::Avm { .. })),
            "the error belongs to the session, not to the value: {found:?}"
        );
        assert_eq!(client.state(), State::Closed);
    }

    #[test]
    fn an_error_frame_that_ends_the_session_is_not_the_text_of_a_watch() {
        let (mut client, script) = stopped_with_a_break_reply_due();
        script.feed(&["MSG_ERROR;\nboom (1)\n"]);
        let mut watches = Watches::default();
        watches.bind(Some(&FrameData::default()));
        let found = evaluate(&mut client, &mut watches, "iCount");
        assert!(
            matches!(found, Err(SessionError::Avm { .. })),
            "the error belongs to the session, not to the value: {found:?}"
        );
        assert_eq!(client.state(), State::Closed);
    }

    #[test]
    fn an_error_about_one_value_is_an_item_while_the_session_is_in_step() {
        let (mut client, script) = scripted::stopped();
        script.feed(&["MSG_FIELDS_ERR;nothing is an invalid buffer reference\n"]);
        let found = children(
            &mut client,
            &mut Watches::default(),
            &Expand::Buffer("nothing".into()),
            (0, 10),
        );
        let Ok(found) = found else {
            panic!("an error about a value is a child: {found:?}");
        };
        assert_eq!(found.items[0].name, "error");
        assert_eq!(client.state(), State::Stopped);
    }

    #[test]
    fn a_frame_is_asked_about_and_the_newest_is_selected_again() {
        let (mut client, script) = scripted::stopped();
        let listing = scripted::listing("a.p", 42);
        script.feed(&[&scripted::stack(0), &listing, &scripted::stack(1)]);
        script.feed(&[
            &scripted::stack(1),
            "MSG_LISTING;/work/a.p;a.p (LOCAL);/work/a.p;1;0;24",
        ]);
        script.feed(&[&scripted::stack(0)]);
        let answer = at_frame(&mut client, 1, |_| Ok(7));
        assert_eq!(answer.ok(), Some(7));
        assert_eq!(client.state(), State::Stopped);
        let sent = script.sent();
        assert_eq!(
            sent,
            [
                "show stack-ide",
                "up",
                "show stack-ide",
                "show stack-ide",
                "down",
                "show stack-ide"
            ]
        );
    }

    #[test]
    fn a_move_that_fails_half_way_is_undone_and_the_session_goes_on() {
        let (mut client, script) = scripted::stopped();
        let refused = "MSG_STATUS;\nAlready at the top call level. (3070)\n";
        // The first `up` works and the second is refused: the AVM stays on the caller.
        script.feed(&[&scripted::stack(0), &scripted::listing("a.p", 42), refused]);
        script.feed(&[&scripted::stack(1)]);
        // Back to the newest frame.
        script.feed(&[
            &scripted::stack(1),
            &scripted::listing("a.p", 24),
            &scripted::stack(0),
        ]);
        let asked = std::cell::Cell::new(false);
        let answer = at_frame(&mut client, 2, |_| {
            asked.set(true);
            Ok(())
        });
        assert!(answer.is_err());
        assert!(
            !asked.get(),
            "no question is asked about a frame that was not reached"
        );
        assert_eq!(client.state(), State::Stopped);
        assert_eq!(
            script.sent().last().map(String::as_str),
            Some("show stack-ide")
        );
        assert!(script.sent().contains(&"down".to_string()));
    }

    #[test]
    fn a_session_that_cannot_go_back_to_the_newest_frame_ends() {
        let (mut client, script) = scripted::stopped();
        let top = "MSG_STATUS;\nAlready at the top call level. (3070)\n";
        let bottom = "MSG_STATUS;\nAlready at the bottom call level. (3067)\n";
        script.feed(&[&scripted::stack(0), &scripted::listing("a.p", 42), top]);
        script.feed(&[&scripted::stack(1)]);
        // The way back is refused too: the AVM stays on the caller.
        script.feed(&[&scripted::stack(1), bottom, &scripted::stack(1)]);
        let answer = at_frame(&mut client, 2, |_| Ok(()));
        assert!(answer.is_err());
        assert_eq!(
            client.state(),
            State::Closed,
            "later answers would be about another frame than the one asked for"
        );
    }

    fn clear_watches() -> Watches {
        let mut watches = Watches::default();
        watches
            .check(Some(&FrameData::default()))
            .expect("no watch: nothing to refuse");
        watches
    }

    const STACK: &str = "STACK-IDE;\nY;5;*LOCAL*;N;/work/a.p;/work/a.p;*NO_LABEL*;/work/a.p;5;\n\n";

    fn shown(expression: &str, value: &str) -> String {
        format!("MSG_ERROR;\n     (/work/a.p:5) {expression} = {value}\n")
    }

    #[test]
    fn a_handle_opens_as_the_attributes_of_its_type_and_the_ones_that_gave_no_value_are_left_out() {
        let (mut client, script) = scripted::stopped();
        script.feed(&[&shown("hQ:TYPE", "\u{12}7\"QUERY\""), STACK]);
        script.feed(&[
            &shown("hQ:NAME", "\u{12}2\"\""),
            &shown("hQ:IS-OPEN", "yes"),
            "MSG_ERROR;\nThis expression is not a valid widget reference\n",
            STACK,
        ]);
        let children = handle(&mut client, &clear_watches(), "hQ", 0, 100).expect("the attributes");
        let names: Vec<&str> = children.items.iter().map(|i| i.name.as_str()).collect();
        assert_eq!(names, ["TYPE", "NAME", "IS-OPEN"]);
        assert!(children.items.iter().all(|item| item.read_only));
        assert_eq!(children.items[2].value, "yes");
        let sent = script.sent();
        assert_eq!(sent[0], "display hQ:TYPE");
        assert!(sent.iter().all(|c| {
            !["GET-", "QUERY-OPEN", "QUERY-CLOSE", "QUERY-PREPARE"]
                .iter()
                .any(|method| c.contains(method))
        }));
        assert!(sent.iter().all(|c| !c.starts_with("watch")));
    }

    #[test]
    fn a_handle_with_no_type_is_the_text_of_the_avm() {
        let (mut client, script) = scripted::stopped();
        script.feed(&[
            "MSG_ERROR;\nInvalid handle. Not initialized or points to a deleted object. (3135)\n",
            STACK,
        ]);
        let children = handle(&mut client, &clear_watches(), "hGone", 0, 100).expect("an item");
        assert_eq!(children.items.len(), 1);
        assert_eq!(children.items[0].name, "error");
        assert!(children.items[0].value.contains("3135"));
    }

    // A method name that is read as an attribute gives no value, but a name in the table that is a
    // method would be sent for every handle that opens: no entry may name one.
    #[test]
    fn no_attribute_of_the_handle_table_is_a_method() {
        let verbs = [
            "GET-", "SET-", "ADD-", "DELETE", "CREATE", "EMPTY", "COPY", "WRITE", "READ", "FILL",
            "SAVE", "CLEAR", "RUN", "APPLY", "CLOSE", "OPEN",
        ];
        for (kind, attributes) in HANDLE_TABLE {
            for (attribute, _) in attributes {
                assert!(
                    verbs.iter().all(|verb| !attribute.starts_with(verb)),
                    "{kind}:{attribute}"
                );
            }
        }
        assert_eq!(attributes_of("socket"), &[] as &[(&str, &str)]);
        assert_eq!(attributes_of("NEW-KIND"), HANDLE_FALLBACK);
    }

    #[test]
    fn only_a_temp_table_has_fields_that_are_set() {
        let data = FrameData {
            temp_tables: vec![NamedKind {
                name: "ttA".into(),
                kind: "TEMP-TABLE".into(),
            }],
            buffers: vec![
                NamedKind {
                    name: "bTT".into(),
                    kind: "EXPLICIT TEMP-TABLE (for ttA)".into(),
                },
                NamedKind {
                    name: "bFile".into(),
                    kind: "EXPLICIT (for _File)".into(),
                },
                NamedKind {
                    name: "_File".into(),
                    kind: "IMPLICIT ".into(),
                },
            ],
            ..FrameData::default()
        };
        assert!(data.is_temp_table("ttA") && data.is_temp_table("BTT"));
        assert!(!data.is_temp_table("bFile") && !data.is_temp_table("_File"));
        assert!(!data.is_temp_table("nosuch"));
    }

    #[test]
    fn a_set_value_is_written_into_the_lists_of_its_frame() {
        let [next, prev] = root_links();
        let mut data = frame_with(vec![
            row("iNum", "INTEGER", None, MemberKind::Variable),
            next,
            prev,
            row("Tag", "CHARACTER", None, MemberKind::Variable),
        ]);
        data.parameters.push(parameter("ioNum"));
        data.note_set(Some(AssignKind::Variable), "iNum", &Value::Bare("9".into()));
        data.note_set(None, "Tag", &Value::Text("x".into()));
        data.note_set(
            Some(AssignKind::Variable),
            "nosuch",
            &Value::Bare("1".into()),
        );
        data.note_set(
            Some(AssignKind::Parameter),
            "ioNum",
            &Value::Bare("4".into()),
        );
        assert_eq!(data.variables[0].value, Value::Bare("9".into()));
        assert_eq!(data.variables[3].value, Value::Text("x".into()));
        assert_eq!(data.parameters[0].value, Value::Bare("4".into()));
        // An item of an array has no row.
        data.note_set(
            Some(AssignKind::Variable),
            "iNum[2]",
            &Value::Bare("1".into()),
        );
        assert_eq!(data.variables[0].value, Value::Bare("9".into()));
    }

    fn parameter(name: &str) -> Parameter {
        Parameter {
            mode: oxabl_debug::ParameterMode::InputOutput,
            name: name.into(),
            type_name: "INTEGER".into(),
            extent: 0,
            access: oxabl_debug::Access::ReadWrite,
            value: Value::Bare("1".into()),
        }
    }

    #[test]
    fn a_frame_lists_the_storage_of_a_target_unless_a_property_has_its_name() {
        let [next, prev] = root_links();
        let mut data = frame_with(vec![
            row("iAfter", "INTEGER", None, MemberKind::Variable),
            row("aInt", "INTEGER", None, MemberKind::Variable),
            next,
            prev,
            row("Tag", "INTEGER", None, MemberKind::Property),
            row("Tag", "INTEGER", None, MemberKind::Variable),
        ]);
        data.parameters.push(parameter("ioNum"));
        let variable = Some(AssignKind::Variable);
        assert!(data.lists(variable, "iAfter"));
        assert!(data.lists(variable, "aInt[2]"));
        assert!(!data.lists(variable, "nosuch"));
        assert!(!data.lists(variable, "ioNum"));
        assert!(data.lists(Some(AssignKind::Parameter), "ioNum"));
        assert!(data.lists(Some(AssignKind::Field), "ttOrder.f1"));
        assert!(!data.lists(Some(AssignKind::Field), "bFile.f1"));
        // A name that a property shares is not read in this frame.
        assert!(!data.lists(None, "Tag"));
    }

    fn named<'a>(items: &'a [Item], name: &str) -> &'a Item {
        items.iter().find(|item| item.name == name).expect(name)
    }

    fn is_set(item: &Item) -> bool {
        matches!(item.setting, Setting::Allowed { .. })
    }

    // The AVM reads `THIS-OBJECT:name` in the class of the object and a plain name in the class
    // of the frame; a name that two rows of the frame share is not told apart.
    #[test]
    fn a_name_that_the_avm_could_take_for_a_property_is_not_set() {
        let [next, prev] = root_links();
        let mut shadow = row("hProp", "HANDLE", None, MemberKind::Variable);
        shadow.value = Value::Bare("1002".into());
        let mut data = frame_with(vec![
            row("Prop", "INTEGER", None, MemberKind::Variable),
            shadow,
            row("aLoc", "INTEGER", None, MemberKind::Variable),
            next,
            prev,
            row("Prop", "INTEGER", None, MemberKind::Property),
            row("hProp", "HANDLE", None, MemberKind::Property),
            row("Plain", "CHARACTER", None, MemberKind::Variable),
            row("Both", "CHARACTER", None, MemberKind::Variable),
            row("both", "CHARACTER", None, MemberKind::Variable),
        ]);
        data.variables[2].extent = 3;
        data.variables[2].value = Value::Bare("[3]".into());
        data.parameters.push(parameter("Prop"));
        data.parameters.push(parameter("ioNum"));
        let scopes = data.scopes();
        // A local or a parameter that has the name of a property: no set, no items, no handle.
        assert!(!is_set(named(&scopes.locals, "Prop")));
        assert!(!is_set(named(&scopes.locals, "hProp")));
        assert_eq!(named(&scopes.locals, "hProp").expand, Expand::None);
        assert!(!is_set(named(&scopes.parameters, "Prop")));
        assert!(is_set(named(&scopes.parameters, "ioNum")));
        let array = named(&scopes.locals, "aLoc");
        assert!(matches!(&array.expand, Expand::Array { set: Some(_), .. }));
        // A member is named with its plain name, and only when no other row has the name.
        let plain = named(&scopes.this_object, "Plain");
        assert!(matches!(
            &plain.setting,
            Setting::Allowed { word: None, target, .. } if target == "Plain"
        ));
        assert!(!is_set(named(&scopes.this_object, "Both")));
        // The property itself, and a member that a local of that name hides.
        assert!(!is_set(named(&scopes.this_object, "Prop")));
    }

    #[test]
    fn a_local_that_hides_nothing_is_set_and_a_handle_in_a_frame_without_properties_opens() {
        let mut handle_row = row("hQ", "HANDLE", None, MemberKind::Variable);
        handle_row.value = Value::Bare("1002".into());
        let data = frame_with(vec![
            row("iNum", "INTEGER", None, MemberKind::Variable),
            handle_row,
        ]);
        let scopes = data.scopes();
        assert!(is_set(named(&scopes.locals, "iNum")));
        assert_eq!(
            named(&scopes.locals, "hQ").expand,
            Expand::Handle("hQ".into())
        );
    }

    #[test]
    fn a_property_that_holds_a_handle_never_opens_even_with_no_links_in_the_list() {
        // The list has no row of the root class, so every row is a local: a row that the AVM
        // calls a property is still not opened.
        let mut property = row("hP", "HANDLE", None, MemberKind::Property);
        property.value = Value::Bare("1002".into());
        let scopes = frame_with(vec![property]).scopes();
        assert_eq!(named(&scopes.locals, "hP").expand, Expand::None);
    }

    #[test]
    fn a_handle_is_not_opened_in_a_frame_that_a_watch_closes() {
        let mut watches = Watches::default();
        watches.roots.insert("oHolder".into());
        let data = frame_with(vec![row("oHolder", "Holder", None, MemberKind::Property)]);
        assert!(watches.check(Some(&data)).is_err());
        let (mut client, script) = scripted::stopped();
        let children = handle(&mut client, &watches, "hQ", 0, 100).expect("an item");
        assert_eq!(children.items[0].name, "error");
        assert!(children.items[0].value.contains("oHolder is watched"));
        assert!(
            script.sent().is_empty(),
            "nothing was sent: {:?}",
            script.sent()
        );
    }

    // The attributes of a procedure handle that may ask an AppServer are read only after `PROXY`
    // and `REMOTE` said `no`.
    fn procedure_handle(proxy: &str, remote: &str) -> (Vec<String>, Vec<String>) {
        let (mut client, script) = scripted::stopped();
        script.feed(&[&shown("hP:TYPE", "\u{12}11\"PROCEDURE\""), STACK]);
        script.feed(&[
            &shown("hP:NAME", "\u{12}5\"p.p\""),
            &shown("hP:PROXY", proxy),
            &shown("hP:REMOTE", remote),
            STACK,
        ]);
        script.feed(&[&shown("hP:INTERNAL-ENTRIES", "\u{12}5\"a,b\""), STACK]);
        let children = handle(&mut client, &clear_watches(), "hP", 0, 100).expect("the attributes");
        let names = children
            .items
            .iter()
            .map(|item| item.name.clone())
            .collect();
        (names, script.sent())
    }

    #[test]
    fn internal_entries_of_a_procedure_are_read_only_when_it_is_neither_proxy_nor_remote() {
        let (names, sent) = procedure_handle("no", "no");
        assert!(
            names.contains(&"INTERNAL-ENTRIES".to_string()),
            "{names:?} {sent:?}"
        );
        assert!(sent.contains(&"display hP:INTERNAL-ENTRIES".to_string()));
        for (proxy, remote) in [("yes", "no"), ("no", "yes"), ("yes", "yes")] {
            let (names, sent) = procedure_handle(proxy, remote);
            assert!(
                !names.contains(&"INTERNAL-ENTRIES".to_string()),
                "{names:?}"
            );
            assert!(
                sent.iter()
                    .all(|command| !command.contains("INTERNAL-ENTRIES")),
                "{sent:?}"
            );
            assert!(names.contains(&"PROXY".to_string()));
        }
    }

    #[test]
    fn internal_entries_are_not_read_when_proxy_or_remote_gave_no_answer() {
        let (mut client, script) = scripted::stopped();
        script.feed(&[&shown("hP:TYPE", "\u{12}11\"PROCEDURE\""), STACK]);
        script.feed(&[
            "MSG_ERROR;\nThis expression is not a valid widget reference\n",
            STACK,
        ]);
        let children = handle(&mut client, &clear_watches(), "hP", 0, 100).expect("the attributes");
        assert_eq!(children.items.len(), 1, "only TYPE");
        assert!(
            script
                .sent()
                .iter()
                .all(|c| !c.contains("INTERNAL-ENTRIES"))
        );
    }
}
