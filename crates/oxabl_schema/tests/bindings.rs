//! `Bindings`: one event script for each recorded step of the design
//! (`docs/design/multi-database.md`, the check table of "The level of a
//! buffer") and for each bullet of "A taint only takes answers away".
//!
//! `dba` and `dbb` are connected in both orders, as the runs were. A script
//! makes the calls that a driver makes for its program.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_schema::{
    BINDINGS_MAX, Binding, Bindings, BlockKind, Buffer, Cell, DatabaseFile, DatabaseFiles,
    DatabaseId, DatabaseScope, Lookup, NotKnownReason, Operand, Place, Qualifier, Schema,
    SchemaLoader, Spelling, StatementForm, TaintAt, TriggerEvent, UnitKind, Written, cell,
    fold_atom, record_function_operand, spelling,
};
use oxabl_workspace::InMemoryFileSystem;

use Operand as O;
use StatementForm as S;

fn df(tables: &[(&str, &[&str])]) -> String {
    let mut text = String::new();
    for (table, fields) in tables {
        text.push_str(&format!("ADD TABLE \"{table}\"\n\n"));
        for field in *fields {
            text.push_str(&format!(
                "ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n"
            ));
        }
    }
    text
}

fn dba_tables() -> Vec<(&'static str, &'static [&'static str])> {
    vec![
        ("acct", &["k", "ka"]),
        ("onlya", &["x"]),
        ("invoice", &["k"]),
        ("item", &["k"]),
        ("p", &["c"]),
        ("q", &["c"]),
    ]
}

fn dbb_tables() -> Vec<(&'static str, &'static [&'static str])> {
    vec![("acct", &["k", "kb"]), ("itemx", &["k"]), ("onlyb", &["y"])]
}

/// The schema of the databases, in connection order.
fn load(databases: &[(&str, Option<String>)], aliases: &[(&str, &str)]) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let files: Vec<DatabaseFiles> = databases
        .iter()
        .enumerate()
        .map(|(at, (name, text))| DatabaseFiles {
            name: (*name).to_owned(),
            files: text
                .iter()
                .map(|text| {
                    let path = PathBuf::from(format!("/schema/{name}.df"));
                    fs.insert(path.clone(), text.clone());
                    DatabaseFile {
                        id: FileId::new(at as u32 + 1),
                        path,
                    }
                })
                .collect(),
        })
        .collect();
    let aliases: Vec<(String, DatabaseId)> = aliases
        .iter()
        .map(|(alias, database)| {
            let at = databases.iter().position(|(name, _)| name == database);
            let at = u8::try_from(at.expect("an alias of a listed database")).unwrap();
            ((*alias).to_owned(), DatabaseId::new(at))
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &aliases, &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

/// `dba` and `dbb` with the alias `app` of `dba`, `dba` first or second.
fn pair(dba_first: bool) -> Schema {
    let mut databases = vec![
        ("dba", Some(df(&dba_tables()))),
        ("dbb", Some(df(&dbb_tables()))),
    ];
    if !dba_first {
        databases.reverse();
    }
    load(&databases, &[("app", "dba")])
}

/// Run `script` with `dba` connected first and then with `dbb` first.
fn both(script: impl Fn(&mut Script)) {
    for dba_first in [true, false] {
        let schema = pair(dba_first);
        script(&mut Script::new(&schema));
    }
}

struct Script<'s> {
    schema: &'s Schema,
    bindings: Bindings,
}

/// A written name as a driver reads it.
enum Named<'n> {
    Table(Buffer<'n>),
    NotKnown {
        written: &'n str,
        qualified: bool,
        reason: NotKnownReason,
    },
}

impl<'s> Script<'s> {
    fn new(schema: &'s Schema) -> Self {
        let mut bindings = Bindings::new();
        bindings.enter_unit(UnitKind::Main, false);
        Script { schema, bindings }
    }

    fn named<'n>(&self, name: &'n str) -> Named<'n> {
        let (qualifier, written) = match name.split_once('.') {
            Some((qualifier, table)) => (Some(qualifier), table),
            None => (None, name),
        };
        let not_known = |reason| Named::NotKnown {
            written,
            qualified: qualifier.is_some(),
            reason,
        };
        let scope = match qualifier {
            Some(q) => match self.schema.database_named(&fold_atom(q)) {
                Some(database) => DatabaseScope::In(database),
                None => return not_known(NotKnownReason::UnknownQualifier),
            },
            None => DatabaseScope::Any,
        };
        let qualifier = match qualifier {
            None => Qualifier::None,
            Some("dictdb") => Qualifier::DictDb,
            Some("app") => Qualifier::Alias("app"),
            Some(_) => Qualifier::Logical,
        };
        if qualifier == Qualifier::None {
            match self.bindings.lookup(written, self.schema).binding {
                Binding::Bound(table) => {
                    return Named::Table(Buffer {
                        table,
                        written,
                        qualifier,
                    });
                }
                Binding::Unknown => return not_known(NotKnownReason::Binding),
                Binding::Many(_) => panic!("the compiler refuses `{name}`"),
                Binding::None => {}
            }
        }
        match self.schema.lookup_table(&fold_atom(written), scope).lookup {
            Lookup::One(table) => Named::Table(Buffer {
                table,
                written,
                qualifier,
            }),
            other => panic!("the compiler refuses `{name}`: {other:?}"),
        }
    }

    /// One more table of the current statement.
    fn with(&mut self, form: S, operand: O, name: &str) -> &mut Self {
        match self.named(name) {
            Named::Table(buffer) => self.bindings.reference(self.schema, form, operand, buffer),
            Named::NotKnown {
                written,
                qualified,
                reason,
            } => self.bindings.taint_written(
                self.schema,
                Written {
                    table: written,
                    qualified,
                    reason,
                },
                TaintAt::Statement,
            ),
        }
        self
    }

    /// A statement of `form` that names `name` at `operand`.
    fn stmt(&mut self, form: S, operand: O, name: &str) -> &mut Self {
        self.bindings.begin_statement();
        self.with(form, operand, name)
    }

    fn find(&mut self, name: &str) -> &mut Self {
        self.stmt(S::Find, O::Record, name)
    }

    /// A block with a header that names `names`.
    fn header(&mut self, kind: BlockKind, form: S, names: &[&str]) -> &mut Self {
        self.bindings.begin_statement();
        self.bindings.enter_block(kind);
        for name in names {
            match self.named(name) {
                Named::Table(buffer) => self.bindings.header(self.schema, form, buffer),
                Named::NotKnown {
                    written,
                    qualified,
                    reason,
                } => self.bindings.taint_written(
                    self.schema,
                    Written {
                        table: written,
                        qualified,
                        reason,
                    },
                    TaintAt::Header,
                ),
            }
        }
        self
    }

    fn for_each(&mut self, names: &[&str]) -> &mut Self {
        self.header(BlockKind::For, S::ForEach, names)
    }

    fn do_for(&mut self, name: &str) -> &mut Self {
        self.header(BlockKind::DoFor, S::DoFor, &[name])
    }

    fn do_preselect(&mut self, name: &str) -> &mut Self {
        self.header(BlockKind::DoPreselect, S::DoPreselect, &[name])
    }

    fn repeat_for(&mut self, name: &str) -> &mut Self {
        self.header(BlockKind::Repeat, S::RepeatFor, &[name])
    }

    fn repeat_preselect(&mut self, name: &str) -> &mut Self {
        self.header(BlockKind::Repeat, S::RepeatPreselect, &[name])
    }

    fn repeat(&mut self) -> &mut Self {
        self.header(BlockKind::Repeat, S::Expression, &[])
    }

    fn plain(&mut self) -> &mut Self {
        self.header(BlockKind::Plain, S::Expression, &[])
    }

    fn end(&mut self) -> &mut Self {
        self.bindings.leave_block();
        self
    }

    fn unit(&mut self, kind: UnitKind) -> &mut Self {
        self.bindings.enter_unit(kind, false);
        self
    }

    fn leave(&mut self) -> &mut Self {
        self.bindings.leave_unit();
        self
    }

    /// Enter the block of a trigger on `name`.
    fn on(&mut self, event: TriggerEvent, name: &str) -> &mut Self {
        self.bindings.begin_statement();
        self.unit(UnitKind::TableTrigger);
        let Named::Table(buffer) = self.named(name) else {
            panic!("a trigger names a known table");
        };
        self.bindings.open_event_table(self.schema, event, buffer);
        self
    }

    /// What the unqualified `name` means here.
    fn means(&self, name: &str) -> &str {
        match self.bindings.lookup(name, self.schema).binding {
            Binding::Bound(table) => self.schema.qualified_name(table),
            Binding::Many(_) => "many",
            Binding::Unknown => "unknown",
            Binding::None => {
                let answer = self
                    .schema
                    .lookup_table(&fold_atom(name), DatabaseScope::Any);
                match answer.lookup {
                    Lookup::One(table) => self.schema.qualified_name(table),
                    Lookup::Ambiguous { .. } => "425",
                    Lookup::NotKnown { .. } => "not known",
                    Lookup::None => "no table",
                }
            }
        }
    }

    #[track_caller]
    fn is(&mut self, name: &str, expected: &str) -> &mut Self {
        assert_eq!(self.means(name), expected, "`{name}`");
        self
    }
}

// ----- The recorded steps -----

#[test]
fn mb01_mb02_a_find_binds_the_buffer_of_its_database() {
    both(|s| {
        s.is("acct", "425");
        s.find("dba.acct").is("acct", "dba.acct");
        s.find("acct").is("acct", "dba.acct");
    });
}

#[test]
fn mb03_two_finds_of_one_name_give_two_buffers() {
    both(|s| {
        s.find("dba.acct").find("dbb.acct").is("acct", "many");
        // In connection order.
        let Binding::Many(tables) = s.bindings.lookup("acct", s.schema).binding else {
            panic!("two buffers");
        };
        assert!(s.schema.database_of(tables[0]) < s.schema.database_of(tables[1]));
    });
}

#[test]
fn mb04_mb19_mb37_each_opening_row_binds_at_the_main_level() {
    let rows = [
        (S::Create, O::Record),
        (S::DefineQuery, O::Record),
        (S::OpenQuery, O::Record),
        (S::Delete, O::Record),
        (S::Release, O::Record),
        (S::Validate, O::Record),
        (S::Insert, O::Record),
        (S::DefineDataSource, O::Record),
        (S::Find, O::Record),
        (S::BufferCopy, O::Target),
        (S::BufferCopy, O::Source),
        (S::BufferCompare, O::Target),
        (S::BufferCompare, O::Source),
        (S::RawTransfer, O::Target),
        (S::RawTransfer, O::Source),
        (S::Run, O::BufferArgument),
        (S::Expression, O::Available),
        (S::Expression, O::MarkedFunction),
        (S::Expression, O::RecordFunction),
        (S::Expression, O::BufferAttribute),
        (S::Expression, O::BufferGroupFunction),
    ];
    for (form, operand) in rows {
        both(|s| {
            s.stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "dba.acct", "{form:?} {operand:?}");
        });
    }
}

#[test]
fn mb04_mb32_mb42_a_trigger_procedure_opens_its_table() {
    use TriggerEvent as E;
    let events = [E::Write, E::Create, E::Delete, E::Find, E::Assign];
    for event in events.into_iter().chain([E::ReplicationCreate]) {
        both(|s| {
            let Named::Table(buffer) = s.named("dba.acct") else {
                panic!("known");
            };
            s.bindings.open_event_table(s.schema, event, buffer);
            assert_eq!(s.means("acct"), "dba.acct", "{event:?}");
        });
    }
}

#[test]
fn mb04_dictdb_and_an_abbreviation_open_the_buffer() {
    let schema = pair(true);
    Script::new(&schema)
        .find("dictdb.acct")
        .is("acct", "dba.acct")
        // An entry at the main level: the unqualified name is that buffer.
        .find("acct")
        .is("acct", "dba.acct");
    both(|s| {
        s.find("dba.acc")
            .is("acct", "dba.acct")
            .is("acc", "dba.acct");
    });
}

#[test]
fn mb05_mb36_a_none_row_binds_nothing() {
    let rows = [
        (S::Expression, O::CanFind),
        (S::DefineBuffer, O::Record),
        (S::Variable, O::Field),
        (S::DefineTempTable, O::Record),
        (S::DefineTempTable, O::Field),
        (S::DefineFrame, O::Field),
        (S::Form, O::Field),
        (S::Enable, O::Field),
        (S::Disable, O::Field),
        (S::Color, O::Field),
        (S::PromptFor, O::Field),
        (S::Underline, O::Field),
        (S::Choose, O::Field),
        (S::DefineParameter, O::Field),
        (S::DefineParameter, O::Record),
        (S::SqlDml, O::Record),
        (S::Select, O::Record),
        (S::On, O::Event(TriggerEvent::Write)),
        (S::On, O::Event(TriggerEvent::Assign)),
    ];
    for (form, operand) in rows {
        both(|s| {
            s.stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "425", "{form:?} {operand:?}");
        });
    }
}

#[test]
fn mb06_mb20_mb56_a_header_and_a_repeat_end_their_buffer() {
    both(|s| {
        s.do_for("dba.acct")
            .is("acct", "dba.acct")
            .end()
            .is("acct", "425");
        s.for_each(&["dba.acct"])
            .is("acct", "dba.acct")
            .end()
            .is("acct", "425");
    });
    both(|s| {
        s.repeat_preselect("dba.acct").end().is("acct", "425");
    });
    both(|s| {
        s.do_preselect("dba.acct").end().is("acct", "425");
    });
    both(|s| {
        s.repeat()
            .find("dba.acct")
            .is("acct", "dba.acct")
            .end()
            .is("acct", "425");
    });
    both(|s| {
        s.for_each(&["dba.acct"])
            .find("dbb.acct")
            .is("acct", "many")
            .end()
            .is("acct", "425");
    });
    both(|s| {
        s.plain().find("dba.acct").end().is("acct", "dba.acct");
    });
    both(|s| {
        s.repeat_preselect("dba.acct")
            .find("dbb.acct")
            .is("acct", "many");
    });
    both(|s| {
        s.repeat_for("dba.acct")
            .find("dbb.acct")
            .is("acct", "many")
            .end()
            .is("acct", "425");
    });
}

#[test]
fn mb07_mb21_mb31_mb46_a_unit_has_one_level() {
    use UnitKind as U;
    let units = [
        U::Procedure,
        U::Function,
        U::Method,
        U::UiTrigger,
        U::TableTrigger,
        U::SetAccessor,
        U::GetAccessor,
        U::Constructor,
        U::Destructor,
    ];
    for unit in units {
        both(|s| {
            s.unit(unit).find("dba.acct").find("acct");
            assert_eq!(s.means("acct"), "dba.acct", "{unit:?}");
            s.leave().unit(unit);
            s.for_each(&["dba.acct"]).end();
            assert_eq!(s.means("acct"), "dba.acct", "{unit:?}");
        });
    }
    both(|s| {
        s.unit(U::Procedure).repeat().find("dba.acct").end();
        s.is("acct", "dba.acct");
        s.do_preselect("dbb.acct").end().is("acct", "many");
    });
}

#[test]
fn mb08_mb22_mb24_a_unit_starts_empty() {
    both(|s| {
        s.find("dba.acct")
            .unit(UnitKind::Procedure)
            .is("acct", "425");
        s.leave().unit(UnitKind::UiTrigger).is("acct", "425");
    });
    both(|s| {
        s.unit(UnitKind::Method).find("dba.acct").leave();
        s.unit(UnitKind::GetAccessor).is("acct", "425");
    });
    // The class body is no main block: a member never reaches it.
    let schema = pair(true);
    let mut s = Script::new(&schema);
    s.bindings = Bindings::new();
    s.unit(UnitKind::ClassBody)
        .stmt(S::DefineBuffer, O::Record, "dba.acct")
        .is("acct", "425");
    s.unit(UnitKind::Method)
        .find("dba.acct")
        .leave()
        .is("acct", "425");
    // Every other row that names a table is a `taint` there.
    s.stmt(S::Create, O::Record, "dba.acct")
        .is("acct", "unknown");
}

#[test]
fn mb09_mb39_a_reach_that_ran_binds_in_the_main_block() {
    use UnitKind as U;
    for unit in [U::Procedure, U::Function, U::UiTrigger] {
        both(|s| {
            s.unit(unit).find("dba.acct").leave();
            assert_eq!(s.means("acct"), "dba.acct", "{unit:?}");
        });
    }
    both(|s| {
        s.unit(U::Function)
            .stmt(S::DefineQuery, O::Record, "dba.acct")
            .leave()
            .is("acct", "dba.acct");
    });
    let procedure_rows = [
        S::Create,
        S::DefineFrame,
        S::Form,
        S::Enable,
        S::PromptFor,
        S::Disable,
        S::Color,
        S::Underline,
        S::Choose,
    ];
    for form in procedure_rows {
        both(|s| {
            let operand = if form == S::Create {
                O::Record
            } else {
                O::Field
            };
            s.unit(U::Procedure).stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "dba.acct", "{form:?}");
            s.leave();
            assert_eq!(s.means("acct"), "dba.acct", "{form:?}");
        });
    }
}

#[test]
fn mb10_two_units_give_the_main_block_two_buffers() {
    both(|s| {
        s.unit(UnitKind::Procedure).find("dba.acct").leave();
        s.unit(UnitKind::Procedure).find("dbb.acct").leave();
        s.is("acct", "many");
    });
    both(|s| {
        s.unit(UnitKind::Function).find("dba.acct").leave();
        s.find("dbb.acct").is("acct", "many");
    });
}

// MB11 reads the binding (`LIKE acct`, `FOR acct`). MB12, MB14, MB17 and MB33
// are decided by a buffer or temp-table in scope, which `Bindings` does not
// see (step 2 of "Name resolution").
#[test]
fn mb11_a_later_like_reads_the_binding() {
    both(|s| {
        s.find("dba.acct").is("acct", "dba.acct");
    });
}

#[test]
fn mb13_mb30_a_catalog_name_is_dictdb_until_a_statement_binds_it() {
    let schema = pair(true);
    Script::new(&schema).is("_file", "dba._File");
    Script::new(&schema)
        .find("dbb._file")
        .is("_file", "dbb._File");
    let aliased = load(
        &[
            ("dba", Some(df(&dba_tables()))),
            ("dbb", Some(df(&dbb_tables()))),
        ],
        &[("dictdb", "dbb")],
    );
    Script::new(&aliased).is("_file", "dbb._File");
}

#[test]
fn mb15_an_abbreviation_of_one_bound_name() {
    both(|s| {
        s.find("dba.acct")
            .is("acc", "dba.acct")
            .find("acc")
            .is("acc", "dba.acct");
    });
    both(|s| {
        s.is("onl", "425").find("dba.onlya").is("onl", "dba.onlya");
    });
}

#[test]
fn mb16_mb25_an_exact_name_wins_over_a_binding_that_it_abbreviates() {
    both(|s| {
        s.find("dbb.itemx").is("item", "dba.item");
    });
    let mut tables = dbb_tables();
    tables.push(("acc", &["k"]));
    let with_acc = load(
        &[("dba", Some(df(&dba_tables()))), ("dbb", Some(df(&tables)))],
        &[],
    );
    Script::new(&with_acc)
        .find("dba.acct")
        .is("acc", "dbb.acc")
        .is("ac", "dba.acct");
}

#[test]
fn an_abbreviation_takes_a_bound_name_only_among_the_tables_that_the_schema_gives() {
    let schema = load(
        &[
            ("dba", Some(df(&[("acct", &["k"])]))),
            ("dbb", Some(df(&[("acct", &["k"]), ("accz", &["k"])]))),
        ],
        &[],
    );
    // The schema gives one table, whatever is bound.
    Script::new(&schema)
        .find("dbb.acct")
        .is("acc", "dba.acct")
        .find("dbb.accz")
        .is("acc", "dba.acct");
    let schema = load(
        &[
            ("dba", Some(df(&[("acct", &["k"]), ("accx", &["k"])]))),
            ("dbb", Some(df(&[("accz", &["k"])]))),
            ("dbc", Some(df(&[("accq", &["k"])]))),
        ],
        &[],
    );
    // Two tables of `dba` start with `acc`, so the bound one breaks no tie.
    Script::new(&schema)
        .find("dba.acct")
        .is("acc", "425")
        .find("dbb.accz")
        .is("acc", "dbb.accz");
    let schema = load(
        &[
            ("dba", Some(df(&[("acct", &["k"]), ("accx", &["k"])]))),
            ("dbb", Some(df(&[("acct", &["k"]), ("accz", &["k"])]))),
        ],
        &[],
    );
    // No database gives a table.
    Script::new(&schema).find("dba.acct").is("acc", "no table");
}

#[test]
fn an_exact_name_of_two_databases_beside_a_longer_binding_is_unknown() {
    let schema = load(
        &[
            ("dba", Some(df(&[("acct", &["k"])]))),
            ("dbb", Some(df(&[("acct", &["k"]), ("acctx", &["k"])]))),
        ],
        &[],
    );
    Script::new(&schema)
        .is("acct", "425")
        .find("dbb.acctx")
        .is("acct", "unknown");
}

#[test]
fn mb18_a_header_pushes_its_own_entry() {
    both(|s| {
        s.find("dba.acct")
            .for_each(&["dba.acct"])
            .end()
            .is("acct", "dba.acct");
    });
}

#[test]
fn mb23_mb42_a_trigger_binds_its_table_inside_its_block() {
    use TriggerEvent as E;
    for event in [E::Write, E::Create, E::Delete, E::Find, E::Assign] {
        both(|s| {
            s.on(event, "dba.acct");
            assert_eq!(s.means("acct"), "dba.acct", "{event:?}");
            s.leave();
            assert_eq!(s.means("acct"), "425", "{event:?}");
        });
        // A block that names its table is an `open` whose reach no step ran.
        both(|s| {
            s.on(event, "dba.acct").find("acct").is("acct", "dba.acct");
            s.leave().is("acct", "unknown");
        });
    }
    // No step ran the block of these events.
    for event in [E::ReplicationCreate, E::Other] {
        both(|s| {
            s.on(event, "dba.acct");
            assert_eq!(s.means("acct"), "unknown", "{event:?}");
        });
    }
    // `ON ASSIGN OF` ran in the main block and a procedure only.
    both(|s| {
        s.unit(UnitKind::Method).on(E::Assign, "dba.acct");
        s.is("acct", "unknown");
    });
}

#[test]
fn mb26_mb48_the_compiler_refuses_a_do_for_and_a_temp_table_in_a_routine() {
    use UnitKind as U;
    for unit in [U::Procedure, U::Function, U::Method] {
        assert_eq!(cell(S::DoFor, O::Record, unit), Cell::Error, "{unit:?}");
        assert_eq!(
            cell(S::DefineTempTable, O::Record, unit),
            Cell::Error,
            "{unit:?}"
        );
    }
    both(|s| {
        s.unit(U::Procedure).do_for("dba.acct").is("acct", "425");
    });
}

#[test]
fn mb27_mb35_mb59_a_trigger_reaches_the_main_block_only() {
    both(|s| {
        s.unit(UnitKind::Procedure).unit(UnitKind::UiTrigger);
        s.is("acct", "425").find("dba.acct").leave();
        s.is("acct", "425").leave().is("acct", "dba.acct");
    });
    // Inside any block of the main block the reach goes to the main level.
    for enter in [
        |s: &mut Script| {
            s.for_each(&["dba.onlya"]);
        },
        |s: &mut Script| {
            s.repeat();
        },
        |s: &mut Script| {
            s.plain();
        },
        |s: &mut Script| {
            s.do_preselect("dba.onlya");
        },
        |s: &mut Script| {
            s.do_for("dba.onlya");
        },
    ] {
        both(|s| {
            enter(s);
            s.unit(UnitKind::UiTrigger).find("dba.acct").leave();
            s.end().is("acct", "dba.acct");
        });
    }
    both(|s| {
        s.for_each(&["dba.acct"])
            .unit(UnitKind::UiTrigger)
            .is("acct", "425")
            .find("dba.acct");
        s.leave().end().is("acct", "dba.acct");
    });
    // 3508: the trigger names the buffer of a live `DO FOR`.
    both(|s| {
        s.do_for("dba.acct")
            .unit(UnitKind::UiTrigger)
            .find("dba.acct")
            .leave()
            .end()
            .is("acct", "425");
    });
}

#[test]
fn mb28_form_and_work_table_bind_nothing_and_run_binds() {
    both(|s| {
        s.stmt(S::Form, O::Field, "dba.acct").is("acct", "425");
    });
    both(|s| {
        s.stmt(S::DefineTempTable, O::Record, "dba.acct")
            .is("acct", "425");
    });
    both(|s| {
        s.stmt(S::Run, O::BufferArgument, "dba.acct")
            .is("acct", "dba.acct");
    });
    both(|s| {
        s.stmt(S::DefineWidget, O::Tail, "dba.acct")
            .is("acct", "unknown");
    });
    for unit in [UnitKind::Main, UnitKind::Procedure] {
        assert_eq!(cell(S::DefineDataset, O::Record, unit), Cell::Error);
    }
}

#[test]
fn mb29_mb47_a_later_operand_raises_the_buffer_of_an_ended_scope() {
    let raising = [
        (S::Display, O::Field),
        (S::Message, O::Field),
        (S::Put, O::Field),
        (S::Update, O::Field),
        (S::Set, O::Field),
        (S::Assign, O::Field),
        (S::Assignment, O::Field),
        (S::If, O::Field),
        (S::Export, O::Record),
        (S::Publish, O::Field),
        (S::Find, O::Where),
        (S::ForEach, O::Where),
    ];
    for (form, operand) in raising {
        both(|s| {
            s.for_each(&["dba.acct"]).end().is("acct", "425");
            s.stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "dba.acct", "{form:?} {operand:?}");
        });
    }
    both(|s| {
        s.repeat().find("dba.acct").end().is("acct", "425");
        s.stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "dba.acct");
    });
    both(|s| {
        s.for_each(&["dba.acct"])
            .end()
            .find("dba.acct")
            .is("acct", "dba.acct");
    });
    // `none` rows do not raise.
    both(|s| {
        s.for_each(&["dba.acct"]).end();
        s.stmt(S::DefineFrame, O::Field, "dba.acct")
            .is("acct", "425");
        s.stmt(S::Expression, O::CanFind, "dba.acct")
            .is("acct", "425");
    });
    // A strong scope is not raised, and an operand alone has no record.
    both(|s| {
        s.do_for("dba.acct").end();
        s.stmt(S::Display, O::Field, "dba.acct").is("acct", "425");
    });
    both(|s| {
        s.stmt(S::Display, O::Field, "dba.acct").is("acct", "425");
    });
    // A `record` cell that did not run takes the answer away.
    both(|s| {
        s.for_each(&["dba.acct"]).end();
        s.stmt(S::Hide, O::Field, "dba.acct").is("acct", "unknown");
    });
}

#[test]
fn mb32_a_trigger_procedure_main_block_scopes_as_a_main_block() {
    both(|s| {
        s.for_each(&["dba.acct"]).end().is("acct", "425");
    });
    both(|s| {
        s.repeat().find("dba.acct").end().is("acct", "425");
    });
    both(|s| {
        s.plain().find("dba.acct").end().is("acct", "dba.acct");
    });
    both(|s| {
        s.for_each(&["dba.acct"]).end();
        s.stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "dba.acct");
    });
}

#[test]
fn mb34_a_for_block_hides_the_buffer_of_the_main_block() {
    both(|s| {
        s.find("dba.acct")
            .for_each(&["dbb.acct"])
            .is("acct", "dbb.acct");
        s.find("acct").is("acct", "dbb.acct");
        s.end().is("acct", "dba.acct");
    });
    both(|s| {
        s.find("dba.acct").repeat().find("dbb.acct");
        s.is("acct", "dbb.acct").end().is("acct", "dba.acct");
    });
    both(|s| {
        s.for_each(&["dba.acct"]).for_each(&["dbb.acct"]);
        s.is("acct", "dbb.acct")
            .end()
            .is("acct", "dba.acct")
            .end()
            .is("acct", "425");
    });
    both(|s| {
        s.find("dba.acct")
            .plain()
            .find("dbb.acct")
            .is("acct", "many");
    });
    both(|s| {
        s.unit(UnitKind::Procedure).find("dba.acct");
        s.for_each(&["dbb.acct"]).is("acct", "many");
    });
}

#[test]
fn mb38_mb63_a_record_cell_with_no_record_binds_nothing() {
    let rows = [
        (S::Message, O::Field),
        (S::If, O::Field),
        (S::Put, O::Field),
        (S::Set, O::Field),
        (S::Update, O::Field),
        (S::Assign, O::Field),
        (S::Assignment, O::Field),
        (S::Accumulate, O::Field),
        (S::Hide, O::Field),
        (S::View, O::Field),
        (S::Run, O::FieldArgument),
        (S::Publish, O::Field),
        (S::Export, O::Record),
        (S::Display, O::Record),
        (S::Import, O::Record),
    ];
    for (form, operand) in rows {
        both(|s| {
            s.stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "425", "{form:?} {operand:?}");
        });
    }
}

#[test]
fn mb39_the_rows_of_a_routine() {
    use UnitKind as U;
    let rows = [
        (S::Create, O::Record),
        (S::Delete, O::Record),
        (S::Expression, O::Available),
        (S::BufferCopy, O::Target),
        (S::Release, O::Record),
        (S::Validate, O::Record),
        (S::RawTransfer, O::Target),
        (S::Find, O::Record),
        (S::Insert, O::Record),
        (S::OpenQuery, O::Record),
        (S::DefineQuery, O::Record),
        (S::Expression, O::BufferAttribute),
        (S::Expression, O::RecordFunction),
        (S::DefineFrame, O::Field),
        (S::Form, O::Field),
        (S::Enable, O::Field),
        (S::PromptFor, O::Field),
        (S::Disable, O::Field),
        (S::Underline, O::Field),
        (S::Color, O::Field),
    ];
    for unit in [U::Procedure, U::UiTrigger, U::Method] {
        for (form, operand) in rows {
            both(|s| {
                s.unit(unit).stmt(form, operand, "dba.acct");
                assert_eq!(s.means("acct"), "dba.acct", "{unit:?} {form:?} {operand:?}");
            });
        }
    }
    // These bind nothing, in the routine and in the main block after it.
    for (form, operand) in [
        (S::Expression, O::CanFind),
        (S::DefineBuffer, O::Record),
        (S::Variable, O::Field),
        (S::DefineParameter, O::Record),
    ] {
        both(|s| {
            s.unit(U::Procedure).stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "425", "{form:?} {operand:?}");
            s.leave();
            assert_eq!(s.means("acct"), "425", "{form:?} {operand:?}");
        });
    }
    both(|s| {
        s.unit(U::Procedure).stmt(S::Get, O::Field, "dba.acct");
        s.is("acct", "425");
    });
}

#[test]
fn mb40_mb41_an_operand_of_a_routine_opens() {
    use UnitKind as U;
    let rows = [
        (S::Message, O::Field),
        (S::If, O::Field),
        (S::Display, O::Field),
        (S::Assign, O::Field),
        (S::Assignment, O::Field),
        (S::Update, O::Field),
        (S::Set, O::Field),
        (S::Put, O::Field),
        (S::Display, O::Record),
        (S::Export, O::Record),
        (S::Hide, O::Field),
        (S::View, O::Field),
        (S::Accumulate, O::Field),
        (S::BufferCopy, O::Source),
        (S::DefineDataSource, O::Record),
    ];
    for unit in [U::Procedure, U::UiTrigger, U::Method] {
        for (form, operand) in rows {
            both(|s| {
                s.unit(unit).stmt(form, operand, "dba.acct");
                assert_eq!(s.means("acct"), "dba.acct", "{unit:?} {form:?} {operand:?}");
            });
        }
    }
    // A procedure ran these; a UI trigger and a method did not.
    let procedure_only = [
        (S::Import, O::Field),
        (S::Run, O::FieldArgument),
        (S::Find, O::Where),
        (S::ForEach, O::Where),
        (S::OpenQuery, O::Where),
        (S::BufferCompare, O::Target),
    ];
    for (form, operand) in procedure_only {
        both(|s| {
            s.unit(U::Procedure).stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "dba.acct", "{form:?} {operand:?}");
            s.leave().unit(U::Method);
            s.stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "unknown", "{form:?} {operand:?}");
        });
    }
    // The `BY` of `FOR EACH` is in its tail.
    both(|s| {
        s.unit(U::Procedure).stmt(S::ForEach, O::By, "dba.acct");
        s.is("acct", "unknown");
    });
    // A function ran `ENABLE` and `MESSAGE`; `DISPLAY` is a `taint` there.
    for form in [S::Enable, S::Message] {
        both(|s| {
            s.unit(U::Function).stmt(form, O::Field, "dba.acct");
            s.is("acct", "dba.acct");
        });
    }
    both(|s| {
        s.unit(U::Function)
            .stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "unknown");
    });
}

#[test]
fn mb43_mb60_a_plain_block_is_no_scoping_block() {
    both(|s| {
        s.plain()
            .plain()
            .find("dba.acct")
            .end()
            .end()
            .is("acct", "dba.acct");
    });
    // The `EDITING` body is no block: its table is a tail.
    both(|s| {
        s.stmt(S::Update, O::Tail, "dba.acct").is("acct", "unknown");
    });
    // A header holds each table that it lists.
    both(|s| {
        s.header(BlockKind::DoFor, S::DoFor, &["dba.onlya", "dba.acct"])
            .is("acct", "dba.acct")
            .end()
            .is("acct", "425");
    });
}

#[test]
fn mb44_an_exact_name_of_three_databases() {
    let dbc = df(&[
        ("onl", &["k"]),
        ("acct", &["k"]),
        ("acc", &["k"]),
        ("wz", &["k"]),
    ]);
    let three = |dbc_first: bool| {
        let mut databases = vec![
            ("dba", Some(df(&dba_tables()))),
            ("dbb", Some(df(&dbb_tables()))),
            ("dbc", Some(dbc.clone())),
        ];
        if dbc_first {
            databases.reverse();
        }
        load(&databases, &[])
    };
    for dbc_first in [false, true] {
        let schema = three(dbc_first);
        Script::new(&schema)
            .find("dba.acct")
            .find("dbb.acct")
            .is("acct", "many")
            .is("acc", "dbc.acc");
    }
    both(|s| {
        s.find("dba.acct").find("dbb.acct").is("acc", "many");
    });
    // In a function, the `taint` of a field never hides a unique table.
    both(|s| {
        s.unit(UnitKind::Function)
            .stmt(S::If, O::Field, "dba.onlya")
            .is("onlya", "dba.onlya");
        let bound = s.bindings.lookup("onlya", s.schema);
        assert_eq!(bound.binding, Binding::None);
        assert_eq!(bound.shadow, Binding::Unknown);
    });
}

#[test]
fn mb45_a_statement_whose_table_is_not_known_binds_the_written_name() {
    // `dbc` is connected and oxabl does not list it.
    both(|s| {
        s.find("dbc.acct")
            .is("acct", "unknown")
            .is("acc", "unknown");
        // `onlya` could be what `dbc.acct` bound? Not by this name.
        s.is("onlya", "dba.onlya");
    });
    both(|s| {
        s.find("dba.acct").find("dbb.acct").for_each(&["dbc.acct"]);
        s.is("acct", "unknown").end().is("acct", "many");
    });
    both(|s| {
        s.find("xx.acct").is("acct", "unknown");
    });
    // The unknown qualifier can bind a longer name of its database.
    both(|s| {
        s.find("xx.only")
            .is("onl", "unknown")
            .is("onlyb", "unknown")
            .is("only", "unknown")
            .is("acct", "425");
    });
    // The control.
    both(|s| {
        s.is("onl", "425");
    });
}

#[test]
fn mb49_a_free_reference_goes_past_do_for_and_do_preselect() {
    // s01 to s04.
    for preselect in [false, true] {
        both(|s| {
            if preselect {
                s.do_preselect("dba.onlya");
            } else {
                s.do_for("dba.onlya");
            }
            s.find("dba.acct").find("dbb.acct").is("acct", "many");
            s.end().is("acct", "many");
        });
        both(|s| {
            if preselect {
                s.do_preselect("dba.onlya");
            } else {
                s.do_for("dba.onlya");
            }
            s.find("dbb.acct").end().is("acct", "dbb.acct");
        });
    }
    // s05 to s08.
    for preselect in [false, true] {
        both(|s| {
            s.find("dba.acct");
            if preselect {
                s.repeat_preselect("dba.onlya");
            } else {
                s.repeat_for("dba.onlya");
            }
            s.find("dbb.acct").is("acct", "dbb.acct");
            s.end().is("acct", "dba.acct");
        });
    }
    // s09, s10.
    both(|s| {
        s.do_for("dba.acct").find("dba.acct").find("dbb.acct");
        s.is("acct", "dba.acct").end().is("acct", "dbb.acct");
    });
    // s11, s12.
    both(|s| {
        s.do_preselect("dba.acct").find("dbb.acct");
        s.is("acct", "dba.acct");
    });
    // s13, s14, s16.
    both(|s| {
        s.do_for("dba.onlya").end().is("acct", "425");
    });
    both(|s| {
        s.for_each(&["dba.onlya"])
            .find("dbb.acct")
            .end()
            .is("acct", "425");
    });
    both(|s| {
        s.do_for("dba.onlya")
            .plain()
            .find("dbb.acct")
            .end()
            .end()
            .is("acct", "dbb.acct");
    });
    // c1 to c3p.
    both(|s| {
        s.find("dba.acct")
            .for_each(&["dba.invoice"])
            .do_for("dba.onlya");
        s.find("dbb.acct").is("acct", "dbb.acct");
        s.end().is("acct", "dbb.acct").end().is("acct", "dba.acct");
    });
}

#[test]
fn mb50_a_raise_goes_to_the_outer_for_or_repeat() {
    // s20 to s25: an outer scoping block holds both, else the main block.
    both(|s| {
        s.for_each(&["dba.onlya"]).for_each(&["dba.acct"]).end();
        s.stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "dba.acct");
        s.end().is("acct", "425");
    });
    both(|s| {
        s.repeat().for_each(&["dba.acct"]).end();
        s.stmt(S::Display, O::Field, "dba.acct").end();
        s.is("acct", "425");
    });
    both(|s| {
        s.do_preselect("dba.onlya").for_each(&["dba.acct"]).end();
        s.stmt(S::Display, O::Field, "dba.acct").end();
        s.is("acct", "dba.acct");
    });
    // s26.
    both(|s| {
        s.plain().for_each(&["dba.acct"]).end();
        s.stmt(S::Display, O::Field, "dba.acct").end();
        s.find("dbb.acct").is("acct", "many");
    });
    // c4 to c8: a raise in a block after a main-level `FOR`.
    both(|s| {
        s.for_each(&["dba.acct"]).end().repeat();
        s.stmt(S::Display, O::Field, "dba.acct").end();
        s.is("acct", "dba.acct");
    });
}

#[test]
fn mb51_the_on_statement_binds_nothing_after_it() {
    use TriggerEvent as E;
    for unit in [UnitKind::Procedure, UnitKind::UiTrigger, UnitKind::Method] {
        for event in [E::Write, E::Create, E::Delete, E::Find, E::Assign] {
            both(|s| {
                s.unit(unit)
                    .stmt(S::On, O::Event(event), "dba.acct")
                    .is("acct", "425");
            });
        }
    }
}

#[test]
fn mb52_find_of_opens_its_record() {
    both(|s| {
        s.unit(UnitKind::Method)
            .stmt(S::Find, O::Record, "dba.q")
            .is("q", "dba.q");
        // The `OF` operand is a `taint`, which the exact name of one table
        // does not see.
        s.with(S::Find, O::Of, "dba.p").is("p", "dba.p");
    });
}

#[test]
fn mb53_a_reference_inside_a_header_block_uses_the_header_scope() {
    type Enter = fn(&mut Script);
    let headers: [Enter; 3] = [
        |s| {
            s.do_for("dba.acct");
        },
        |s| {
            s.do_preselect("dba.acct");
        },
        |s| {
            s.repeat_for("dba.acct");
        },
    ];
    for enter in headers {
        for name in ["dba.acct", "acct", "dba.acc"] {
            both(|s| {
                enter(s);
                s.find(name).plain().find(name).end();
                s.is("acct", "dba.acct").end().is("acct", "425");
                s.find("dbb.acct").is("acct", "dbb.acct");
            });
        }
        // A `DISPLAY` after a `FOR EACH` raises nothing: step 3 comes first.
        both(|s| {
            enter(s);
            s.for_each(&["dba.acct"]).end();
            s.stmt(S::Display, O::Field, "dba.acct")
                .end()
                .is("acct", "425");
        });
    }
}

#[test]
fn mb54_an_alias_makes_another_buffer() {
    both(|s| {
        s.do_for("dba.acct").find("app.acct").end();
        s.is("acct", "dba.acct").find("acct").is("acct", "dba.acct");
    });
    both(|s| {
        s.do_preselect("dba.acct").find("app.acct").end();
        s.is("acct", "dba.acct");
    });
    both(|s| {
        s.do_for("app.acct").find("dba.acct").end();
        s.is("acct", "dba.acct");
    });
}

#[test]
fn mb55_a_reference_uses_the_outer_scope_of_its_buffer() {
    both(|s| {
        s.find("dba.acct").for_each(&["dba.onlya"]);
        s.find("dbb.acct").find("dba.acct").is("acct", "dbb.acct");
        s.stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "dbb.acct");
        s.end().is("acct", "dba.acct");
    });
    both(|s| {
        s.do_for("dba.acct").for_each(&["dba.onlya"]);
        s.find("dbb.acct").find("dba.acct").is("acct", "dbb.acct");
    });
}

#[test]
fn mb57_an_open_after_a_weak_scope_raises_it() {
    for form in [S::Find, S::Create, S::Delete] {
        both(|s| {
            s.for_each(&["dba.acct"]).end().repeat();
            s.stmt(form, O::Record, "dba.acct").end();
            assert_eq!(s.means("acct"), "dba.acct", "{form:?}");
        });
    }
    both(|s| {
        s.for_each(&["dba.acct"]).end().for_each(&["dba.onlya"]);
        s.stmt(S::Expression, O::Available, "dba.acct").end();
        s.is("acct", "dba.acct");
    });
    both(|s| {
        s.for_each(&["dba.acct"]).end().repeat();
        s.find("dba.acct").find("dbb.acct").is("acct", "dbb.acct");
        s.end().is("acct", "dba.acct");
    });
    // A header does not raise.
    both(|s| {
        s.for_each(&["dba.acct"]).end().repeat();
        s.for_each(&["dba.acct"]).end().end().is("acct", "425");
    });
    // A weak scope inside an outer `FOR`: the target is that block.
    both(|s| {
        s.for_each(&["dba.onlya"]).repeat().find("dba.acct").end();
        s.find("dba.acct").is("acct", "dba.acct").end();
        s.is("acct", "425");
    });
}

#[test]
fn mb58_after_a_strong_scope() {
    // A weak header raises.
    for weak in [
        |s: &mut Script| {
            s.do_preselect("dba.acct");
        },
        |s: &mut Script| {
            s.repeat_preselect("dba.acct");
        },
        |s: &mut Script| {
            s.for_each(&["dba.acct"]);
        },
    ] {
        both(|s| {
            weak(s);
            s.end().stmt(S::Display, O::Field, "dba.acct");
            s.is("acct", "dba.acct");
        });
    }
    // `REPEAT FOR` is strong: 232.
    both(|s| {
        s.repeat_for("dba.acct").end();
        s.stmt(S::Display, O::Field, "dba.acct").is("acct", "425");
    });
    // A `REPEAT` `FIND` opens at the `REPEAT` and ends with it.
    both(|s| {
        s.do_for("dba.acct").end().repeat().find("dba.acct");
        s.is("acct", "dba.acct").end().is("acct", "425");
    });
    // 244 at the main level and in a plain `DO`.
    both(|s| {
        s.do_for("dba.acct")
            .end()
            .find("dba.acct")
            .is("acct", "425");
        s.plain().find("dba.acct").end().is("acct", "425");
    });
    // 232 after a strong and a weak mark.
    both(|s| {
        s.do_for("dba.acct").end().for_each(&["dba.acct"]).end();
        s.stmt(S::Display, O::Field, "dba.acct").is("acct", "425");
    });
    // 244: the innermost scoping block holds the block that ended.
    both(|s| {
        s.for_each(&["dba.onlya"]).do_for("dba.acct").end();
        s.find("dba.acct").is("acct", "425");
    });
    // A row that did not run after a strong mark takes the answer away.
    both(|s| {
        s.do_for("dba.acct").end();
        s.stmt(S::Create, O::Record, "dba.acct")
            .is("acct", "unknown");
    });
}

#[test]
fn mb61_a_row_goes_to_its_innermost_scoping_block() {
    let rows = [
        (S::Create, O::Record),
        (S::Delete, O::Record),
        (S::Release, O::Record),
        (S::Validate, O::Record),
        (S::BufferCopy, O::Source),
        (S::BufferCopy, O::Target),
        (S::BufferCompare, O::Target),
        (S::RawTransfer, O::Target),
        (S::Run, O::BufferArgument),
        (S::DefineDataSource, O::Record),
        (S::DefineQuery, O::Record),
        (S::Insert, O::Record),
        (S::Expression, O::BufferAttribute),
        (S::Expression, O::Available),
        (S::Expression, O::MarkedFunction),
    ];
    for (form, operand) in rows {
        both(|s| {
            s.stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "dba.acct", "{form:?} {operand:?}");
        });
        both(|s| {
            s.plain().stmt(form, operand, "dba.acct").end();
            assert_eq!(s.means("acct"), "dba.acct", "{form:?} {operand:?}");
        });
        both(|s| {
            s.for_each(&["dba.onlya"]).stmt(form, operand, "dba.acct");
            s.end();
            assert_eq!(s.means("acct"), "425", "{form:?} {operand:?}");
        });
        both(|s| {
            s.repeat().stmt(form, operand, "dba.acct").end();
            assert_eq!(s.means("acct"), "425", "{form:?} {operand:?}");
        });
    }
    // A row that MB61 did not run is a `taint` inside a `REPEAT`.
    for (form, operand) in [
        (S::OpenQuery, O::Record),
        (S::Expression, O::RecordFunction),
        (S::Expression, O::BufferGroupFunction),
    ] {
        both(|s| {
            s.repeat().stmt(form, operand, "dba.acct").end();
            assert_eq!(s.means("acct"), "unknown", "{form:?} {operand:?}");
        });
    }
}

#[test]
fn mb62_mb63_the_find_in_a_second_repeat_ends_with_it() {
    for (form, operand) in [(S::DefineParameter, O::Record), (S::Import, O::Record)] {
        both(|s| {
            s.repeat().stmt(form, operand, "dba.acct").end();
            s.repeat().find("dba.acct").end().is("acct", "425");
        });
    }
}

#[test]
fn mb64_an_entry_at_the_main_level_is_the_buffer_of_the_name() {
    let schema = pair(true);
    for alias in ["dictdb.acct", "app.acct"] {
        // An abbreviation of the name reads the buffer of the alias too.
        for read in [None, Some("acct"), Some("acc")] {
            let mut s = Script::new(&schema);
            s.find(alias);
            if let Some(name) = read {
                s.find(name);
            }
            s.repeat().find("dbb.acct").find("dba.acct");
            s.is("acct", "many").end().is("acct", "dba.acct");
        }
    }
    // The control.
    Script::new(&schema)
        .find("dba.acct")
        .repeat()
        .find("dbb.acct")
        .find("dba.acct")
        .is("acct", "dbb.acct");
}

#[test]
fn mb65_a_for_header_through_an_alias_is_the_buffer_of_the_name() {
    let schema = pair(true);
    for alias in ["dictdb.acct", "app.acct"] {
        for inside in ["acct", alias] {
            let mut s = Script::new(&schema);
            s.for_each(&[alias]).find(inside).end();
            s.is("acct", "425");
        }
        // `dba.acct` is another buffer, which the `FOR` holds.
        Script::new(&schema)
            .for_each(&[alias])
            .find("dba.acct")
            .is("acct", "dba.acct")
            .end()
            .is("acct", "425");
    }
}

// ----- "The statement kinds": each row and each cell -----

/// The cells of one row of the design's table: the statement forms, their
/// operand positions, and the cell in the main block, a procedure, a UI trigger
/// and a method.
type TableRow = (&'static [S], &'static [O], [Cell; 4]);

fn statement_kinds() -> Vec<TableRow> {
    use Cell::{Error as E, None as N, Open as P, Query as Q, Record as R, Taint as T};
    const RECORD: &[O] = &[O::Record];
    const FIELD: &[O] = &[O::Field];
    const BOTH: &[O] = &[O::Record, O::Field];
    let opening: &[S] = &[
        S::Find,
        S::ForEach,
        S::DoPreselect,
        S::RepeatPreselect,
        S::Create,
        S::Delete,
        S::Release,
        S::Validate,
        S::DefineDataSource,
        S::DefineQuery,
        S::OpenQuery,
        S::Insert,
    ];
    let frames: &[S] = &[
        S::DefineFrame,
        S::Form,
        S::Enable,
        S::Disable,
        S::Color,
        S::PromptFor,
        S::Underline,
    ];
    let values: &[S] = &[
        S::Display,
        S::Message,
        S::Put,
        S::Update,
        S::Set,
        S::Assign,
        S::Assignment,
        S::If,
        S::Export,
    ];
    vec![
        (opening, RECORD, [P, P, P, P]),
        (&[S::Find, S::ForEach], &[O::Of], [T, T, T, T]),
        (&[S::DoFor], RECORD, [P, E, E, E]),
        // One row covers the whole text of these forms.
        (&[S::SqlDml], &[O::Available, O::CanFind], [N, T, T, T]),
        (
            &[S::Unmodelled, S::DefineWidget],
            &[O::Available, O::CanFind],
            [T, T, T, T],
        ),
        (&[S::RepeatFor], RECORD, [P, E, T, T]),
        (&[S::BufferCopy], &[O::Source, O::Target], [P, P, P, P]),
        (&[S::BufferCompare], &[O::Source], [P, P, P, P]),
        (&[S::BufferCompare], &[O::Target], [P, P, T, T]),
        (&[S::RawTransfer], &[O::Source, O::Target], [P, P, P, P]),
        (&[S::Run], &[O::BufferArgument], [P, P, P, T]),
        (&[S::Run], &[O::FieldArgument], [R, P, T, T]),
        (&[S::DefineBuffer], RECORD, [N, N, T, N]),
        (&[S::DefineParameter], BOTH, [N, N, T, T]),
        (&[S::Variable], FIELD, [N, N, N, N]),
        (&[S::DefineTempTable], BOTH, [N, E, E, E]),
        (&[S::DefineDataset], BOTH, [E, E, E, E]),
        (frames, FIELD, [N, P, P, P]),
        (&[S::Choose], FIELD, [N, P, P, E]),
        (values, BOTH, [R, P, P, P]),
        (&[S::Hide, S::View, S::Accumulate], FIELD, [R, P, P, P]),
        (&[S::Import], BOTH, [R, P, T, T]),
        (&[S::Publish], BOTH, [R, T, T, T]),
        (&[S::Find, S::ForEach], &[O::Where], [R, P, T, T]),
        (&[S::Find], &[O::By], [T, P, T, T]),
        (&[S::OpenQuery], &[O::Where, O::By], [T, P, T, T]),
        (&[S::Get, S::Close, S::Reposition], BOTH, [Q, Q, Q, Q]),
        (&[S::Close, S::Reposition], &[O::ForeignQuery], [T, T, T, T]),
        (&[S::DefineWidget], &[O::Tail], [T, T, T, T]),
        (&[S::Select], BOTH, [N, N, N, E]),
        (&[S::SqlDml], BOTH, [N, T, T, T]),
        (&[S::Unmodelled, S::Expression], BOTH, [T, T, T, T]),
        (&[S::Expression], &[O::Tail, O::Phrase], [T, T, T, T]),
        (
            &[S::Expression],
            &[
                O::BufferAttribute,
                O::Available,
                O::MarkedFunction,
                O::RecordFunction,
            ],
            [P, P, P, P],
        ),
        (&[S::Expression], &[O::BufferGroupFunction], [P, T, T, T]),
        (&[S::Expression], &[O::CanFind], [N, N, N, N]),
    ]
}

/// The cell of a function, a constructor, an accessor, a destructor or a
/// table-event trigger, from the procedure's cell: a run covers few rows there.
fn in_a_routine(form: S, operand: O, unit: UnitKind, procedure: Cell) -> Cell {
    use UnitKind::{Constructor, Function, GetAccessor, TableTrigger};
    let ran = match form {
        S::Find | S::ForEach | S::DoPreselect | S::RepeatPreselect | S::Create => {
            operand == O::Record
        }
        S::DefineQuery => unit == Function,
        S::Enable => [Function, Constructor, GetAccessor, TableTrigger].contains(&unit),
        S::Message => [Function, Constructor, GetAccessor].contains(&unit),
        S::Display => operand == O::Field && unit == UnitKind::Destructor,
        _ => false,
    };
    match form {
        S::DoFor | S::DefineTempTable | S::DefineDataset => Cell::Error,
        _ if ran => procedure,
        _ => Cell::Taint,
    }
}

/// Run one statement in a unit of kind `unit` and check what `acct` means.
fn check_cell(schema: &Schema, form: S, operand: O, unit: UnitKind, expected: Cell) {
    let at = format!("{form:?} {operand:?} {unit:?}");
    assert_eq!(cell(form, operand, unit), expected, "{at}");
    let mut script = Script::new(schema);
    if unit != UnitKind::Main {
        script.unit(unit);
    }
    script.stmt(form, operand, "dba.acct");
    let meaning = match expected {
        Cell::Open => "dba.acct",
        Cell::Taint => "unknown",
        Cell::None | Cell::Record | Cell::Query | Cell::Error => "425",
    };
    assert_eq!(script.means("acct"), meaning, "{at}");
}

/// The positions where a field may stand, so that a name which two tables
/// answer is the field of a record in scope.
#[test]
fn the_positions_that_take_a_field() {
    for operand in [O::Field, O::FieldArgument, O::Where, O::By] {
        assert!(operand.takes_field(), "{operand:?}");
    }
    for operand in [
        O::Record,
        O::Source,
        O::Target,
        O::BufferArgument,
        O::Of,
        O::Tail,
        O::Phrase,
        O::Available,
        O::CanFind,
    ] {
        assert!(!operand.takes_field(), "{operand:?}");
    }
}

/// The built-ins whose one argument names a record, and the shortest spelling
/// of each.
#[test]
fn the_record_functions_and_their_abbreviations() {
    for (name, operand) in [
        ("AVAIL", O::Available),
        ("available", O::Available),
        ("new", O::MarkedFunction),
        ("Locked", O::MarkedFunction),
        ("recid", O::MarkedFunction),
        ("rowid", O::RecordFunction),
        ("current-changed", O::RecordFunction),
        ("buffer-group-name", O::BufferGroupFunction),
    ] {
        assert_eq!(record_function_operand(name), Some(operand), "{name}");
    }
    // Too short, too long, another word of a length that fits, and none.
    for name in ["avai", "availables", "newer", "substr", "today", ""] {
        assert_eq!(record_function_operand(name), None, "{name}");
    }
}

#[test]
fn each_cell_of_the_statement_kinds() {
    use UnitKind as U;
    let schema = pair(true);
    let decided = [U::Main, U::Procedure, U::UiTrigger, U::Method];
    let routines = [
        U::Function,
        U::Constructor,
        U::GetAccessor,
        U::SetAccessor,
        U::Destructor,
        U::TableTrigger,
    ];
    for (forms, operands, cells) in statement_kinds() {
        for &form in forms {
            for &operand in operands {
                for (unit, expected) in decided.into_iter().zip(cells) {
                    check_cell(&schema, form, operand, unit, expected);
                }
                check_cell(&schema, form, operand, U::WidgetTrigger, cells[2]);
                for unit in routines {
                    let expected = in_a_routine(form, operand, unit, cells[1]);
                    check_cell(&schema, form, operand, unit, expected);
                }
                check_cell(&schema, form, operand, U::FieldTrigger, Cell::Taint);
            }
        }
    }
}

#[test]
fn a_database_event_row_takes_nothing_away_after_the_statement() {
    use TriggerEvent as E;
    let schema = pair(true);
    for event in [E::Write, E::Create, E::Delete, E::Find, E::Assign] {
        for unit in [UnitKind::Main, UnitKind::Procedure] {
            check_cell(&schema, S::On, O::Event(event), unit, Cell::None);
        }
    }
    for event in [E::ReplicationCreate, E::Other] {
        check_cell(&schema, S::On, O::Event(event), UnitKind::Main, Cell::None);
        check_cell(
            &schema,
            S::On,
            O::Event(event),
            UnitKind::Procedure,
            Cell::Taint,
        );
    }
}

// ----- MP05: each case that no run decided is a `taint` -----

#[test]
fn mp05_an_undecided_cell_takes_the_answer_away() {
    let rows = [
        (S::Find, O::Of),
        (S::ForEach, O::Of),
        (S::Unmodelled, O::Record),
        (S::DefineWidget, O::Tail),
        (S::Expression, O::Field),
        (S::CreateHandle, O::Record),
        (S::Display, O::Tail),
        (S::ForEach, O::Phrase),
        (S::Close, O::ForeignQuery),
    ];
    for (form, operand) in rows {
        both(|s| {
            s.stmt(form, operand, "dba.acct");
            assert_eq!(s.means("acct"), "unknown", "{form:?} {operand:?}");
            // It never creates a binding, and ends with no `open`.
            assert_eq!(s.means("acc"), "unknown", "{form:?} {operand:?}");
        });
    }
    // A statement kind that names a query only takes nothing away.
    both(|s| {
        s.stmt(S::Get, O::Field, "dba.acct").is("acct", "425");
    });
    // A trigger in a field event.
    both(|s| {
        s.unit(UnitKind::FieldTrigger)
            .find("dba.acct")
            .is("acct", "unknown");
    });
}

#[test]
fn mp05_an_undecided_block_and_a_preprocessor_branch_are_taints() {
    both(|s| {
        s.header(BlockKind::Undecided, S::Expression, &[]);
        s.find("dba.acct").is("acct", "unknown").end();
        s.is("acct", "unknown");
    });
    // A plain block inside it is no way out.
    both(|s| {
        s.header(BlockKind::Undecided, S::Expression, &[]);
        s.plain().find("dba.acct").end().is("acct", "unknown");
    });
    both(|s| {
        s.bindings.enter_preproc_if();
        s.find("dba.acct");
        s.bindings.leave_preproc_if();
        s.bindings.enter_preproc_if();
        s.find("dbb.acct");
        s.bindings.leave_preproc_if();
        s.is("acct", "unknown");
    });
}

// ----- "A taint only takes answers away" -----

fn taint(s: &mut Script, name: &str) {
    s.stmt(S::Unmodelled, O::Record, name);
}

/// Where a taint goes: each scoping level up to the main block.
#[test]
fn a_taint_goes_to_each_scoping_level() {
    let schema = load(
        &[
            ("dba", Some(df(&[("acct", &["k"])]))),
            ("dbb", Some(df(&[("other", &["k"])]))),
        ],
        &[],
    );
    let mut s = Script::new(&schema);
    s.repeat();
    taint(&mut s, "dba.acct");
    s.end().repeat().find("dba.acct").end();
    let bound = s.bindings.lookup("acct", &schema);
    assert_eq!(bound.binding, Binding::None, "one table of the name");
    assert_eq!(bound.shadow, Binding::Unknown);
}

#[test]
fn step_three_reads_no_taint_and_a_later_open_ends_one_of_one_level() {
    // One level: the `open` ends it.
    both(|s| {
        taint(s, "dba.acct");
        s.is("acct", "unknown").find("dba.acct");
        s.is("acct", "dba.acct");
    });
    both(|s| {
        s.unit(UnitKind::Procedure);
        taint(s, "dba.acct");
        s.find("dba.acct").is("acct", "dba.acct");
    });
    // The `open` is at another level: it is a `taint` too.
    both(|s| {
        taint(s, "dba.acct");
        s.repeat().find("dba.acct").end().is("acct", "unknown");
    });
    // Two levels: no `open` ends it.
    both(|s| {
        s.repeat();
        taint(s, "dba.acct");
        s.find("dba.acct").is("acct", "unknown");
        s.end().is("acct", "unknown");
    });
    // A `record` cell beside a live taint is a `taint` too.
    both(|s| {
        taint(s, "dba.acct");
        s.repeat().stmt(S::Display, O::Field, "dba.acct").end();
        s.is("acct", "unknown");
        s.find("dba.acct").is("acct", "unknown");
    });
    // A later `taint` of one level does not make one of two levels endable.
    both(|s| {
        s.repeat();
        taint(s, "dba.acct");
        s.end();
        taint(s, "dba.acct");
        s.find("dba.acct").is("acct", "unknown");
    });
    // An `open` ends the taint of its own table only.
    both(|s| {
        taint(s, "dba.acct");
        taint(s, "dbb.acct");
        s.find("dba.acct").is("acct", "unknown");
    });
    // A `taint_written` never ends.
    both(|s| {
        s.find("dbc.acct").find("dba.acct").is("acct", "unknown");
    });
}

#[test]
fn a_reference_that_meets_an_unknown_mark_is_a_taint() {
    both(|s| {
        s.for_each(&["xx.acct"]).end().is("acct", "425");
        s.stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "unknown");
    });
    both(|s| {
        s.for_each(&["xx.acct"]).end();
        s.find("dba.acct").is("acct", "unknown");
    });
}

/// Steps 1 and 2: a header opens whatever is marked, and a reach of a buffer
/// with a strong mark is a `taint`.
#[test]
fn a_header_reads_no_taint_and_a_reach_after_a_strong_mark_is_one() {
    both(|s| {
        taint(s, "dba.acct");
        s.for_each(&["dba.acct"]).is("acct", "dba.acct");
        s.end().is("acct", "unknown");
    });
    both(|s| {
        s.do_for("dba.acct").end();
        s.unit(UnitKind::Procedure).find("dba.acct").leave();
        s.is("acct", "unknown");
    });
    // A reach that no step ran.
    both(|s| {
        s.unit(UnitKind::Procedure)
            .stmt(S::Release, O::Record, "dba.acct")
            .is("acct", "dba.acct");
        s.leave().is("acct", "unknown");
    });
    // A trigger beside a live `REPEAT FOR` was not run.
    both(|s| {
        s.repeat_for("dba.acct");
        s.unit(UnitKind::UiTrigger).find("dba.acct").leave();
        s.end().is("acct", "unknown");
    });
}

/// Steps 4 to 6 where no step ran: two raise targets, and another `via`.
#[test]
fn steps_that_no_run_decided_are_taints() {
    both(|s| {
        s.for_each(&["dba.onlya"])
            .for_each(&["dba.acct"])
            .end()
            .end();
        s.for_each(&["dba.acct"]).end();
        s.stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "dba.acct");
    });
    // The mark inside the `REPEAT` raises to it, the main-level one to the
    // main block.
    both(|s| {
        s.repeat().for_each(&["dba.acct"]).end();
        s.end().for_each(&["dba.acct"]).end();
        s.repeat().stmt(S::Display, O::Field, "dba.acct").end();
        s.is("acct", "dba.acct");
    });
    both(|s| {
        s.for_each(&["dba.acct"]).end();
        s.find("app.acct").is("acct", "unknown");
    });
    // An undecided reference through an alias keeps the answer.
    both(|s| {
        s.do_for("app.acct");
        s.find("acct").is("acct", "dba.acct").end();
        s.is("acct", "unknown");
    });
}

#[test]
fn a_taint_beside_one_real_entry_of_its_table_keeps_the_answer() {
    both(|s| {
        s.for_each(&["dba.acct"]);
        taint(s, "dba.acct");
        s.is("acct", "dba.acct").end().is("acct", "unknown");
    });
    // Another table: unknown.
    both(|s| {
        s.for_each(&["dba.acct"]);
        taint(s, "dbb.acct");
        s.is("acct", "unknown");
    });
}

/// MN12: two tables of one name in one statement.
#[test]
fn two_tables_of_one_name_in_one_statement_are_unknown_while_live() {
    both(|s| {
        s.for_each(&["dba.acct", "dbb.acct"])
            .is("acct", "unknown")
            .end()
            .is("acct", "425");
    });
}

#[test]
fn a_narrow_written_name_covers_only_what_it_starts_with() {
    let schema = load(
        &[
            (
                "dba",
                Some(df(&[("order", &["k"]), ("order-line", &["k"])])),
            ),
            ("dbb", Some(df(&[("other", &["k"])]))),
        ],
        &[],
    );
    let written = |reason| {
        let mut s = Script::new(&schema);
        s.bindings.taint_written(
            &schema,
            Written {
                table: "order",
                qualified: false,
                reason,
            },
            TaintAt::Statement,
        );
        assert_eq!(s.means("ord"), "unknown");
        assert_eq!(s.means("order-line"), "dba.order-line");
        s.bindings.lookup("order", &schema)
    };
    let bound = written(NotKnownReason::Binding);
    assert_eq!(
        (bound.binding, bound.shadow),
        (Binding::None, Binding::Unknown)
    );
    // An unknown candidate: the exact name of one table is not safe.
    let unknown = written(NotKnownReason::NoFile);
    assert_eq!(unknown.binding, Binding::Unknown);
}

#[test]
fn an_opaque_main_block_answers_an_exact_name_of_one_table_only() {
    let schema = pair(true);
    let mut s = Script::new(&schema);
    s.bindings = Bindings::new();
    s.bindings.enter_unit(UnitKind::Main, true);
    s.is("acct", "unknown")
        .is("onl", "unknown")
        .is("onlya", "dba.onlya")
        .is("_file", "dba._File")
        .is("nothing", "no table");
    s.unit(UnitKind::Procedure).is("acct", "425");
}

#[test]
fn past_the_bound_every_lookup_is_unknown() {
    let names: Vec<String> = (0..=BINDINGS_MAX).map(|at| format!("t{at}")).collect();
    let text = names
        .iter()
        .map(|name| format!("ADD TABLE \"{name}\"\n\n"))
        .collect::<String>();
    let schema = load(
        &[("dba", Some(text)), ("dbb", Some(df(&[("onlyb", &["y"])])))],
        &[],
    );
    let mut s = Script::new(&schema);
    for name in &names[..BINDINGS_MAX] {
        s.find(name);
    }
    s.is("onlyb", "dbb.onlyb");
    s.find(&names[BINDINGS_MAX]).is("onlyb", "unknown");
    // The nesting of blocks has the same bound.
    let mut s = Script::new(&schema);
    for _ in 0..BINDINGS_MAX {
        s.plain();
    }
    s.is("onlyb", "dbb.onlyb");
    s.plain().is("onlyb", "unknown");
    // And so is a schema that a statement names too many tables of.
    let mut s = Script::new(&schema);
    s.bindings.give_up();
    s.is("onlyb", "unknown").plain().is("onlyb", "unknown");
}

#[test]
fn a_block_that_ends_leaves_nothing_behind() {
    let schema = pair(true);
    let mut s = Script::new(&schema);
    for _ in 0..BINDINGS_MAX * 2 {
        s.for_each(&["dba.acct"]).end();
    }
    s.is("acct", "425");
}

/// The mark of the scope that a reference made replaces the weak marks of its
/// buffer, so they do not fill the bound.
#[test]
fn the_mark_of_a_free_scope_replaces_the_weak_marks_of_its_buffer() {
    let names: Vec<String> = (0..=BINDINGS_MAX / 2).map(|at| format!("t{at}")).collect();
    let text = names
        .iter()
        .map(|name| format!("ADD TABLE \"{name}\"\n\n"))
        .collect::<String>();
    let schema = load(
        &[("dba", Some(text)), ("dbb", Some(df(&[("onlyb", &["y"])])))],
        &[],
    );
    let mut s = Script::new(&schema);
    for name in &names {
        s.repeat().for_each(&[name]).end().find(name).end();
    }
    s.is("onlyb", "dbb.onlyb");
}

/// And it replaces no other mark: not a strong one, not the weak one of another
/// table or of another alias.
#[test]
fn the_mark_of_a_free_scope_keeps_every_other_mark() {
    both(|s| {
        s.do_for("dba.acct").end().repeat().find("dba.acct").end();
        s.find("dba.acct").is("acct", "unknown");
    });
    both(|s| {
        s.for_each(&["dbb.acct"]).end();
        s.repeat().find("dba.acct").end();
        s.repeat().find("dbb.acct").end();
        s.is("acct", "dbb.acct");
    });
    both(|s| {
        s.repeat().find("dba.acct");
        s.for_each(&["app.acct"]).end().end();
        s.repeat().find("app.acct").end();
        s.is("acct", "dba.acct");
    });
}

/// The routines that reach a buffer of the main block add nothing to it, so any
/// number of them stays under the bound.
#[test]
fn a_reach_to_a_bound_buffer_adds_no_entry() {
    both(|s| {
        s.find("dba.acct");
        for _ in 0..BINDINGS_MAX {
            s.unit(UnitKind::Procedure).find("dba.acct").leave();
        }
        s.is("acct", "dba.acct");
    });
}

/// A `taint` of a statement goes to the scoping levels, which a plain block is
/// not, so it stands at one level and a later `open` ends it.
#[test]
fn a_taint_in_a_plain_block_is_of_one_level() {
    both(|s| {
        s.plain().stmt(S::Display, O::Tail, "dba.acct").end();
        s.find("dba.acct").is("acct", "dba.acct");
    });
}

/// A `taint` of a header goes to its block, scoping or not.
#[test]
fn a_taint_of_a_header_stands_at_its_block() {
    both(|s| {
        s.do_for("dba.acct").with(S::DoFor, O::Tail, "dbb.acct");
        s.is("acct", "unknown");
    });
}

#[test]
fn a_header_in_an_undecided_place_is_a_taint() {
    both(|s| {
        s.bindings.enter_preproc_if();
        s.for_each(&["dba.acct"]).is("acct", "unknown");
    });
    both(|s| {
        s.header(BlockKind::Undecided, S::Expression, &[]);
        s.for_each(&["dba.acct"]).is("acct", "unknown");
    });
    // The `&IF` ends with its `&ENDIF`.
    both(|s| {
        s.bindings.enter_preproc_if();
        s.bindings.leave_preproc_if();
        s.find("dba.acct").is("acct", "dba.acct");
    });
}

/// A `record` cell that would raise the buffer, inside an `&IF`.
#[test]
fn a_raise_in_a_preprocessor_branch_is_a_taint() {
    both(|s| {
        s.for_each(&["dba.acct"]).end();
        s.bindings.enter_preproc_if();
        s.stmt(S::Display, O::Field, "dba.acct")
            .is("acct", "unknown");
    });
}

/// A `taint` of a routine stands in the main block too, which a class body is
/// not.
#[test]
fn a_taint_of_a_routine_reaches_the_main_block_only() {
    both(|s| {
        s.unit(UnitKind::Procedure);
        taint(s, "dba.acct");
        s.leave().is("acct", "unknown");
    });
    let schema = pair(true);
    let mut s = Script::new(&schema);
    s.bindings = Bindings::new();
    s.unit(UnitKind::ClassBody).unit(UnitKind::Method);
    taint(&mut s, "dba.acct");
    s.leave().is("acct", "425");
}

/// A unit other than the main block has one level, its headers included.
#[test]
fn a_header_of_a_routine_whose_table_is_not_known_stays_to_its_end() {
    both(|s| {
        s.unit(UnitKind::Procedure).for_each(&["xx.acct"]).end();
        s.is("acct", "unknown");
    });
}

/// Only an unqualified name that is a table of its own covers no longer name.
#[test]
fn a_qualified_or_abbreviated_written_name_covers_the_longer_names() {
    let schema = load(
        &[
            (
                "dba",
                Some(df(&[("order", &["k"]), ("order-line", &["k"])])),
            ),
            ("dbb", Some(df(&[("other", &["k"])]))),
        ],
        &[],
    );
    for (table, qualified) in [("order", true), ("ord", false)] {
        let mut s = Script::new(&schema);
        s.bindings.taint_written(
            &schema,
            Written {
                table,
                qualified,
                reason: NotKnownReason::UnknownQualifier,
            },
            TaintAt::Statement,
        );
        assert_eq!(s.means("order-line"), "unknown", "{table} {qualified}");
    }
}

/// The mark that a header with an unknown table leaves covers the names that
/// its entry covered.
#[test]
fn an_unknown_mark_covers_what_its_written_name_covered() {
    let schema = load(
        &[
            (
                "dba",
                Some(df(&[("order", &["k"]), ("order-line", &["k"])])),
            ),
            ("dbb", Some(df(&[("other", &["k"])]))),
        ],
        &[],
    );
    // What the bound names give for `name` after a header that names `written`.
    let after = |written: &str, qualified: bool, name: &str| {
        let mut s = Script::new(&schema);
        s.header(BlockKind::For, S::ForEach, &[]);
        s.bindings.taint_written(
            &schema,
            Written {
                table: written,
                qualified,
                reason: NotKnownReason::Binding,
            },
            TaintAt::Header,
        );
        s.end().find(&format!("dba.{name}"));
        s.bindings.lookup(name, &schema).shadow == Binding::Unknown
    };
    assert!(after("ord", true, "order"), "a shorter name");
    assert!(after("order-line", false, "order"), "a longer name");
    assert!(!after("order", false, "order-line"), "a narrow name");
}

/// Step 0: the bound names do not change an exact name of one table, so they
/// answer as its shadow.
#[test]
fn an_exact_name_of_one_table_has_the_bound_names_as_its_shadow() {
    let check = |s: &Script, name: &str, shadow: Binding| {
        let bound = s.bindings.lookup(name, s.schema);
        assert_eq!((bound.binding, bound.shadow), (Binding::None, shadow));
    };
    let table = |s: &Script, name: &str| {
        let answer = s.schema.lookup_table(&fold_atom(name), DatabaseScope::Any);
        let Lookup::One(id) = answer.lookup else {
            panic!("{name}: {:?}", answer.lookup);
        };
        id
    };
    // In a main block that an includer may bind more names for.
    let schema = pair(true);
    let mut s = Script::new(&schema);
    s.bindings = Bindings::new();
    s.bindings.enter_unit(UnitKind::Main, true);
    s.find("dba.onlya");
    check(&s, "onlya", Binding::Bound(table(&s, "onlya")));
    // Beside a database with no file.
    let schema = load(&[("dba", Some(df(&dba_tables()))), ("audit", None)], &[]);
    let mut s = Script::new(&schema);
    s.find("dba.onlya");
    let bound = s.bindings.lookup("onlya", &schema);
    assert_eq!(bound.binding, Binding::None);
    assert!(matches!(bound.shadow, Binding::Bound(_)), "{bound:?}");
    // And a binding of a longer name is none of its own.
    let schema = load(
        &[
            (
                "dba",
                Some(df(&[("order", &["k"]), ("order-line", &["k"])])),
            ),
            ("dbb", Some(df(&[("other", &["k"])]))),
        ],
        &[],
    );
    let mut s = Script::new(&schema);
    s.find("dba.order-line");
    check(&s, "order", Binding::None);
}

/// MB65: inside the `FOR` header of an alias, an abbreviation means that buffer.
#[test]
fn an_abbreviation_of_a_buffer_that_an_alias_bound_is_that_buffer() {
    both(|s| {
        s.for_each(&["app.acct"]).find("acc").end();
        s.is("acct", "425");
    });
}

/// MB58: after a strong scope only `DISPLAY` is refused; any other `record`
/// cell was not run, and neither was a `DISPLAY` in a block after a strong and
/// a weak scope.
#[test]
fn mb58_a_record_cell_after_a_strong_scope() {
    both(|s| {
        s.do_for("dba.acct").end();
        s.stmt(S::Assign, O::Field, "dba.acct")
            .is("acct", "unknown");
    });
    both(|s| {
        s.do_for("dba.acct").end().repeat();
        s.stmt(S::Display, O::Field, "dba.acct").end();
        s.is("acct", "425");
    });
    both(|s| {
        s.do_for("dba.acct").end().for_each(&["dba.acct"]).end();
        s.repeat().stmt(S::Display, O::Field, "dba.acct").end();
        s.is("acct", "unknown");
    });
}

/// Step 5 for a row that MB57 did not run: at the main block it raises, and
/// inside a block it is a `taint`.
#[test]
fn an_open_that_did_not_run_raises_at_the_main_block_only() {
    both(|s| {
        s.for_each(&["dba.acct"]).end();
        s.stmt(S::Release, O::Record, "dba.acct")
            .is("acct", "dba.acct");
    });
    both(|s| {
        s.for_each(&["dba.acct"]).end().repeat();
        s.stmt(S::Release, O::Record, "dba.acct").end();
        s.is("acct", "unknown");
    });
}

/// A `FIND` that the compiler refuses after a strong scope may meet a `taint`
/// that opened the buffer, so it is a `taint` itself.
#[test]
fn a_refused_find_beside_a_live_taint_is_a_taint() {
    both(|s| {
        taint(s, "dba.acct");
        s.repeat().find("dbb.acct").do_for("dba.acct").end();
        s.find("dba.acct").is("acct", "unknown");
    });
}

/// The order of two taints does not matter.
#[test]
fn taints_of_two_tables_beside_one_of_them_take_the_answer_away() {
    for order in [["dba.acct", "dbb.acct"], ["dbb.acct", "dba.acct"]] {
        both(|s| {
            s.find("dba.acct");
            for name in order {
                taint(s, name);
            }
            s.is("acct", "unknown");
        });
    }
}

/// A written name is one entry at each level, beside the entries of a buffer.
#[test]
fn a_written_name_stands_at_each_of_its_levels() {
    both(|s| {
        s.find("dba.acct").find("dbc.acct").is("acct", "unknown");
    });
    both(|s| {
        s.for_each(&["dba.acct"]).find("dbc.acct");
        s.is("acct", "unknown");
    });
}

// ----- `spelling` -----

#[test]
fn spelling_is_plain_only_where_the_plain_name_gives_the_table() {
    let schema = pair(true);
    let id = |name: &str| {
        let (database, table) = name.split_once('.').unwrap();
        let database = schema.database_named(&fold_atom(database)).unwrap();
        let answer = schema.lookup_table(&fold_atom(table), DatabaseScope::In(database));
        let Lookup::One(id) = answer.lookup else {
            panic!("{name}");
        };
        id
    };
    let spelled = |bindings: &Bindings, name: &str, in_scope: &str| {
        let place = Place {
            bindings,
            in_scope: &|written: &str| written == in_scope,
        };
        spelling(&schema, id(name), &place)
    };
    let mut s = Script::new(&schema);
    assert_eq!(spelled(&s.bindings, "dba.onlya", ""), Spelling::Plain);
    assert_eq!(
        spelled(&s.bindings, "dba.onlya", "onlya"),
        Spelling::Qualified
    );
    assert_eq!(spelled(&s.bindings, "dba.acct", ""), Spelling::Qualified);
    s.find("dba.acct");
    assert_eq!(spelled(&s.bindings, "dba.acct", ""), Spelling::Plain);
    assert_eq!(spelled(&s.bindings, "dbb.acct", ""), Spelling::Qualified);
    taint(&mut s, "dbb.acct");
    assert_eq!(spelled(&s.bindings, "dba.acct", ""), Spelling::Qualified);
    let mut opaque = Bindings::new();
    opaque.enter_unit(UnitKind::Main, true);
    assert_eq!(spelled(&opaque, "dba.onlya", ""), Spelling::Qualified);
}

#[test]
fn spelling_is_qualified_beside_a_database_with_no_file_and_plain_with_one_database() {
    let schema = load(&[("dba", Some(df(&dba_tables()))), ("audit", None)], &[]);
    let answer = schema.lookup_table(&fold_atom("onlya"), DatabaseScope::Any);
    let Lookup::One(id) = answer.lookup else {
        panic!("onlya");
    };
    let mut bindings = Bindings::new();
    bindings.enter_unit(UnitKind::Main, false);
    let place = Place {
        bindings: &bindings,
        in_scope: &|_: &str| false,
    };
    assert_eq!(spelling(&schema, id, &place), Spelling::Qualified);

    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/schema/one.df");
    fs.insert(path.clone(), df(&dba_tables()));
    let (one, _) = SchemaLoader::load_files(&[path], &fs);
    let id = one.table_id(&fold_atom("onlya")).unwrap();
    assert_eq!(spelling(&one, id, &place), Spelling::Plain);
}

/// The form of each top-level statement of `source`.
#[track_caller]
fn forms(source: &str) -> Vec<S> {
    let program = oxabl_parser::try_parse(source).expect("the parser returns a program");
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let tokens = oxabl_lexer::tokenize(source);
    program
        .top_level()
        .map(|stmt| S::of(stmt, &tokens))
        .collect()
}

#[test]
fn a_statement_takes_the_form_of_its_row() {
    for (source, form) in [
        ("FIND FIRST acct.", S::Find),
        ("FOR EACH acct: END.", S::ForEach),
        ("CREATE acct.", S::Create),
        ("CREATE BUTTON h.", S::CreateHandle),
        ("DELETE acct.", S::Delete),
        ("INSERT acct.", S::Insert),
        ("INSERT INTO acct (ka) VALUES (1).", S::SqlDml),
        ("DELETE FROM acct.", S::SqlDml),
        ("UPDATE dba.acct.", S::Update),
        ("UPDATE dba.acct.ka.", S::Update),
        (
            "UPDATE dba.acct SET ka = 1 WHERE dba.acct.ka = 0.",
            S::SqlDml,
        ),
        ("UPDATE dba.acct /* c */ SET ka = 1.", S::SqlDml),
        ("DEFINE QUERY q FOR acct.", S::DefineQuery),
        ("DEFINE NEW SHARED QUERY q FOR acct.", S::Unmodelled),
        ("DEFINE BUFFER b FOR acct.", S::DefineBuffer),
        ("OPEN QUERY q FOR EACH acct.", S::OpenQuery),
        ("RAW-TRANSFER acct TO r.", S::RawTransfer),
        ("SELECT * FROM acct.", S::Select),
        ("DISPLAY acct.ka.", S::Display),
        ("x = acct.ka.", S::Assignment),
        ("DO FOR acct: END.", S::Expression),
        ("LEAVE.", S::Expression),
    ] {
        assert_eq!(forms(source), [form], "{source}");
    }
}

#[test]
fn a_header_record_takes_the_form_of_its_block_and_strength() {
    for (source, form) in [
        ("DO FOR acct: END.", S::DoFor),
        ("DO PRESELECT EACH acct: END.", S::DoPreselect),
        ("REPEAT FOR acct: END.", S::RepeatFor),
        ("REPEAT PRESELECT EACH acct: END.", S::RepeatPreselect),
    ] {
        let program = oxabl_parser::try_parse(source).expect("the parser returns a program");
        let stmt = program.top_level().next().expect("a statement");
        let records = match &stmt.kind {
            oxabl_ast::StatementKind::Do { records, .. }
            | oxabl_ast::StatementKind::Repeat { records, .. } => *records,
            other => panic!("{source}: {other:?}"),
        };
        let records = program.pools.stmts.header_records(records);
        assert_eq!(records.len(), 1, "{source}");
        assert_eq!(
            S::of_header(&stmt.kind, records[0].strength),
            form,
            "{source}"
        );
    }
}
