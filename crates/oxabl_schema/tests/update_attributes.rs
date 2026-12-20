//! Each attribute an `UPDATE` directive can write reaches the object it names
//! and touches no other attribute of that object. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_schema::{Field, Index, Schema, SchemaLoader, Sequence, Table};
use oxabl_workspace::InMemoryFileSystem;

const BASE: &str = r#"
ADD SEQUENCE "s"
  INITIAL 1
  INCREMENT 2
  MIN-VAL 0
  MAX-VAL 100

ADD TABLE "t"
  AREA "Area one"
  DESCRIPTION "table description"
  DUMP-NAME "tdump"
  LABEL "table label"
  VALEXP "table valexp"
  VALMSG "table valmsg"
  CATEGORY "table category"
  BUFFER-POOL "Alternate"
  CIPHER-NAME "AES"

ADD FIELD "f" OF "t" AS character
  FORMAT "x(8)"
  INITIAL "init"
  LABEL "field label"
  DESCRIPTION "field description"
  HELP "field help"
  VALEXP "field valexp"
  VALMSG "field valmsg"
  POSITION 2
  ORDER 10
  MAX-WIDTH 80
  DECIMALS 3
  EXTENT 4
  COLUMN-LABEL "column"
  LOB-AREA "lob area"
  LOB-BYTES 1000
  LOB-SIZE 100M
  CLOB-CODEPAGE "utf-8"
  CLOB-COLLATION "basic"
  CLOB-TYPE 1
  LABEL-SA "label sa"
  COLUMN-LABEL-SA "column sa"
  FORMAT-SA "format sa"
  INITIAL-SA "initial sa"
  HELP-SA "help sa"
  VALMSG-SA "valmsg sa"
  VIEW-AS "radio-set"
  SQL-WIDTH 40

ADD FIELD "g" OF "t" AS integer

ADD INDEX "j" ON "t"
  INDEX-FIELD "g" ASCENDING

ADD INDEX "i" ON "t"
  AREA "Index area"
  DESCRIPTION "index description"
  INDEX-FIELD "f" ASCENDING
"#;

fn load(update: &str) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let paths = [PathBuf::from("/base.df"), PathBuf::from("/update.df")];
    fs.insert(paths[0].clone(), BASE.to_string());
    fs.insert(paths[1].clone(), update.to_string());
    let (schema, diagnostics) = SchemaLoader::load_files(&paths, &fs);
    assert_eq!(diagnostics, [], "unexpected diagnostics for {update:?}");
    schema
}

fn table_of(schema: &Schema) -> Table {
    schema.table("t").expect("table t").clone()
}

fn field_of(schema: &Schema) -> Field {
    schema
        .table("t")
        .and_then(|t| t.field("f"))
        .expect("f")
        .clone()
}

fn index_of(schema: &Schema) -> Index {
    schema
        .table("t")
        .and_then(|t| t.indexes.iter().find(|i| i.display_name == "i"))
        .expect("index i")
        .clone()
}

fn sequence_of(schema: &Schema) -> Sequence {
    schema.sequence("s").expect("sequence s").clone()
}

type Cases<'a, T> = Vec<(&'a str, Box<dyn Fn(&mut T)>)>;

/// Update texts with the change each one makes to the object of `BASE`. After
/// the update the object equals the base object with the change applied: the
/// attribute is set, and every other attribute is as it was.
fn check<T: PartialEq + std::fmt::Debug>(kind: &str, take: fn(&Schema) -> T, cases: Cases<T>) {
    let base = take(&load(""));
    for (update, change) in cases {
        let text = format!("UPDATE {kind}\n  {update}\n");
        let mut expected = take(&load(""));
        change(&mut expected);
        assert_ne!(base, expected, "{update:?} must change something");
        assert_eq!(take(&load(&text)), expected, "after {update:?}");
    }
}

/// The cases of one object: an update text and the change it makes.
macro_rules! cases {
    ($ty:ty; $(($update:expr, |$arg:ident| $change:expr)),* $(,)?) => {
        vec![$(($update, Box::new(|$arg: &mut $ty| $change) as Box<dyn Fn(&mut $ty)>)),*]
    };
}

#[test]
fn update_table_writes_each_attribute() {
    check(
        "TABLE \"t\"",
        table_of,
        cases![Table;
            ("AREA \"Area two\"", |t| t.area = Some("Area two".into())),
            ("DESCRIPTION \"new\"", |t| t.description = Some("new".into())),
            ("DUMP-NAME \"newdump\"", |t| t.dump_name = Some("newdump".into())),
            ("FROZEN", |t| t.frozen = true),
            ("HIDDEN", |t| t.hidden = true),
            ("LABEL \"new\"", |t| t.label = Some("new".into())),
            ("VALEXP \"new\"", |t| t.valexp = Some("new".into())),
            ("VALMSG \"new\"", |t| t.valmsg = Some("new".into())),
            ("CATEGORY \"new\"", |t| t.category = Some("new".into())),
            ("MULTITENANT yes", |t| t.multitenant = true),
            ("KEEP-DEFAULT-AREA", |t| t.keep_default_area = true),
            ("BUFFER-POOL \"Other\"", |t| t.buffer_pool = Some("Other".into())),
            ("ENCRYPTION yes", |t| t.encryption = Some(true)),
            ("CIPHER-NAME \"CHACHA\"", |t| t.cipher_name = Some("CHACHA".into())),
        ],
    );
}

#[test]
fn update_field_writes_each_attribute() {
    check(
        "FIELD \"f\" OF \"t\"",
        field_of,
        cases![Field;
            ("FORMAT \"x(20)\"", |f| f.format = Some("x(20)".into())),
            ("INITIAL \"other\"", |f| f.initial = Some("other".into())),
            ("LABEL \"new\"", |f| f.label = Some("new".into())),
            ("DESCRIPTION \"new\"", |f| f.description = Some("new".into())),
            ("HELP \"new\"", |f| f.help = Some("new".into())),
            ("VALEXP \"new\"", |f| f.valexp = Some("new".into())),
            ("VALMSG \"new\"", |f| f.valmsg = Some("new".into())),
            ("POSITION 7", |f| f.position = Some(7)),
            ("ORDER 70", |f| f.order = Some(70)),
            ("MAX-WIDTH 90", |f| f.max_width = Some(90)),
            ("DECIMALS 5", |f| f.decimals = Some(5)),
            ("EXTENT 6", |f| f.extent = Some(6)),
            ("MANDATORY", |f| f.mandatory = true),
            ("CASE-SENSITIVE", |f| f.case_sensitive = true),
            ("COLUMN-LABEL \"new\"", |f| f.column_label = Some("new".into())),
            ("LOB-AREA \"new\"", |f| details(f).lob_area = Some("new".into())),
            ("LOB-BYTES 2000", |f| details(f).lob_bytes = Some(2000)),
            ("LOB-SIZE 5M", |f| details(f).lob_size = Some("5M".into())),
            ("CLOB-CODEPAGE \"latin1\"", |f| {
                details(f).clob_codepage = Some("latin1".into());
            }),
            ("CLOB-COLLATION \"other\"", |f| {
                details(f).clob_collation = Some("other".into());
            }),
            ("CLOB-TYPE 2", |f| details(f).clob_type = Some(2)),
            ("LABEL-SA \"new\"", |f| details(f).label_sa = Some("new".into())),
            ("COLUMN-LABEL-SA \"new\"", |f| {
                details(f).column_label_sa = Some("new".into());
            }),
            ("FORMAT-SA \"new\"", |f| details(f).format_sa = Some("new".into())),
            ("INITIAL-SA \"new\"", |f| details(f).initial_sa = Some("new".into())),
            ("HELP-SA \"new\"", |f| details(f).help_sa = Some("new".into())),
            ("VALMSG-SA \"new\"", |f| details(f).valmsg_sa = Some("new".into())),
            ("VIEW-AS \"combo-box\"", |f| extra(f, "VIEW-AS", "combo-box")),
            ("SQL-WIDTH 80", |f| extra(f, "SQL-WIDTH", "80")),
        ],
    );
}

/// Set the value of the attribute that the model keeps as text under `key`.
fn extra(field: &mut Field, key: &str, value: &str) {
    let key = oxabl_schema::fold_atom(key);
    let slot = field
        .extras
        .iter_mut()
        .find(|(known, _)| *known == key)
        .expect("the base has the attribute");
    slot.1 = value.to_string();
}

fn details(field: &mut Field) -> &mut oxabl_schema::FieldDetails {
    field.details.as_deref_mut().expect("the base has details")
}

#[test]
fn update_index_writes_each_attribute() {
    check(
        "INDEX \"i\" ON \"t\"",
        index_of,
        cases![Index;
            ("AREA \"Other area\"", |i| i.area = Some("Other area".into())),
            ("DESCRIPTION \"new\"", |i| i.description = Some("new".into())),
            ("UNIQUE", |i| i.unique = true),
            ("PRIMARY", |i| i.primary = true),
            ("WORD", |i| i.word = true),
            ("INACTIVE", |i| i.inactive = true),
            ("IS-LOCAL", |i| i.is_local = true),
        ],
    );
}

#[test]
fn update_index_replaces_its_field_list() {
    let schema = load("UPDATE INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"g\" DESCENDING\n");
    let index = index_of(&schema);
    let fields: Vec<_> = index
        .fields
        .iter()
        .map(|f| (f.display_name.as_str(), f.ascending))
        .collect();
    assert_eq!(fields, [("g", false)]);
}

#[test]
fn update_sequence_writes_each_attribute() {
    check(
        "SEQUENCE \"s\"",
        sequence_of,
        cases![Sequence;
            ("INITIAL 5", |s| s.initial = Some(5)),
            ("INCREMENT 7", |s| s.increment = Some(7)),
            ("MIN-VAL 3", |s| s.min_val = Some(3)),
            ("MAX-VAL 900", |s| s.max_val = Some(900)),
            ("CYCLE-ON-LIMIT yes", |s| s.cycle_on_limit = true),
        ],
    );
}
