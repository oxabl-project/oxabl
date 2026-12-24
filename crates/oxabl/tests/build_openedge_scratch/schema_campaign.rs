//! The mutation campaign of the schema that a unit uses
//! (`oxabl::build::schema_use`): whenever an edit of the schema leaves that
//! part of the dump as it was, a compile of the unit gives r-code equal to the
//! r-code before the edit (`common::openedge::oracle`).
//!
//! Each edit is a delta `.df` of up to three directives, loaded into a copy of
//! one base database. The part of a unit is the dumped definition of each table
//! and sequence that its words can name, and the words that are ambiguous. A
//! unit that needs the whole schema has the whole dump as its part. The words
//! of a class that a compile key would hold by its signature come from the
//! signature text (`schema_use::sources`).
//!
//! A schema change can stop a method body of such a class from compiling while
//! its signature stays. The class then fails in a build and its users keep their
//! r-code, as after a body edit. A user that keeps its part is then compiled
//! against the signature text of the class, which must give its r-code.
//!
//! One corpus has one database, the other two databases with tables of one name
//! and an alias.
//!
//! `OXABL_SCHEMA_EDITS` is the number of edits that must load and change the
//! schema (100; the proof in `compile-key.md` ran 3000), `OXABL_SCHEMA_SEED`
//! chooses them (1) and `OXABL_SCHEMA_SLOTS` is the number of compiler sessions
//! at once (2).

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::PathBuf;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

use oxabl::build::schema_use::{
    DatabaseNames, SchemaNames, SchemaUse, TableNames, WholeSchema, schema_use, sources,
};
use oxabl::build::signature::signature;
use oxabl_analyze::{PreprocessMode, expand_source_tracking};
use oxabl_common::FileId;
use oxabl_pipeline::ExpandedUnit;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig};

use crate::Scratch;
use crate::common::openedge::oracle::{Oracle, Verdict};

/// A table of a base schema: its name and its fields with their types. The
/// first field has the primary index.
type Table = (&'static str, &'static [(&'static str, &'static str)]);

struct Schema {
    name: &'static str,
    tables: &'static [Table],
    /// The sequences, validations and indexes.
    extra: &'static str,
}

struct Corpus {
    /// A unit is a `.p` or `.cls`; a class stands before its users.
    sources: &'static [(&'static str, &'static str)],
    /// The files that a file reaches: its includes and classes.
    edges: &'static [(&'static str, &'static [&'static str])],
    databases: &'static [Schema],
    /// An alias and its database.
    alias: Option<(&'static str, &'static str)>,
}

const ONE_DATABASE: Corpus = Corpus {
    sources: &[
        (
            "pkg/Holder.cls",
            "CLASS pkg.Holder:\n  DEFINE PROTECTED TEMP-TABLE tc LIKE carrier.\n  METHOD PUBLIC VOID Fill(): CREATE tc. END METHOD.\nEND CLASS.\n",
        ),
        (
            "pkg/Sub.cls",
            "CLASS pkg.Sub INHERITS pkg.Holder:\n  METHOD PUBLIC CHARACTER First(): FIND FIRST tc NO-ERROR. RETURN tc.cname. END METHOD.\nEND CLASS.\n",
        ),
        // Three levels, read by their signatures: the bodies name tables that
        // a user does not.
        (
            "pkg/Base.cls",
            "CLASS pkg.Base:\n  DEFINE PROTECTED BUFFER bc FOR carrier.\n  DEFINE PRIVATE BUFFER bw FOR warehouse.\n  DEFINE PROTECTED TEMP-TABLE ttItem LIKE item.\n  DEFINE PRIVATE TEMP-TABLE ttLog LIKE itemlog.\n  DEFINE PRIVATE DATASET dsLog FOR ttLog.\n  DEFINE PROTECTED VARIABLE seen LIKE spare.note NO-UNDO.\n  METHOD PUBLIC VOID Load():\n    FOR EACH bw: DISPLAY bw.wh-name. END.\n    FOR EACH audit-trail NO-LOCK: DISPLAY audit-trail.who. END.\n  END METHOD.\nEND CLASS.\n",
        ),
        (
            "pkg/Mid.cls",
            "CLASS pkg.Mid INHERITS pkg.Base:\n  {inc/members.i}\n  METHOD PUBLIC VOID Show():\n    FOR EACH customer NO-LOCK: DISPLAY customer.name customer.balance. END.\n  END METHOD.\nEND CLASS.\n",
        ),
        (
            "inc/members.i",
            "DEFINE PUBLIC VARIABLE counter LIKE custorder.order-num NO-UNDO.\n  METHOD PUBLIC VOID Areas(): FOR EACH region: DISPLAY region.descr. END. END METHOD.\n",
        ),
        (
            "pkg/Leaf.cls",
            "CLASS pkg.Leaf INHERITS pkg.Mid:\n  METHOD PUBLIC VOID Orders(): FOR EACH custorder: DISPLAY custorder.zoneb. END. END METHOD.\nEND CLASS.\n",
        ),
        (
            "pkg/UseLeaf.cls",
            "CLASS pkg.UseLeaf INHERITS pkg.Leaf:\n  METHOD PUBLIC VOID Go(): FIND FIRST bc NO-ERROR. DISPLAY bc.cname. CREATE ttItem. END METHOD.\nEND CLASS.\n",
        ),
        (
            "use-leaf.p",
            "DEFINE VARIABLE o AS pkg.Leaf NO-UNDO. o = NEW pkg.Leaf(). o:Load(). MESSAGE o:counter.\n",
        ),
        (
            "use-holder.p",
            "DEFINE VARIABLE o AS pkg.Holder NO-UNDO. o = NEW pkg.Holder(). o:Fill().\n",
        ),
        (
            "full.p",
            "FOR EACH customer NO-LOCK: DISPLAY customer.name customer.balance. END.\n",
        ),
        (
            "abbrev.p",
            "FOR EACH custom NO-LOCK: DISPLAY custom.nam. END.\n",
        ),
        ("update.p", "FIND FIRST customer. UPDATE customer.region.\n"),
        ("delete.p", "FIND FIRST customer. DELETE customer.\n"),
        ("like-field.p", "DEFINE VARIABLE v LIKE weig. DISPLAY v.\n"),
        (
            "like-table.p",
            "DEFINE TEMP-TABLE tt LIKE item. CREATE tt. DISPLAY tt.\n",
        ),
        ("seq.p", "MESSAGE NEXT-VALUE(next-order).\n"),
        (
            "pp-name.p",
            "&SCOPED-DEFINE t carrier /* region */\nFOR EACH {&t}: DISPLAY {&t}. END.\n",
        ),
        ("argument.p", "{inc/show.i &tbl=warehouse /* carrier */}\n"),
        (
            "inc/show.i",
            "FOR EACH {&tbl}: DISPLAY {&tbl}. END. /* item */\n",
        ),
        (
            "joined.p",
            "&SCOPED-DEFINE x ware\nFOR EACH {&x}house: DISPLAY wh-name. END.\n",
        ),
        (
            "join-after.p",
            "&SCOPED-DEFINE x arrier\nFOR EACH c{&x}: END.\n",
        ),
        (
            "join-between.p",
            "&SCOPED-DEFINE a wa\n&SCOPED-DEFINE b se\nFOR EACH {&a}rehou{&b}: DISPLAY wh-code. END.\n",
        ),
        (
            "join-one.p",
            "&SCOPED-DEFINE x carrie\nFOR EACH {&x}r: DISPLAY cname. END.\n",
        ),
        (
            "join-inside.p",
            "&SCOPED-DEFINE p custo\nFOR EACH {&p}mer NO-LOCK: DISPLAY balance. END.\n",
        ),
        (
            "join-abbrev.p",
            "&SCOPED-DEFINE x cust\nFOR EACH {&x}om: DISPLAY {&x}om.zonea. END.\n",
        ),
        (
            "join-period.p",
            "&SCOPED-DEFINE q customer.na\nFOR EACH customer: DISPLAY {&q}me. END.\n",
        ),
        (
            "join-blank.p",
            "&SCOPED-DEFINE r EACH cust\nFOR {&r}omer: DISPLAY cust-num. END.\n",
        ),
        (
            "join-empty.p",
            "&SCOPED-DEFINE e\nFOR EACH carr{&e}ier: DISPLAY scac. END.\n",
        ),
        ("join-arg.p", "{inc/arg.i ware}\n"),
        ("inc/arg.i", "FOR EACH {1}house: DISPLAY wh-code. END.\n"),
        ("join-named.p", "{inc/named.i &p=spa}\n"),
        ("inc/named.i", "FOR EACH {&p}re: DISPLAY note. END.\n"),
        (
            "join-field.p",
            "&SCOPED-DEFINE f wh-\nDEFINE VARIABLE v LIKE {&f}name. DISPLAY v.\n",
        ),
        (
            "join-seq.p",
            "&SCOPED-DEFINE o order\nMESSAGE NEXT-VALUE(next-{&o}).\n",
        ),
        (
            "value-end.p",
            "&SCOPED-DEFINE t c~~\nFOR EACH {&t}\narrier: END.\n",
        ),
        (
            "value-comment.p",
            "&SCOPED-DEFINE t c/* c */~~\nFOR EACH {&t}\nustorder: END.\n",
        ),
        (
            "digraph.p",
            "&SCOPED-DEFINE a c\nFOR EACH ;(&a;)arrier: END.\n",
        ),
        // `zo` is ambiguous, so only the part `neb` gives the field.
        (
            "join-suffix.p",
            "&SCOPED-DEFINE f zo\nDEFINE VARIABLE v LIKE {&f}neb. DISPLAY v.\n",
        ),
        ("space-escape.p", "FOR EACH~tcarrier: END.\n"),
        (
            "like-exact.p",
            "DEFINE VARIABLE v LIKE weight. DISPLAY v.\n",
        ),
        // The cases that need the whole schema.
        (
            "touch.p",
            "&SCOPED-DEFINE x1 c\n&SCOPED-DEFINE x2 arrier\nFOR EACH {&x1}{&x2}: END.\n",
        ),
        (
            "built-in.p",
            "FOR EACH {&WINDOW-SYSTEM}: DISPLAY {&WINDOW-SYSTEM}. END.\n",
        ),
        ("octal.p", "FOR EACH ~143arrier: END.\n"),
        (
            "value-octal.p",
            "&SCOPED-DEFINE t ~~\nFOR EACH {&t}143arrier: END.\n",
        ),
        (
            "value-reference.p",
            "&SCOPED-DEFINE a c\n&SCOPED-DEFINE t {&a}~~ \nFOR EACH {&t}\narrier: END.\n",
        ),
        ("tilde.p", "FOR EACH c~arrier: END.\n"),
        (
            "branch.p",
            "&IF FALSE &THEN\nFOR EACH carrier: END.\n&ELSE\nFOR EACH region: DISPLAY region.descr. END.\n&ENDIF\n",
        ),
        (
            "plain.p",
            "DEFINE VARIABLE i AS INTEGER NO-UNDO. i = 1. DISPLAY i.\n",
        ),
        // Comments and strings with the names of tables and fields.
        (
            "comments.p",
            "/* customer warehouse item carrier */\nDEFINE VARIABLE i AS INTEGER NO-UNDO. // spare region\ni = 1. /* next-order /* custorder */ weight audit */\n/* itemlog\n   balance */ DISPLAY i (/* zonea */ 1). // house\n",
        ),
        (
            "comments-kept.p",
            "DEFINE VARIABLE i AS INTEGER NO-UNDO. /* the region's carrier */\ni = 1. DISPLAY i. // \"spare\"\n",
        ),
        (
            "strings.p",
            "MESSAGE \"customer warehouse\" 'spare /* item */' \"// carrier\".\nFOR EACH region: DISPLAY \"itemlog\" region.code. END.\n",
        ),
        (
            "buffer.p",
            "DEFINE BUFFER b FOR itemlog. FOR EACH b: DISPLAY b.logid. END.\n",
        ),
        (
            "query.p",
            "DEFINE QUERY q FOR customer, custorder SCROLLING.\nOPEN QUERY q FOR EACH customer, EACH custorder WHERE custorder.cust-num = customer.cust-num.\nGET FIRST q.\n",
        ),
        (
            "canfind.p",
            "IF CAN-FIND(FIRST audit WHERE audit.seq-id = 1) THEN MESSAGE \"found\".\n",
        ),
        (
            "index.p",
            "FOR EACH custorder WHERE custorder.order-date = TODAY AND custorder.cust-num = 1: DISPLAY custorder. END.\n",
        ),
        ("frame.p", "FIND FIRST item. UPDATE item WITH 1 COLUMN.\n"),
        (
            "names.p",
            "DEFINE VARIABLE weight AS INTEGER NO-UNDO. DEFINE VARIABLE name AS CHARACTER NO-UNDO. weight = 1. name = \"a\".\n",
        ),
        (
            "qualified.p",
            "FOR EACH d.region NO-LOCK: DISPLAY d.region.code. END.\n",
        ),
        (
            "join.p",
            "FOR EACH itemlog, EACH item WHERE item.item-num = itemlog.item-num: DISPLAY item.descr itemlog.logid. END.\n",
        ),
        (
            "copy.p",
            "DEFINE TEMP-TABLE tt LIKE spare.\nFOR EACH spare: CREATE tt. BUFFER-COPY spare TO tt. END.\nDEFINE VARIABLE v LIKE spare.note. v = \"a\".\n",
        ),
        (
            "browse.p",
            "DEFINE QUERY q FOR warehouse.\nDEFINE BROWSE br QUERY q DISPLAY warehouse.wh-code warehouse.wh-name WITH 5 DOWN.\n",
        ),
        ("chain.p", "FIND FIRST region. UPDATE region.code.\n"),
    ],
    edges: &[
        ("pkg/Sub.cls", &["pkg/Holder.cls"]),
        ("pkg/Mid.cls", &["pkg/Base.cls", "inc/members.i"]),
        ("pkg/Leaf.cls", &["pkg/Mid.cls"]),
        ("pkg/UseLeaf.cls", &["pkg/Leaf.cls"]),
        ("use-leaf.p", &["pkg/Leaf.cls"]),
        ("use-holder.p", &["pkg/Holder.cls"]),
        ("argument.p", &["inc/show.i"]),
        ("join-arg.p", &["inc/arg.i"]),
        ("join-named.p", &["inc/named.i"]),
    ],
    databases: &[Schema {
        name: "d",
        tables: &[
            (
                "customer",
                &[
                    ("cust-num", "integer"),
                    ("name", "character"),
                    ("region", "character"),
                    ("balance", "decimal"),
                    ("zonea", "date"),
                ],
            ),
            (
                "custorder",
                &[
                    ("order-num", "integer"),
                    ("cust-num", "integer"),
                    ("order-date", "date"),
                    ("zoneb", "character"),
                ],
            ),
            (
                "item",
                &[
                    ("item-num", "integer"),
                    ("descr", "character"),
                    ("weight", "decimal"),
                ],
            ),
            ("itemlog", &[("logid", "integer"), ("item-num", "integer")]),
            ("region", &[("code", "character"), ("descr", "character")]),
            (
                "warehouse",
                &[("wh-code", "integer"), ("wh-name", "character")],
            ),
            ("carrier", &[("scac", "character"), ("cname", "character")]),
            (
                "audit-trail",
                &[("seq-id", "integer"), ("who", "character")],
            ),
            ("spare", &[("spare-num", "integer"), ("note", "character")]),
            // The value of `{&WINDOW-SYSTEM}`.
            ("tty", &[("u-num", "integer")]),
        ],
        extra: "ADD SEQUENCE \"next-order\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n\
                UPDATE FIELD \"region\" OF \"customer\"\n  VALEXP \"CAN-FIND(FIRST region WHERE region.code = customer.region)\"\n  VALMSG \"no such region\"\n\n\
                UPDATE TABLE \"customer\"\n  VALEXP \"NOT CAN-FIND(FIRST custorder WHERE custorder.cust-num = customer.cust-num)\"\n  VALMSG \"has orders\"\n\n\
                UPDATE FIELD \"code\" OF \"region\"\n  VALEXP \"CAN-FIND(FIRST carrier)\"\n  VALMSG \"no carrier\"\n\n\
                ADD INDEX \"order-date\" ON \"custorder\"\n  AREA \"Schema Area\"\n  INDEX-FIELD \"order-date\" ASCENDING\n\n",
    }],
    alias: None,
};

const TWO_DATABASES: Corpus = Corpus {
    sources: &[
        (
            "first.p",
            "FOR EACH d.customer NO-LOCK: DISPLAY d.customer.name. END.\n",
        ),
        (
            "second.p",
            "FOR EACH e.customer NO-LOCK: DISPLAY e.customer.name. END.\n",
        ),
        (
            "alias.p",
            "FOR EACH al.customer NO-LOCK: DISPLAY al.customer.phone. END.\n",
        ),
        (
            "alias-abbrev.p",
            "FOR EACH al.cust NO-LOCK: DISPLAY al.cust.name. END.\n",
        ),
        (
            "alias-field.p",
            "DEFINE VARIABLE v LIKE al.region.descr. DISPLAY v.\n",
        ),
        ("only-first.p", "FOR EACH item: DISPLAY item.descr. END.\n"),
        (
            "only-second.p",
            "FOR EACH vendor: DISPLAY vendor.vname. END.\n",
        ),
        (
            "update.p",
            "FIND FIRST al.customer. UPDATE al.customer.name.\n",
        ),
        (
            "seq.p",
            "MESSAGE NEXT-VALUE(next-order, d) NEXT-VALUE(next-order, al).\n",
        ),
        (
            "like.p",
            "DEFINE TEMP-TABLE tt LIKE e.vendor. DEFINE BUFFER b FOR d.region. CREATE tt. FIND FIRST b.\n",
        ),
        ("argument.p", "{inc/show.i &tbl=al.region}\n"),
        ("inc/show.i", "FOR EACH {&tbl}: DISPLAY {&tbl}. END.\n"),
        (
            "joined.p",
            "&SCOPED-DEFINE x ven\nFOR EACH al.{&x}dor: DISPLAY vname. END.\n",
        ),
        (
            "comments.p",
            "/* d.customer e.customer vendor item */\nDEFINE VARIABLE i AS INTEGER NO-UNDO. i = 1. // al.region next-order\nDISPLAY i.\n",
        ),
    ],
    edges: &[("argument.p", &["inc/show.i"])],
    databases: &[
        Schema {
            name: "d",
            tables: &[
                (
                    "customer",
                    &[("cust-num", "integer"), ("name", "character")],
                ),
                ("region", &[("code", "character"), ("descr", "character")]),
                ("item", &[("item-num", "integer"), ("descr", "character")]),
            ],
            extra: "ADD SEQUENCE \"next-order\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n",
        },
        Schema {
            name: "e",
            tables: &[
                (
                    "customer",
                    &[
                        ("cust-num", "integer"),
                        ("name", "character"),
                        ("phone", "character"),
                    ],
                ),
                ("region", &[("code", "character"), ("descr", "character")]),
                ("vendor", &[("vend-num", "integer"), ("vname", "character")]),
            ],
            extra: "ADD SEQUENCE \"next-order\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n\
                    UPDATE FIELD \"name\" OF \"customer\"\n  VALEXP \"CAN-FIND(FIRST al.region)\"\n  VALMSG \"v\"\n\n",
        },
    ],
    alias: Some(("al", "e")),
};

/// Names for new tables: most are a word, an abbreviation or a joined part of
/// a corpus, or make one ambiguous.
const NEW_TABLES: [&str; 37] = [
    "c",
    "cu",
    "cust",
    "customers",
    "custorders",
    "custom",
    "item",
    "item2",
    "itemx",
    "i",
    "w",
    "ware",
    "warehouses",
    "next",
    "v",
    "reg",
    "regions",
    "carriers",
    "car",
    "audit",
    "audit-log",
    "o",
    "weig",
    "ledger",
    "journal",
    "pkg",
    "d",
    "br",
    "house",
    "bighouse",
    "carrie",
    "xrier",
    "custo",
    "rehouse",
    "vendor",
    "vendors",
    "al",
];
const NEW_FIELDS: [&str; 27] = [
    "nam",
    "namex",
    "weight",
    "weig",
    "weight2",
    "zone",
    "i",
    "v",
    "o",
    "cust",
    "item",
    "carrier",
    "wh-name",
    "region",
    "region2",
    "code",
    "logid",
    "audit",
    "next-order",
    "customer",
    "extra",
    "memo",
    "house",
    "myhouse",
    "spa",
    "rier",
    "vname",
];
const NEW_SEQUENCES: [&str; 7] = [
    "next-item",
    "next-order2",
    "next-ord",
    "warehouse",
    "i",
    "next-ordering",
    "xnext-1",
];
const TYPES: [&str; 4] = ["integer", "character", "decimal", "date"];

fn base_df(schema: &Schema) -> String {
    let mut df = String::new();
    for (table, fields) in schema.tables {
        df += &table_df(table, fields);
    }
    df + schema.extra
}

fn table_df(table: &str, fields: &[(&str, &str)]) -> String {
    let mut df =
        format!("ADD TABLE \"{table}\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"{table}\"\n\n");
    for (place, (field, data_type)) in fields.iter().enumerate() {
        df += &format!(
            "ADD FIELD \"{field}\" OF \"{table}\" AS {data_type}\n  ORDER {}\n\n",
            (place + 1) * 10
        );
    }
    let key = fields[0].0;
    df + &format!(
        "ADD INDEX \"pk-{table}\" ON \"{table}\"\n  AREA \"Schema Area\"\n  PRIMARY\n  INDEX-FIELD \"{key}\" ASCENDING\n\n"
    )
}

/// Splitmix64.
struct Random(u64);

impl Random {
    fn below(&mut self, limit: usize) -> usize {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut mixed = self.0;
        mixed = (mixed ^ (mixed >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        mixed = (mixed ^ (mixed >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        ((mixed ^ (mixed >> 31)) % limit as u64) as usize
    }

    fn pick<'a, T>(&mut self, items: &'a [T]) -> &'a T {
        &items[self.below(items.len())]
    }
}

/// One directive of a delta on the tables `tables`, and its kind for the
/// report.
fn directive(random: &mut Random, tables: &[Table], number: usize) -> (&'static str, String) {
    let &(table, fields) = random.pick(tables);
    let &(field, data_type) = random.pick(fields);
    let other = random.pick(tables).0;
    let data = random.pick(&TYPES);
    let new_field = random.pick(&NEW_FIELDS);
    let update = format!("UPDATE FIELD \"{field}\" OF \"{table}\"\n ");
    match random.below(18) {
        0 | 1 => {
            let name = random.pick(&NEW_TABLES);
            let fields = [("key1", "integer"), (*new_field, *data)];
            ("add table", table_df(name, &fields))
        }
        2 | 3 => (
            "add field",
            format!(
                "ADD FIELD \"{new_field}\" OF \"{table}\" AS {data}\n  ORDER {}\n\n",
                500 + number % 500
            ),
        ),
        4 => (
            "add index",
            format!(
                "ADD INDEX \"x{number}\" ON \"{table}\"\n  AREA \"Schema Area\"\n  INDEX-FIELD \"{field}\" ASCENDING\n\n"
            ),
        ),
        5 => {
            let format = match data_type {
                "integer" => ">>>>>>9",
                "decimal" => ">>>9.999",
                "date" => "99/99/9999",
                _ => "x(40)",
            };
            ("field format", format!("{update} FORMAT \"{format}\"\n\n"))
        }
        6 => {
            let attribute =
                random.pick(&["LABEL", "COLUMN-LABEL", "HELP", "DESCRIPTION", "VALMSG"]);
            (
                "field text",
                format!("{update} {attribute} \"t{number}\"\n\n"),
            )
        }
        7 => (
            "field order",
            format!("{update} ORDER {}\n\n", 1 + number % 997),
        ),
        8 => {
            let attribute = random.pick(&["LABEL", "DESCRIPTION"]);
            (
                "table text",
                format!("UPDATE TABLE \"{table}\"\n  {attribute} \"t{number}\"\n\n"),
            )
        }
        9 => (
            "validation",
            format!("{update} VALEXP \"CAN-FIND(FIRST {other})\"\n  VALMSG \"v\"\n\n"),
        ),
        10 => {
            let event = random.pick(&["CREATE", "DELETE", "WRITE"]);
            (
                "trigger",
                format!(
                    "UPDATE TABLE \"{table}\"\n  TABLE-TRIGGER \"{event}\" NO-OVERRIDE PROCEDURE \"t{number}.p\" CRC \"?\"\n\n"
                ),
            )
        }
        11 => (
            "view-as",
            format!(
                "{update} VIEW-AS \"FILL-IN NATIVE SIZE {} BY 1\"\n\n",
                4 + number % 20
            ),
        ),
        12 => match random.below(2) {
            0 => (
                "drop field",
                format!("DROP FIELD \"{field}\" OF \"{table}\"\n\n"),
            ),
            _ => ("drop table", format!("DROP TABLE \"{table}\"\n\n")),
        },
        13 => match random.below(3) {
            2 => (
                "drop sequence",
                "DROP SEQUENCE \"next-order\"\n\n".to_string(),
            ),
            0 => {
                let name = random.pick(&NEW_SEQUENCES);
                (
                    "add sequence",
                    format!(
                        "ADD SEQUENCE \"{name}\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n"
                    ),
                )
            }
            _ => (
                "sequence",
                format!(
                    "UPDATE SEQUENCE \"next-order\"\n  INCREMENT {}\n\n",
                    2 + number % 50
                ),
            ),
        },
        14 => {
            let name = random.pick(&NEW_TABLES);
            match random.below(2) {
                0 => (
                    "rename table",
                    format!("RENAME TABLE \"{table}\" TO \"{name}\"\n\n"),
                ),
                _ => (
                    "rename field",
                    format!("RENAME FIELD \"{field}\" OF \"{table}\" TO \"{new_field}\"\n\n"),
                ),
            }
        }
        15 => (
            "drop index",
            "DROP INDEX \"order-date\" ON \"custorder\"\n\n".to_string(),
        ),
        16 => (
            "primary index",
            format!(
                "ADD INDEX \"p{number}\" ON \"{table}\"\n  AREA \"Schema Area\"\n  PRIMARY\n  INDEX-FIELD \"{field}\" DESCENDING\n\n"
            ),
        ),
        _ => {
            let attribute =
                random.pick(&["MANDATORY", "INITIAL \"1\"", "DECIMALS 3", "CASE-SENSITIVE"]);
            ("field rule", format!("{update} {attribute}\n\n"))
        }
    }
}

/// Edit `index` of `seed`: one to three directives on one database.
fn edit(corpus: &Corpus, seed: u64, index: usize) -> (usize, Vec<&'static str>, String) {
    let mut random = Random(seed ^ (index as u64).wrapping_mul(0xd6e8_feb8_6659_fd93));
    let count = [1, 1, 1, 2, 3][random.below(5)];
    let database = random.below(corpus.databases.len());
    let tables = corpus.databases[database].tables;
    let (kinds, texts): (Vec<_>, Vec<_>) = (0..count)
        .map(|place| directive(&mut random, tables, index * 10 + place))
        .unzip();
    (database, kinds, texts.concat())
}

/// The dump of a database: the definition of each table and sequence, and the
/// names that a unit can write.
struct Dump {
    text: String,
    tables: BTreeMap<String, String>,
    sequences: BTreeMap<String, String>,
    names: DatabaseNames,
    /// The time stamp of each table.
    stamps: Vec<i32>,
}

/// The name in the first pair of quotes after `keyword`.
fn quoted<'a>(line: &'a str, keyword: &str) -> Option<&'a str> {
    line.split_once(keyword)?
        .1
        .split_once('"')?
        .1
        .split('"')
        .next()
}

fn read_dump(text: &str) -> Dump {
    let body = text.split_once("\n.\nPSC\n").map_or(text, |(body, _)| body);
    let mut tables = BTreeMap::new();
    let mut sequences = BTreeMap::new();
    let mut fields: BTreeMap<String, TableNames> = BTreeMap::new();
    let mut sequence_names = Vec::new();
    for block in body.split("\n\n").filter(|block| !block.trim().is_empty()) {
        let head = block.trim_start().lines().next().unwrap();
        if let Some(name) = quoted(head, "ADD SEQUENCE ") {
            sequences.insert(name.to_ascii_lowercase(), block.to_string());
            sequence_names.push(name.to_string());
            continue;
        }
        let table = quoted(head, "ADD TABLE ")
            .or_else(|| quoted(head, " OF "))
            .or_else(|| quoted(head, " ON "))
            .unwrap_or_else(|| panic!("a block of no table: {block}"));
        let key = table.to_ascii_lowercase();
        *tables.entry(key.clone()).or_insert_with(String::new) += &format!("{block}\n\n");
        let names = fields.entry(key).or_default();
        names.name = table.to_string();
        if let Some(field) = quoted(head, "ADD FIELD ") {
            names.fields.push(field.to_string());
        }
        for line in block.lines().map(str::trim_start) {
            if let Some(value) = line
                .strip_prefix("VALEXP ")
                .or_else(|| line.strip_prefix("VIEW-AS "))
            {
                names.expressions.push(value.to_string());
            }
        }
    }
    Dump {
        text: body.to_string(),
        tables,
        sequences,
        names: DatabaseNames {
            tables: fields.into_values().collect(),
            sequences: sequence_names,
        },
        stamps: Vec::new(),
    }
}

/// What the r-code of a unit can depend on in the schemas.
#[derive(Debug, PartialEq)]
enum Part {
    Whole(WholeSchema, Vec<String>),
    Used(SchemaUse, Vec<String>),
}

/// The files of one unit, as a compile key reads them for the schema.
struct Unit {
    name: &'static str,
    /// The unit and each file that it reaches.
    closure: Vec<&'static str>,
    /// The files whose text `schema_use` reads, and the signature texts.
    texts: Vec<String>,
    /// The classes that are read by their signature, with that signature.
    signed: Vec<(&'static str, String)>,
}

impl Corpus {
    fn text(&self, file: &str) -> &'static str {
        let found = self.sources.iter().find(|(name, _)| *name == file);
        found.unwrap_or_else(|| panic!("no file {file}")).1
    }

    fn direct(&self, file: &str) -> &'static [&'static str] {
        let found = self.edges.iter().find(|(name, _)| *name == file);
        found.map_or(&[], |(_, next)| next)
    }

    fn signature_of(&self, class: &str) -> String {
        let root = PathBuf::from("/w");
        let mut memory = InMemoryFileSystem::new();
        for (name, text) in self.sources {
            memory.insert(root.join(name), *text);
        }
        let expanded = expand_source_tracking(
            FileId::new(0),
            Some(class),
            self.text(class),
            &memory,
            &[root],
            &PreprocessorConfig::default(),
            PreprocessMode::TrackBranches,
        )
        .expect("the corpus expands");
        let signature = signature(&ExpandedUnit::parse(Arc::new(expanded)));
        let signature = signature.unwrap_or_else(|why| panic!("{class}: no signature: {why:?}"));
        signature.text().to_owned()
    }

    /// The units, each with what `schema_use::sources` gives for the key that
    /// holds every class of the corpus by its signature.
    fn units(&self) -> Vec<Unit> {
        let id = |file: &str| {
            let found = self.sources.iter().position(|(name, _)| *name == file);
            found.unwrap_or_else(|| panic!("no file {file}")) as u32
        };
        let edges: Vec<Vec<u32>> = self
            .sources
            .iter()
            .map(|(name, _)| self.direct(name).iter().map(|next| id(next)).collect())
            .collect();
        let classes = self
            .sources
            .iter()
            .filter(|(name, _)| name.ends_with(".cls"))
            .map(|(name, _)| id(name))
            .collect();
        self.sources
            .iter()
            .map(|&(name, _)| name)
            .filter(|name| !name.ends_with(".i"))
            .map(|name| {
                let mut closure = BTreeSet::new();
                let mut stack = vec![name];
                while let Some(file) = stack.pop() {
                    for &next in self.direct(file) {
                        if closure.insert(next) {
                            stack.push(next);
                        }
                    }
                }
                let by_signature: Vec<u32> = closure
                    .iter()
                    .filter(|file| file.ends_with(".cls"))
                    .map(|file| id(file))
                    .collect();
                let found = sources(id(name), &by_signature, &classes, |file| {
                    &edges[file as usize]
                });
                let signed: Vec<(&'static str, String)> = found
                    .signatures
                    .iter()
                    .map(|&file| {
                        let (class, _) = self.sources[file as usize];
                        (class, self.signature_of(class))
                    })
                    .collect();
                let texts = found
                    .texts
                    .iter()
                    .map(|&file| self.sources[file as usize].1.to_string())
                    .chain(signed.iter().map(|(_, text)| text.clone()))
                    .collect();
                Unit {
                    name,
                    closure: closure.into_iter().collect(),
                    texts,
                    signed,
                }
            })
            .collect()
    }
}

fn part(dumps: &[Dump], unit: &Unit) -> Part {
    let databases: Vec<DatabaseNames> = dumps.iter().map(|dump| dump.names.clone()).collect();
    let names = SchemaNames::new(&databases).expect("ASCII names");
    let texts = unit.texts.iter().map(String::as_bytes);
    match schema_use(&names, texts) {
        Err(why) => Part::Whole(why, dumps.iter().map(|dump| dump.text.clone()).collect()),
        Ok(used) => {
            let definitions = used
                .tables
                .iter()
                .map(|(database, name)| dumps[*database].tables[name].clone())
                .chain(
                    used.sequences
                        .iter()
                        .map(|(database, name)| dumps[*database].sequences[name].clone()),
                )
                .collect();
            Part::Used(used, definitions)
        }
    }
}

/// One compiler session: its directory below the workspace and its database
/// directory where OpenEdge is.
struct Slot<'a> {
    scratch: &'a Scratch,
    corpus: &'a Corpus,
    units: &'a [Unit],
    name: String,
}

struct Build {
    rcode: BTreeMap<&'static str, Vec<u8>>,
    errors: BTreeMap<String, String>,
}

impl Slot<'_> {
    fn host(&self, file: &str) -> std::path::PathBuf {
        self.scratch.workspace.join(&self.name).join(file)
    }

    fn seen(&self) -> String {
        format!("{}/{}", self.scratch.worker_root, self.name)
    }

    fn write(&self, file: &str, text: &str) {
        let path = self.host(file);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    fn db(&self) -> String {
        format!("{}/{}", self.scratch.dir, self.name)
    }

    /// Runs the program `file` with `databases` connected.
    fn avm(&self, databases: &[Schema], file: &str, program: &str) -> String {
        self.write(file, program);
        let connections: String = databases
            .iter()
            .map(|schema| format!(" -db {}/{} -1", self.db(), schema.name))
            .collect();
        self.scratch.run(&format!(
            "cd {}\n{}/bin/_progres -b -q{connections} -p {}/{file} 2>&1 || true",
            self.seen(),
            self.scratch.dlc,
            self.seen()
        ))
    }

    /// Copies of the base databases with `delta` loaded into one of them, and
    /// their dumps. `None` when the delta does not load.
    fn load(&self, bases: &[String], delta: Option<(usize, &str)>) -> Option<Vec<Dump>> {
        let _ = fs::remove_dir_all(self.scratch.workspace.join(&self.name));
        for (file, text) in self.corpus.sources {
            self.write(&format!("src/{file}"), text);
        }
        let db = self.db();
        let copies: String = self
            .corpus
            .databases
            .iter()
            .zip(bases)
            .map(|(schema, base)| {
                format!(
                    "{}/bin/procopy {base} {} > /dev/null\n",
                    self.scratch.dlc, schema.name
                )
            })
            .collect();
        self.scratch
            .run(&format!("rm -rf {db}; mkdir -p {db}; cd {db}\n{copies}"));
        let seen = self.seen();
        let mut dumps = Vec::new();
        for (index, schema) in self.corpus.databases.iter().enumerate() {
            let name = schema.name;
            let load = match delta {
                Some((target, delta)) if target == index => {
                    let trailer = format!(".\nPSC\ncpstream=UTF-8\n.\n{:010}\n", delta.len());
                    self.write("delta.df", &format!("{delta}{trailer}"));
                    format!("RUN prodict/load_df.p (INPUT \"{seen}/delta.df\").\n")
                }
                _ => String::new(),
            };
            let output = self.avm(
                std::slice::from_ref(schema),
                "load.p",
                &format!(
                    "CREATE ALIAS DICTDB FOR DATABASE {name}.\n{load}RUN prodict/dump_df.p (INPUT \"ALL\", INPUT \"{seen}/{name}.df\", INPUT \"UTF-8\").\n\
                     FOR EACH {name}._File NO-LOCK WHERE {name}._File._Tbl-Type = \"T\": PUT UNFORMATTED \"STAMP|\" {name}._File._Last-change SKIP. END.\n\
                     PUT UNFORMATTED \"LOADED\" SKIP.\n"
                ),
            );
            let rejected = fs::read_dir(self.scratch.workspace.join(&self.name))
                .unwrap()
                .any(|entry| entry.unwrap().path().extension().is_some_and(|e| e == "e"));
            if rejected || !output.contains("LOADED") {
                return None;
            }
            let text = fs::read_to_string(self.host(&format!("{name}.df"))).unwrap();
            let mut dump = read_dump(&text);
            dump.stamps = output
                .lines()
                .filter_map(|line| line.strip_prefix("STAMP|")?.trim().parse().ok())
                .collect();
            assert!(!dump.stamps.is_empty(), "{output}");
            dumps.push(dump);
        }
        Some(dumps)
    }

    /// Compiles `units` in one AVM process into an empty or a kept `out`. The
    /// r-code has `stamps` blanked.
    fn compile(&self, units: &[&'static str], keep: bool, stamps: &[i32]) -> Build {
        let out = self.host("out");
        if !keep {
            let _ = fs::remove_dir_all(&out);
        }
        fs::create_dir_all(out.join("pkg")).unwrap();
        for unit in units {
            let _ = fs::remove_file(out.join(rcode_name(unit)));
        }
        let seen = self.seen();
        let alias = match self.corpus.alias {
            Some((alias, database)) => format!("CREATE ALIAS {alias} FOR DATABASE {database}.\n"),
            None => String::new(),
        };
        let compiles: String = units
            .iter()
            .map(|unit| {
                format!("COMPILE VALUE(\"{unit}\") SAVE INTO VALUE(\"{seen}/out\") NO-ERROR.\nIF COMPILER:ERROR THEN PUT UNFORMATTED \"FAILED|{unit}|\" COMPILER:GET-MESSAGE(1) SKIP.\n")
            })
            .collect();
        let printed = self.avm(
            self.corpus.databases,
            "compile.p",
            &format!("{alias}PROPATH = \"{seen}/out,{seen}/src,\" + PROPATH.\n{compiles}PUT UNFORMATTED \"COMPILED ALL\" SKIP.\n"),
        );
        assert!(printed.contains("COMPILED ALL"), "{printed}");
        let errors = printed
            .lines()
            .filter_map(|line| line.strip_prefix("FAILED|"))
            .filter_map(|line| line.split_once('|'))
            .map(|(unit, message)| (unit.to_string(), message.to_string()))
            .collect();
        let rcode = units
            .iter()
            .filter_map(|&unit| {
                let rcode = fs::read(out.join(rcode_name(unit))).ok()?;
                Some((unit, without_stamps(rcode, stamps)))
            })
            .collect();
        Build { rcode, errors }
    }

    /// Compiles `unit` with the signature text in place of each class of
    /// `failed`: the class that compiles again with the signature it had.
    fn compile_repaired(&self, unit: &Unit, failed: &[&str], stamps: &[i32]) -> Build {
        for (class, signature) in &unit.signed {
            if failed.contains(class) {
                self.write(&format!("src/{class}"), signature);
            }
        }
        let classes = self.units.iter().map(|other| other.name);
        let mut files: Vec<&'static str> =
            classes.filter(|name| unit.closure.contains(name)).collect();
        files.push(unit.name);
        let build = self.compile(&files, false, stamps);
        for class in failed {
            self.write(&format!("src/{class}"), self.corpus.text(class));
        }
        build
    }
}

/// R-code holds the time stamp of each table it reads. Two databases of one
/// `.df` do not share it, the schema identity leaves it out, and OpenEdge
/// checks the CRC of a table and not its stamp when it runs r-code.
fn without_stamps(mut rcode: Vec<u8>, stamps: &[i32]) -> Vec<u8> {
    for stamp in stamps {
        for order in [stamp.to_le_bytes(), stamp.to_be_bytes()] {
            let mut at = 0;
            while at + order.len() <= rcode.len() {
                if rcode[at..at + order.len()] == order {
                    rcode[at..at + order.len()].fill(0);
                }
                at += 1;
            }
        }
    }
    rcode
}

fn rcode_name(unit: &str) -> String {
    format!("{}.r", unit.rsplit_once('.').unwrap().0)
}

fn oracle(samples: &[Build], unit: &str) -> Oracle {
    let samples: Vec<&[u8]> = samples
        .iter()
        .map(|build| {
            let bytes = build.rcode.get(unit);
            bytes.unwrap_or_else(|| panic!("{unit}: {:?}", build.errors))
        })
        .map(Vec::as_slice)
        .collect();
    Oracle::new(&samples).expect("a comparable baseline")
}

/// The base schemas, the parts of the units and their r-code.
struct Base {
    /// The paths of the base databases where OpenEdge is, with no `.db`.
    databases: Vec<String>,
    parts: BTreeMap<&'static str, Part>,
    stamps: Vec<i32>,
    together: BTreeMap<&'static str, Oracle>,
    alone: BTreeMap<&'static str, Oracle>,
    dump: Vec<String>,
}

fn stamps_of(dumps: &[Dump]) -> Vec<i32> {
    dumps.iter().flat_map(|dump| dump.stamps.clone()).collect()
}

fn baseline(slot: &Slot, databases: &[String]) -> Base {
    let dumps = slot.load(databases, None).expect("the base schema dumps");
    for (dump, schema) in dumps.iter().zip(slot.corpus.databases) {
        let tables: Vec<_> = dump.tables.keys().map(String::as_str).collect();
        assert_eq!(tables.len(), schema.tables.len(), "{tables:?}");
    }
    let stamps = stamps_of(&dumps);
    let units: Vec<&str> = slot.units.iter().map(|unit| unit.name).collect();
    let compile = |units: &[&'static str], keep| slot.compile(units, keep, &stamps);
    let builds: Vec<Build> = (0..3).map(|_| compile(&units, false)).collect();
    let together = units
        .iter()
        .map(|&unit| (unit, oracle(&builds, unit)))
        .collect();
    let alone = units
        .iter()
        .map(|&unit| {
            let samples: Vec<Build> = (0..3).map(|_| compile(&[unit], true)).collect();
            (unit, oracle(&samples, unit))
        })
        .collect();
    Base {
        databases: databases.to_vec(),
        parts: slot
            .units
            .iter()
            .map(|unit| (unit.name, part(&dumps, unit)))
            .collect(),
        stamps,
        together,
        alone,
        dump: dumps.into_iter().map(|dump| dump.text).collect(),
    }
}

#[derive(Default)]
struct Tally {
    edits: usize,
    invalid: usize,
    unchanged_schema: usize,
    /// Pairs of an edit and a unit whose part did not change.
    kept: usize,
    kept_by_unit: BTreeMap<&'static str, usize>,
    /// Of the kept pairs, those where a class that the unit reads by its
    /// signature stopped compiling.
    repaired: usize,
    /// Pairs whose part changed, and those of them that the compiler sees.
    changed: usize,
    seen: usize,
    history: usize,
    kinds: BTreeMap<&'static str, usize>,
    counterexamples: Vec<String>,
}

struct Judged {
    unit: &'static str,
    kept: bool,
    answer: Option<Verdict>,
    history: bool,
    repaired: bool,
    message: String,
}

/// Loads edit `index` and judges every unit.
fn campaign_step(slot: &Slot, base: &Base, seed: u64, index: usize, tally: &Mutex<Tally>) {
    let (database, kinds, delta) = edit(slot.corpus, seed, index);
    let Some(dumps) = slot.load(&base.databases, Some((database, &delta))) else {
        tally.lock().unwrap().invalid += 1;
        return;
    };
    if dumps.iter().map(|dump| &dump.text).eq(base.dump.iter()) {
        tally.lock().unwrap().unchanged_schema += 1;
        return;
    }
    let units: Vec<&str> = slot.units.iter().map(|unit| unit.name).collect();
    // A stamp that the edit did not move is in the base r-code too.
    let stamps = [base.stamps.clone(), stamps_of(&dumps)].concat();
    let build = slot.compile(&units, false, &stamps);
    let mut judged = Vec::new();
    for unit in slot.units {
        let name = unit.name;
        let kept = part(&dumps, unit) == base.parts[name];
        let verdict = |build: &Build, oracles: &BTreeMap<&str, Oracle>| {
            let bytes = build.rcode.get(name);
            bytes.map(|bytes| oracles[name].verdict(bytes))
        };
        let mut answer = verdict(&build, &base.together);
        let (mut history, mut repaired) = (false, false);
        let failed: Vec<&str> = unit
            .signed
            .iter()
            .map(|(class, _)| *class)
            .filter(|class| build.errors.contains_key(*class))
            .collect();
        if kept && answer != Some(Verdict::Equal) {
            // The r-code of a unit can depend on what its process compiled
            // before, and a failed class takes its users with it.
            let again = match failed.is_empty() {
                true => slot.compile(&[name], true, &stamps),
                false => slot.compile_repaired(unit, &failed, &stamps),
            };
            answer = verdict(&again, &base.alone);
            if failed.is_empty() {
                history = answer == Some(Verdict::Equal);
            } else {
                if answer != Some(Verdict::Equal) {
                    answer = verdict(&again, &base.together);
                }
                repaired = answer == Some(Verdict::Equal);
            }
        }
        let message = build.errors.get(name).cloned().unwrap_or_default();
        judged.push(Judged {
            unit: name,
            kept,
            answer,
            history,
            repaired,
            message,
        });
    }
    let mut tally = tally.lock().unwrap();
    tally.edits += 1;
    for kind in kinds {
        *tally.kinds.entry(kind).or_default() += 1;
    }
    for judged in judged {
        let equal = judged.answer == Some(Verdict::Equal);
        tally.history += usize::from(judged.history);
        tally.repaired += usize::from(judged.repaired);
        if !judged.kept {
            tally.changed += 1;
            tally.seen += usize::from(!equal);
            continue;
        }
        tally.kept += 1;
        *tally.kept_by_unit.entry(judged.unit).or_default() += 1;
        if !equal {
            let database = slot.corpus.databases[database].name;
            tally.counterexamples.push(format!(
                "edit {index} of {database}, {}: {:?} {}\n{delta}",
                judged.unit, judged.answer, judged.message
            ));
        }
    }
    if tally.edits.is_multiple_of(100) {
        eprintln!("{} edits", tally.edits);
    }
}

fn number(name: &str, default: u64) -> u64 {
    std::env::var(name).map_or(default, |value| {
        value.parse().unwrap_or_else(|_| panic!("{name}={value}"))
    })
}

fn campaign(corpus: &Corpus) {
    let mut scratch = Scratch::new();
    let seed = number("OXABL_SCHEMA_SEED", 1);
    let edits = number("OXABL_SCHEMA_EDITS", 100) as usize;
    let slots = number("OXABL_SCHEMA_SLOTS", 2) as usize;
    // A database name has at most 32 characters.
    let run = std::process::id();
    let databases: Vec<String> = corpus
        .databases
        .iter()
        .map(|schema| {
            let base = format!("sb{}{run}", schema.name);
            scratch.create(&base);
            scratch.load(&base, &base_df(schema));
            // `load` sees no error that only the error file of the loader holds.
            scratch.run(&format!("! ls {}/*.e", scratch.db_dir(&base)));
            format!("{}/{base}", scratch.db_dir(&base))
        })
        .collect();
    let names: Vec<String> = (0..slots)
        .map(|n| format!("s{n}x{}{run}", corpus.databases.len()))
        .collect();
    // The drop of `scratch` removes the databases of the slots too.
    scratch.made.extend(names.iter().cloned());
    let scratch = &scratch;
    let units = corpus.units();

    let next = AtomicUsize::new(0);
    let tally = Mutex::new(Tally::default());
    let limit = edits * 3 + 100;
    std::thread::scope(|scope| {
        for name in &names {
            let (next, tally, databases, units) = (&next, &tally, &databases, &units);
            scope.spawn(move || {
                let slot = Slot {
                    scratch,
                    corpus,
                    units,
                    name: name.clone(),
                };
                let base = baseline(&slot, databases);
                if name.starts_with("s0") {
                    for (unit, part) in &base.parts {
                        match part {
                            Part::Whole(why, _) => eprintln!("PART {unit}: whole, {why:?}"),
                            Part::Used(used, _) => {
                                eprintln!("PART {unit}: {:?} {:?}", used.tables, used.sequences)
                            }
                        }
                    }
                }
                loop {
                    let index = next.fetch_add(1, Ordering::Relaxed);
                    {
                        let tally = tally.lock().unwrap();
                        if tally.edits >= edits
                            || tally.counterexamples.len() >= 5
                            || index >= limit
                        {
                            break;
                        }
                    }
                    campaign_step(&slot, &base, seed, index, tally);
                }
                let _ = fs::remove_dir_all(scratch.workspace.join(name));
            });
        }
    });

    let tally = tally.into_inner().unwrap();
    eprintln!(
        "EVIDENCE schema seed {seed}, {} database(s), {} units: {} edits load and change the schema, {} do not load, {} change nothing; {} unit answers keep the used part ({} of them with a failed class that its signature repairs), {} change it ({} of them change the r-code or the compile), {} differences from the compile history alone, {} counterexamples",
        corpus.databases.len(),
        units.len(),
        tally.edits,
        tally.invalid,
        tally.unchanged_schema,
        tally.kept,
        tally.repaired,
        tally.changed,
        tally.seen,
        tally.history,
        tally.counterexamples.len()
    );
    eprintln!("EVIDENCE directives: {:?}", tally.kinds);
    eprintln!("EVIDENCE kept by unit: {:?}", tally.kept_by_unit);
    assert!(
        tally.counterexamples.is_empty(),
        "counterexamples:\n{}",
        tally.counterexamples.join("\n")
    );
    assert!(tally.edits >= edits, "only {} edits", tally.edits);
    assert!(tally.seen > 0 && tally.kept > 0);
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_schema_edit_outside_the_used_part_keeps_the_rcode() {
    campaign(&ONE_DATABASE);
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_schema_edit_outside_the_used_part_of_two_databases_keeps_the_rcode() {
    campaign(&TWO_DATABASES);
}
