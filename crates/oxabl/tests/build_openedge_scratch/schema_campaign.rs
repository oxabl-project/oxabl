//! The mutation campaign of the schema that a unit uses
//! (`oxabl::build::schema_use`): whenever an edit of the schema leaves that
//! part of the dump as it was, a compile of the unit gives r-code equal to the
//! r-code before the edit (`common::openedge::oracle`).
//!
//! Each edit is a delta `.df` of up to three directives, loaded into a copy of
//! the base database. The part of a unit is the dumped definition of each table
//! and sequence that its words can name, and the words that are ambiguous. A
//! unit that needs the whole schema has the whole dump as its part.
//!
//! `OXABL_SCHEMA_EDITS` is the number of edits that must load and change the
//! schema (100; the proof in `compile-key.md` ran 3000), `OXABL_SCHEMA_SEED`
//! chooses them (1) and `OXABL_SCHEMA_SLOTS` is the number of compiler sessions
//! at once (2).

use std::collections::BTreeMap;
use std::fs;
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

use oxabl::build::schema_use::{
    DatabaseNames, SchemaNames, SchemaUse, TableNames, WholeSchema, schema_use,
};

use crate::Scratch;
use crate::common::openedge::oracle::{Oracle, Verdict};

/// The files of the corpus. A unit is a `.p` or `.cls`.
const SOURCES: [(&str, &str); 28] = [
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
        "&SCOPED-DEFINE t carrier\nFOR EACH {&t}: DISPLAY {&t}. END.\n",
    ),
    ("argument.p", "{inc/show.i &tbl=warehouse}\n"),
    ("inc/show.i", "FOR EACH {&tbl}: DISPLAY {&tbl}. END.\n"),
    (
        "joined.p",
        "&SCOPED-DEFINE x ware\nFOR EACH {&x}house: DISPLAY wh-name. END.\n",
    ),
    (
        "tilde.p",
        "FOR EACH ware~house: DISPLAY warehouse.wh-code. END.\n",
    ),
    (
        "branch.p",
        "&IF FALSE &THEN\nFOR EACH carrier: END.\n&ELSE\nFOR EACH region: DISPLAY region.descr. END.\n&ENDIF\n",
    ),
    (
        "plain.p",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO. i = 1. DISPLAY i.\n",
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
    (
        "pkg/Holder.cls",
        "CLASS pkg.Holder:\n  DEFINE PROTECTED TEMP-TABLE tc LIKE carrier.\n  METHOD PUBLIC VOID Fill(): CREATE tc. END METHOD.\nEND CLASS.\n",
    ),
    (
        "pkg/Sub.cls",
        "CLASS pkg.Sub INHERITS pkg.Holder:\n  METHOD PUBLIC CHARACTER First(): FIND FIRST tc NO-ERROR. RETURN tc.cname. END METHOD.\nEND CLASS.\n",
    ),
    (
        "use-holder.p",
        "DEFINE VARIABLE o AS pkg.Holder NO-UNDO. o = NEW pkg.Holder(). o:Fill().\n",
    ),
];

/// The units with the other files of their closure, classes before users.
const UNITS: [(&str, &[&str]); 27] = [
    ("pkg/Holder.cls", &[]),
    ("pkg/Sub.cls", &["pkg/Holder.cls"]),
    ("full.p", &[]),
    ("abbrev.p", &[]),
    ("update.p", &[]),
    ("delete.p", &[]),
    ("like-field.p", &[]),
    ("like-table.p", &[]),
    ("seq.p", &[]),
    ("pp-name.p", &[]),
    ("argument.p", &["inc/show.i"]),
    ("joined.p", &[]),
    ("tilde.p", &[]),
    ("branch.p", &[]),
    ("plain.p", &[]),
    ("buffer.p", &[]),
    ("query.p", &[]),
    ("canfind.p", &[]),
    ("index.p", &[]),
    ("frame.p", &[]),
    ("names.p", &[]),
    ("qualified.p", &[]),
    ("join.p", &[]),
    ("copy.p", &[]),
    ("browse.p", &[]),
    ("chain.p", &[]),
    ("use-holder.p", &["pkg/Holder.cls"]),
];

/// A table of the base schema: its name and its fields with their types. The
/// first field has the primary index.
type Table = (&'static str, &'static [(&'static str, &'static str)]);

const TABLES: [Table; 9] = [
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
];

/// Names for new tables: most are a word or an abbreviation of the corpus, or
/// make one ambiguous.
const NEW_TABLES: [&str; 27] = [
    "c",
    "cu",
    "cust",
    "customers",
    "custorders",
    "custom",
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
];
const NEW_FIELDS: [&str; 22] = [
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
];
const NEW_SEQUENCES: [&str; 5] = ["next-item", "next-order2", "next-ord", "warehouse", "i"];
const TYPES: [&str; 4] = ["integer", "character", "decimal", "date"];

fn base_df() -> String {
    let mut df = String::new();
    for (table, fields) in TABLES {
        df += &table_df(table, fields);
    }
    df += "ADD SEQUENCE \"next-order\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n";
    df += "UPDATE FIELD \"region\" OF \"customer\"\n  VALEXP \"CAN-FIND(FIRST region WHERE region.code = customer.region)\"\n  VALMSG \"no such region\"\n\n";
    df += "UPDATE TABLE \"customer\"\n  VALEXP \"NOT CAN-FIND(FIRST custorder WHERE custorder.cust-num = customer.cust-num)\"\n  VALMSG \"has orders\"\n\n";
    df += "UPDATE FIELD \"code\" OF \"region\"\n  VALEXP \"CAN-FIND(FIRST carrier)\"\n  VALMSG \"no carrier\"\n\n";
    df += "ADD INDEX \"order-date\" ON \"custorder\"\n  AREA \"Schema Area\"\n  INDEX-FIELD \"order-date\" ASCENDING\n\n";
    df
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

/// One directive of a delta, and its kind for the report.
fn directive(random: &mut Random, number: usize) -> (&'static str, String) {
    let &(table, fields) = random.pick(&TABLES);
    let &(field, data_type) = random.pick(fields);
    let other = random.pick(&TABLES).0;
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
        13 => match random.below(2) {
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

/// Edit `index` of `seed`: one to three directives.
fn edit(seed: u64, index: usize) -> (Vec<&'static str>, String) {
    let mut random = Random(seed ^ (index as u64).wrapping_mul(0xd6e8_feb8_6659_fd93));
    let count = [1, 1, 1, 2, 3][random.below(5)];
    let (kinds, texts): (Vec<_>, Vec<_>) = (0..count)
        .map(|place| directive(&mut random, index * 10 + place))
        .unzip();
    (kinds, texts.concat())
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

/// What the r-code of a unit can depend on in a schema.
#[derive(Debug, PartialEq)]
enum Part {
    Whole(WholeSchema, String),
    Used(SchemaUse, Vec<String>),
}

fn part(dump: &Dump, unit: &str, closure: &[&str]) -> Part {
    let texts = SOURCES
        .iter()
        .filter(|(name, _)| *name == unit || closure.contains(name))
        .map(|(_, text)| text.as_bytes());
    let names = SchemaNames::new(std::slice::from_ref(&dump.names)).expect("ASCII names");
    match schema_use(&names, texts) {
        Err(why) => Part::Whole(why, dump.text.clone()),
        Ok(used) => {
            let definitions = used
                .tables
                .iter()
                .map(|(_, name)| dump.tables[name].clone())
                .chain(
                    used.sequences
                        .iter()
                        .map(|(_, name)| dump.sequences[name].clone()),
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

    /// Runs the program `file` on the database of this slot.
    fn avm(&self, file: &str, program: &str) -> String {
        self.write(file, program);
        self.scratch.run(&format!(
            "cd {}\n{}/bin/_progres -b -q -db {}/d -1 -p {}/{file} 2>&1 || true",
            self.seen(),
            self.scratch.dlc,
            self.db(),
            self.seen()
        ))
    }

    /// A copy of the base database with `delta` loaded, and its dump. `None`
    /// when the delta does not load.
    fn load(&self, base: &str, delta: &str) -> Option<Dump> {
        let _ = fs::remove_dir_all(self.scratch.workspace.join(&self.name));
        for (file, text) in SOURCES {
            self.write(&format!("src/{file}"), text);
        }
        let trailer = format!(".\nPSC\ncpstream=UTF-8\n.\n{:010}\n", delta.len());
        self.write("delta.df", &format!("{delta}{trailer}"));
        let db = self.db();
        self.scratch.run(&format!(
            "rm -rf {db}; mkdir -p {db}; cd {db}; {}/bin/procopy {base} d > /dev/null",
            self.scratch.dlc
        ));
        let seen = self.seen();
        let load = match delta.is_empty() {
            true => String::new(),
            false => format!("RUN prodict/load_df.p (INPUT \"{seen}/delta.df\").\n"),
        };
        let output = self.avm(
            "load.p",
            &format!(
                "CREATE ALIAS DICTDB FOR DATABASE d.\n{load}RUN prodict/dump_df.p (INPUT \"ALL\", INPUT \"{seen}/after.df\", INPUT \"UTF-8\").\n\
                 FOR EACH d._File NO-LOCK WHERE d._File._Tbl-Type = \"T\": PUT UNFORMATTED \"STAMP|\" d._File._Last-change SKIP. END.\n\
                 PUT UNFORMATTED \"LOADED\" SKIP.\n"
            ),
        );
        let rejected = fs::read_dir(self.scratch.workspace.join(&self.name))
            .unwrap()
            .any(|entry| entry.unwrap().path().extension().is_some_and(|e| e == "e"));
        if rejected || !output.contains("LOADED") {
            return None;
        }
        let mut dump = read_dump(&fs::read_to_string(self.host("after.df")).unwrap());
        dump.stamps = output
            .lines()
            .filter_map(|line| line.strip_prefix("STAMP|")?.trim().parse().ok())
            .collect();
        assert!(!dump.stamps.is_empty(), "{output}");
        Some(dump)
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
        let compiles: String = units
            .iter()
            .map(|unit| {
                format!("COMPILE VALUE(\"{unit}\") SAVE INTO VALUE(\"{seen}/out\") NO-ERROR.\nIF COMPILER:ERROR THEN PUT UNFORMATTED \"FAILED|{unit}|\" COMPILER:GET-MESSAGE(1) SKIP.\n")
            })
            .collect();
        let printed = self.avm(
            "compile.p",
            &format!("PROPATH = \"{seen}/out,{seen}/src,\" + PROPATH.\n{compiles}PUT UNFORMATTED \"COMPILED ALL\" SKIP.\n"),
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

/// The base schema, its parts and its r-code.
struct Base {
    /// The path of the base database where OpenEdge is, with no `.db`.
    db: String,
    parts: BTreeMap<&'static str, Part>,
    stamps: Vec<i32>,
    together: BTreeMap<&'static str, Oracle>,
    alone: BTreeMap<&'static str, Oracle>,
    dump: String,
}

fn baseline(slot: &Slot, base: &str) -> Base {
    let dump = slot.load(base, "").expect("the base schema dumps");
    let tables: Vec<_> = dump.tables.keys().map(String::as_str).collect();
    assert_eq!(tables.len(), TABLES.len(), "{tables:?}");
    let units: Vec<&str> = UNITS.iter().map(|&(unit, _)| unit).collect();
    let compile = |units: &[&'static str], keep| slot.compile(units, keep, &dump.stamps);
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
        db: base.to_string(),
        parts: UNITS
            .iter()
            .map(|&(unit, closure)| (unit, part(&dump, unit, closure)))
            .collect(),
        stamps: dump.stamps,
        together,
        alone,
        dump: dump.text,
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
    /// Pairs whose part changed, and those of them that the compiler sees.
    changed: usize,
    seen: usize,
    history: usize,
    kinds: BTreeMap<&'static str, usize>,
    counterexamples: Vec<String>,
}

/// Loads edit `index` and judges every unit. `false` when it does not load.
fn campaign_step(slot: &Slot, base: &Base, seed: u64, index: usize, tally: &Mutex<Tally>) {
    let (kinds, delta) = edit(seed, index);
    let Some(dump) = slot.load(&base.db, &delta) else {
        tally.lock().unwrap().invalid += 1;
        return;
    };
    if dump.text == base.dump {
        tally.lock().unwrap().unchanged_schema += 1;
        return;
    }
    let units: Vec<&str> = UNITS.iter().map(|&(unit, _)| unit).collect();
    // A stamp that the edit did not move is in the base r-code too.
    let stamps = [base.stamps.as_slice(), &dump.stamps].concat();
    let build = slot.compile(&units, false, &stamps);
    let mut judged = Vec::new();
    for (unit, closure) in UNITS {
        let kept = part(&dump, unit, closure) == base.parts[unit];
        let mut answer = build
            .rcode
            .get(unit)
            .map(|bytes| base.together[unit].verdict(bytes));
        let mut history = false;
        // The r-code of a unit can depend on what its process compiled before.
        if kept && answer.as_ref().is_some_and(|v| *v != Verdict::Equal) {
            let alone = slot.compile(&[unit], true, &stamps);
            answer = alone.rcode.get(unit).map(|b| base.alone[unit].verdict(b));
            history = answer == Some(Verdict::Equal);
        }
        let message = build.errors.get(unit).cloned().unwrap_or_default();
        judged.push((unit, kept, answer, history, message));
    }
    let mut tally = tally.lock().unwrap();
    tally.edits += 1;
    for kind in kinds {
        *tally.kinds.entry(kind).or_default() += 1;
    }
    for (unit, kept, answer, history, message) in judged {
        let equal = answer == Some(Verdict::Equal);
        tally.history += usize::from(history);
        if !kept {
            tally.changed += 1;
            tally.seen += usize::from(!equal);
            continue;
        }
        tally.kept += 1;
        *tally.kept_by_unit.entry(unit).or_default() += 1;
        if !equal {
            tally.counterexamples.push(format!(
                "edit {index}, {unit}: {answer:?} {message}\n{delta}"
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

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_schema_edit_outside_the_used_part_keeps_the_rcode() {
    let mut scratch = Scratch::new();
    let seed = number("OXABL_SCHEMA_SEED", 1);
    let edits = number("OXABL_SCHEMA_EDITS", 100) as usize;
    let slots = number("OXABL_SCHEMA_SLOTS", 2) as usize;
    // A database name has at most 32 characters.
    let run = std::process::id();
    let base = format!("sb{run}");
    scratch.create(&base);
    scratch.load(&base, &base_df());
    // `load` sees no error that only the error file of the loader holds.
    scratch.run(&format!("! ls {}/*.e", scratch.db_dir(&base)));
    let names: Vec<String> = (0..slots).map(|n| format!("s{n}x{run}")).collect();
    // The drop of `scratch` removes the databases of the slots too.
    scratch.made.extend(names.iter().cloned());
    let base_db = format!("{}/{base}", scratch.db_dir(&base));
    let scratch = &scratch;

    let next = AtomicUsize::new(0);
    let tally = Mutex::new(Tally::default());
    let limit = edits * 3 + 100;
    std::thread::scope(|scope| {
        for name in &names {
            let (next, tally, base_db) = (&next, &tally, &base_db);
            scope.spawn(move || {
                let slot = Slot {
                    scratch,
                    name: name.clone(),
                };
                let base = baseline(&slot, base_db);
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
        "EVIDENCE schema seed {seed}: {} edits load and change the schema, {} do not load, {} change nothing; {} unit answers keep the used part, {} change it ({} of them change the r-code or the compile), {} differences from the compile history alone, {} counterexamples",
        tally.edits,
        tally.invalid,
        tally.unchanged_schema,
        tally.kept,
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
