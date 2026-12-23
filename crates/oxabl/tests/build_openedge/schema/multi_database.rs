//! Several databases on a real AVM: what the compiler does with each program of
//! `multi_database.cases`, against what oxabl says about it.
//!
//! For each variant the test makes the scratch databases with the two
//! `OXABL_OPENEDGE_SCRATCH_*` commands (see `schema/mod.rs`), loads one `.df`
//! file into each, and compiles every program of the variant in one session per
//! connection order, so a case costs one compile. The same `.df` files are the
//! schema of the project that oxabl reads. A case fails when the compiler does
//! not do what the case says, when oxabl reports a finding on a program that
//! compiles or another table than the compiler's `XREF`, or when the certainty
//! of oxabl changed. `docs/design/multi-database.md`, "What the compiler does",
//! holds the facts.
//!
//! The test needs the two `OXABL_OPENEDGE_SCRATCH_*` commands, a worker
//! command that accepts `-db <path> -1` after its own arguments, and
//! `OXABL_OPENEDGE_WORKSPACE` and `_WORKER_ROOT`. It does not use the
//! databases of `OXABL_OPENEDGE_COMMAND`.
//!
//! `OXABL_OPENEDGE_MULTI_CASES` names another case file, to ask the compiler
//! about new programs.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use serde_json::Value;

use super::workers::json_list;
use crate::common::openedge::{Target, unique_name};
use crate::common::parity::isolated;
use crate::setup;

const CASES: &str = "tests/build_openedge/schema/multi_database.cases";

#[derive(Clone)]
struct Table {
    name: String,
    /// Each field, and whether it has a unique primary index.
    fields: Vec<(String, bool)>,
}

#[derive(Clone)]
pub(super) struct Database {
    pub(super) name: String,
    tables: Vec<Table>,
    sequences: Vec<String>,
}

#[derive(Default)]
pub(super) struct Variant {
    pub(super) databases: Vec<Database>,
    /// The aliases that the session creates before it compiles.
    pub(super) session: Vec<(String, String)>,
    /// The aliases that the configuration of the project declares.
    declare: Vec<(String, String)>,
    files: Vec<(String, String)>,
}

/// What a case says of one connection order.
#[derive(Clone)]
enum Expect {
    /// Compiles; `certain` says that oxabl names one table for every use.
    Compiles { certain: bool },
    /// The first error message of the compiler; `silent` says that oxabl has
    /// no answer where it could report the name.
    Refused { number: u32, silent: bool },
    /// Compiles, runs and writes this.
    Runs(String),
}

struct Case {
    name: String,
    variant: String,
    /// The databases in the order of the variant, then reversed.
    expect: [Expect; 2],
    program: String,
}

impl Case {
    fn is_class(&self) -> bool {
        self.program.contains("{C}")
    }
}

#[derive(Default)]
pub(super) struct Suite {
    databases: BTreeMap<String, Database>,
    pub(super) variants: BTreeMap<String, Variant>,
    cases: Vec<Case>,
}

pub(super) fn words(text: &str) -> (&str, &str) {
    let text = text.trim_start();
    match text.split_once(char::is_whitespace) {
        Some((word, rest)) => (word, rest.trim_start()),
        None => (text, ""),
    }
}

/// `name(a,b!)` as a table.
fn table(spec: &str) -> Table {
    let (name, fields) = spec
        .strip_suffix(')')
        .and_then(|spec| spec.split_once('('))
        .unwrap_or_else(|| panic!("a table is `name(field,...)`, not {spec:?}"));
    Table {
        name: name.into(),
        fields: fields
            .split(',')
            .map(|field| match field.strip_suffix('!') {
                Some(field) => (field.into(), true),
                None => (field.into(), false),
            })
            .collect(),
    }
}

fn add(database: &mut Database, spec: &str) {
    match spec.strip_prefix("seq:") {
        Some(name) => database.sequences.push(name.into()),
        None => database.tables.push(table(spec)),
    }
}

fn pair(spec: &str) -> (String, String) {
    let (alias, database) = spec.split_once('=').expect("an alias is `alias=database`");
    (alias.into(), database.into())
}

fn expect(token: &str) -> Expect {
    if let Some(output) = token.strip_prefix("run:") {
        return Expect::Runs(output.into());
    }
    let (token, unsure) = match token.strip_suffix('~') {
        Some(token) => (token, true),
        None => (token, false),
    };
    match token {
        "ok" => Expect::Compiles { certain: !unsure },
        number => Expect::Refused {
            number: number
                .parse()
                .unwrap_or_else(|_| panic!("not an expectation: {number:?}")),
            silent: unsure,
        },
    }
}

impl Suite {
    fn read(path: &Path) -> Suite {
        let text =
            fs::read_to_string(path).unwrap_or_else(|error| panic!("{}: {error}", path.display()));
        let mut found = Suite::default();
        let mut names = BTreeSet::new();
        for line in text.lines() {
            let (first, rest) = words(line);
            if !found.declare(first, rest) {
                assert!(names.insert(first.to_string()), "two cases named {first}");
                found.case(first, rest);
            }
        }
        assert!(!found.cases.is_empty(), "no case in {}", path.display());
        found
    }

    /// Takes a line that is no case.
    pub(super) fn declare(&mut self, first: &str, rest: &str) -> bool {
        match first {
            "" => {}
            first if first.starts_with('#') => {}
            "db" => self.database(rest),
            "variant" => self.variant(rest),
            "file" => {
                let (variant, rest) = words(rest);
                let (name, content) = words(rest);
                let variant = self.variants.get_mut(variant).expect("a variant");
                variant.files.push((name.into(), content.into()));
            }
            _ => return false,
        }
        true
    }

    fn database(&mut self, line: &str) {
        let (name, specs) = words(line);
        let mut database = Database {
            name: name.into(),
            tables: Vec::new(),
            sequences: Vec::new(),
        };
        specs
            .split_whitespace()
            .for_each(|spec| add(&mut database, spec));
        self.databases.insert(name.into(), database);
    }

    fn variant(&mut self, line: &str) {
        let (name, specs) = words(line);
        let mut variant = Variant::default();
        for spec in specs.split_whitespace() {
            if let Some(alias) = spec.strip_prefix("session:") {
                variant.session.push(pair(alias));
            } else if let Some(alias) = spec.strip_prefix("declare:") {
                variant.declare.push(pair(alias));
            } else if let Some(added) = spec.strip_prefix('+') {
                add(variant.databases.last_mut().expect("a database"), added);
            } else if let Some(dropped) = spec.strip_prefix('-') {
                let database = variant.databases.last_mut().expect("a database");
                database.tables.retain(|table| table.name != dropped);
                database
                    .sequences
                    .retain(|name| dropped.strip_prefix("seq:") != Some(name));
            } else {
                variant.databases.push(self.databases[spec].clone());
            }
        }
        self.variants.insert(name.into(), variant);
    }

    fn case(&mut self, name: &str, line: &str) {
        let (variant, rest) = words(line);
        let (tokens, program) = words(rest);
        assert!(self.variants.contains_key(variant), "{name}: {variant}?");
        let (first, second) = tokens.split_once('|').unwrap_or((tokens, tokens));
        self.cases.push(Case {
            name: name.into(),
            variant: variant.into(),
            expect: [expect(first), expect(second)],
            program: program.into(),
        });
    }
}

/// One statement on each line, so that `XREF` and oxabl name a line.
pub(super) fn lines_of(program: &str) -> String {
    let mut out = String::with_capacity(program.len() + 32);
    let mut quoted = false;
    let mut chars = program.chars().peekable();
    while let Some(c) = chars.next() {
        out.push(c);
        quoted ^= c == '"';
        if !quoted && matches!(c, '.' | ':') && chars.peek() == Some(&' ') {
            chars.next();
            out.push('\n');
        }
    }
    out.push('\n');
    out
}

/// The `.df` file that makes the database.
fn df(database: &Database) -> String {
    let mut text = String::new();
    for table in &database.tables {
        let name = &table.name;
        text.push_str(&format!(
            "ADD TABLE \"{name}\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"{name}\"\n\n"
        ));
        for (at, (field, _)) in table.fields.iter().enumerate() {
            text.push_str(&format!(
                "ADD FIELD \"{field}\" OF \"{name}\" AS integer\n  FORMAT \">9\"\n  INITIAL \"0\"\n  POSITION {}\n  ORDER {}\n\n",
                at + 2,
                (at + 1) * 10
            ));
        }
        for (field, _) in table.fields.iter().filter(|(_, unique)| *unique) {
            text.push_str(&format!(
                "ADD INDEX \"{field}\" ON \"{name}\"\n  AREA \"Schema Area\"\n  UNIQUE\n  PRIMARY\n  INDEX-FIELD \"{field}\" ASCENDING\n\n"
            ));
        }
    }
    for sequence in &database.sequences {
        text.push_str(&format!(
            "ADD SEQUENCE \"{sequence}\"\n  INITIAL 0\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n"
        ));
    }
    text
}

/// A directory that the host and the worker both see.
#[derive(Clone)]
pub(super) struct Shared {
    pub(super) host: PathBuf,
    pub(super) worker: String,
}

impl Shared {
    pub(super) fn join(&self, name: &str) -> Shared {
        let shared = Shared {
            host: self.host.join(name),
            worker: format!("{}/{name}", self.worker),
        };
        fs::create_dir_all(&shared.host).unwrap();
        shared
    }

    pub(super) fn write(&self, name: &str, text: &str) {
        fs::write(self.host.join(name), text).unwrap();
    }

    pub(super) fn read(&self, name: &str) -> String {
        fs::read_to_string(self.host.join(name)).unwrap_or_default()
    }
}

pub(super) struct Root(pub(super) Shared);

impl Drop for Root {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0.host);
    }
}

pub(super) struct Avm {
    create: Vec<String>,
    command: Vec<String>,
}

impl Avm {
    /// Runs `program` of `dir` in one session that connects `databases`.
    pub(super) fn run(&self, dir: &Shared, databases: &[String], program: &str) {
        let (first, others) = databases.split_first().expect("a database");
        let argv: Vec<String> = self
            .command
            .iter()
            .map(|arg| {
                arg.replace("{db}", first)
                    .replace("{root}", &dir.worker)
                    .replace("{program}", program)
            })
            .collect();
        let mut command = Command::new(&argv[0]);
        command.args(&argv[1..]).current_dir(&dir.host);
        for database in others {
            command.args(["-db", database, "-1"]);
        }
        let output = command.output().expect("the worker command starts");
        assert!(
            output.status.success(),
            "{program}: {}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }

    /// A new database at `path` that holds what `database` declares.
    pub(super) fn make(&self, dir: &Shared, database: &Database) -> String {
        let path = format!("{}/{}", dir.worker, database.name);
        let argv: Vec<String> = self
            .create
            .iter()
            .map(|arg| arg.replace("{db}", &path))
            .collect();
        let status = Command::new(&argv[0]).args(&argv[1..]).status();
        assert!(status.is_ok_and(|status| status.success()), "create {path}");
        let name = &database.name;
        dir.write(&format!("{name}.df"), &df(database));
        dir.write(
            "load.p",
            &format!(
                "RUN prodict/load_df.p (INPUT \"{}/{name}.df\").\nQUIT.\n",
                dir.worker
            ),
        );
        self.run(dir, std::slice::from_ref(&path), "load.p");
        let errors = dir.read(&format!("{name}.e"));
        assert!(errors.is_empty(), "{name} did not load:\n{errors}");
        path
    }
}

/// Compiles the files of `cases.lst`, and runs those that `run.lst` names.
pub(super) const DRIVER: &str = r#"DEFINE VARIABLE cFile AS CHARACTER NO-UNDO.
DEFINE VARIABLE cNumbers AS CHARACTER NO-UNDO.
DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
DEFINE VARIABLE i AS INTEGER NO-UNDO.
DEFINE STREAM sIn.
DEFINE STREAM sOut.
{ALIASES}INPUT STREAM sIn FROM "cases.lst".
OUTPUT STREAM sOut TO "results.txt".
REPEAT:
    IMPORT STREAM sIn UNFORMATTED cFile.
    DO ON ERROR UNDO, LEAVE ON STOP UNDO, LEAVE:
        COMPILE VALUE(cFile) XREF VALUE(cFile + ".xref") NO-ERROR.
        ASSIGN cNumbers = "" cText = "".
        IF COMPILER:ERROR THEN
            ASSIGN cText = REPLACE(REPLACE(COMPILER:GET-MESSAGE(1), CHR(10), " "), "|", " ").
        IF COMPILER:ERROR THEN
            DO i = 1 TO COMPILER:NUM-MESSAGES:
                cNumbers = cNumbers + STRING(COMPILER:GET-NUMBER(i)) + ",".
            END.
        PUT STREAM sOut UNFORMATTED cFile "|" cNumbers "|" cText SKIP.
        IF cNumbers = "" AND SEARCH(cFile + ".run") <> ? THEN DO:
            OUTPUT TO VALUE(cFile + ".out").
            RUN VALUE(cFile) NO-ERROR.
            OUTPUT CLOSE.
        END.
    END.
END.
INPUT STREAM sIn CLOSE.
OUTPUT STREAM sOut CLOSE.
QUIT.
"#;

/// The `database.table` of each reference of an `XREF`, by line. The compiler
/// writes the name that the code uses, so `aliases` gives the database of
/// `dictdb` and of each alias of the session.
fn xref_tables(text: &str, aliases: &BTreeMap<String, String>) -> BTreeMap<u32, BTreeSet<String>> {
    let mut found: BTreeMap<u32, BTreeSet<String>> = BTreeMap::new();
    for row in oxabl_effects::xref::parse(text) {
        let kind = row.kind.as_str();
        if !matches!(
            kind,
            "SEARCH" | "ACCESS" | "CREATE" | "DELETE" | "UPDATE" | "REFERENCE" | "SORT-ACCESS"
        ) {
            continue;
        }
        let name = row.details.first().map(|name| name.to_ascii_lowercase());
        if let Some((database, table)) = name.as_deref().and_then(|name| name.split_once('.')) {
            let database = aliases.get(database).map_or(database, String::as_str);
            found
                .entry(row.line)
                .or_default()
                .insert(format!("{database}.{table}"));
        }
    }
    found
}

/// What one compile of one case said.
pub(super) struct Compiled {
    /// The messages of the errors; empty when the program compiles.
    pub(super) numbers: Vec<u32>,
    /// The text of the first error message.
    pub(super) message: String,
    pub(super) xref: BTreeMap<u32, BTreeSet<String>>,
    pub(super) output: String,
}

/// What `results`, the list of the driver, says about `file` of `dir`.
pub(super) fn compiled(
    dir: &Shared,
    results: &str,
    file: &str,
    aliases: &BTreeMap<String, String>,
) -> Option<Compiled> {
    let said = results
        .lines()
        .find_map(|line| line.trim_end().strip_prefix(file)?.strip_prefix('|'))?;
    let (said, message) = said.split_once('|').unwrap_or((said, ""));
    Some(Compiled {
        numbers: said.split(',').filter_map(|n| n.parse().ok()).collect(),
        message: message.trim().to_string(),
        xref: xref_tables(&dir.read(&format!("{file}.xref")), aliases),
        output: dir.read(&format!("{file}.out")).trim().to_string(),
    })
}

/// The project of one connection order, which oxabl reads.
pub(super) struct Project<'a> {
    pub(super) dir: &'a Shared,
    pub(super) home: &'a Path,
}

impl Project<'_> {
    pub(super) fn configure(&self, variant: &Variant, databases: &[&Database]) {
        let names: Vec<String> = databases
            .iter()
            .map(|database| format!("{:?}", database.name))
            .collect();
        let files: Vec<String> = databases
            .iter()
            .map(|database| format!("\"schema/{}.df\"", database.name))
            .collect();
        let aliases: Vec<String> = variant
            .declare
            .iter()
            .map(|(alias, database)| format!("{alias} = {database:?}"))
            .collect();
        let schema = self.dir.join("schema");
        for database in databases {
            schema.write(&format!("{}.df", database.name), &df(database));
        }
        self.dir.write(
            "oxabl.toml",
            &format!(
                "[workspace]\nname = \"multi\"\n\n[workspace.preprocessor]\ndatabases = [{}]\naliases = {{ {} }}\n\n[workspace.schema]\nfiles = [{}]\n",
                names.join(", "),
                aliases.join(", "),
                files.join(", ")
            ),
        );
    }

    fn json(&self, args: &[&str]) -> Value {
        let output = isolated(env!("CARGO_BIN_EXE_oxabl"), &self.dir.host, self.home)
            .args(args)
            .output()
            .expect("oxabl runs");
        serde_json::from_slice(&output.stdout).unwrap_or_else(|error| {
            panic!(
                "{args:?}: {error}\n{}",
                String::from_utf8_lossy(&output.stderr)
            )
        })
    }

    /// The codes that `check` reports about a table or a field, by file.
    fn findings(&self) -> BTreeMap<String, BTreeSet<String>> {
        let report = self.json(&["check", "--json", "--no-format", "."]);
        let mut found: BTreeMap<String, BTreeSet<String>> = BTreeMap::new();
        for row in report["diagnostics"].as_array().expect("the diagnostics") {
            let code = row["code"].as_str().unwrap_or_default();
            if matches!(code, "LINT0001" | "LINT0003" | "LINT0011") {
                let path = row["path"].as_str().unwrap_or_default();
                let path = path.trim_start_matches("./").to_string();
                found.entry(path).or_default().insert(code.to_string());
            }
        }
        found
    }

    /// Whether oxabl names one table for every database name of `file`, and
    /// where it says another one than `xref`.
    fn resolutions(
        &self,
        file: &str,
        xref: &BTreeMap<u32, BTreeSet<String>>,
    ) -> (bool, Vec<String>) {
        let dump = self.json(&["analyze", "--preprocess", file]);
        let source = self.dir.read(file);
        let mut certain = true;
        let mut wrong = Vec::new();
        for row in dump["database_resolutions"]
            .as_array()
            .into_iter()
            .flatten()
        {
            let answer = row["answer"].as_str().unwrap_or_default();
            let start = usize::try_from(row["start"].as_u64().unwrap_or_default()).unwrap();
            let line = 1 + source.as_bytes()[..start.min(source.len())]
                .iter()
                .filter(|&&byte| byte == b'\n')
                .count();
            let line = u32::try_from(line).unwrap();
            if answer != "one" {
                certain = false;
                if answer == "ambiguous" {
                    wrong.push(format!("line {line}: ambiguous {}", row["targets"]));
                }
                continue;
            }
            if row["use"] == "sequence" {
                continue;
            }
            let target = row["targets"][0]
                .as_str()
                .unwrap_or_default()
                .to_ascii_lowercase();
            let table = target.split('.').nth(1).unwrap_or_default();
            let named: Vec<&String> = xref
                .get(&line)
                .into_iter()
                .flatten()
                .filter(|name| name.split('.').nth(1) == Some(table))
                .collect();
            if !named.is_empty() && !named.iter().any(|name| **name == target) {
                wrong.push(format!(
                    "line {line}: oxabl says {target}, XREF says {named:?}"
                ));
            }
        }
        (certain, wrong)
    }
}

pub(super) fn numbers(numbers: &[u32]) -> String {
    match numbers {
        [] => "compiles".into(),
        numbers => format!("refused {numbers:?}"),
    }
}

/// Why the case is wrong for one connection order.
fn judge(
    expect: &Expect,
    compiled: &Compiled,
    codes: &BTreeSet<String>,
    resolutions: Option<(bool, Vec<String>)>,
) -> Vec<String> {
    let mut wrong = Vec::new();
    let said = match compiled.message.as_str() {
        "" => numbers(&compiled.numbers),
        message => format!("{} ({message})", numbers(&compiled.numbers)),
    };
    match expect {
        Expect::Refused { number, silent } => {
            if compiled.numbers.first() != Some(number) {
                wrong.push(format!("the compiler {said}, not {number}"));
            }
            // Only these two messages say that a name is in two databases. A
            // compile that stops on another one says nothing about ambiguity.
            if matches!(number, 425 | 3589) && codes.contains("LINT0011") == *silent {
                wrong.push(format!("the compiler {said}, oxabl reports {codes:?}"));
            }
        }
        Expect::Compiles { .. } | Expect::Runs(_) => {
            if !compiled.numbers.is_empty() {
                wrong.push(format!("the compiler {said}"));
            }
            if !codes.is_empty() {
                wrong.push(format!("oxabl reports {codes:?}"));
            }
        }
    }
    if let Expect::Runs(output) = expect
        && compiled.output != *output
    {
        wrong.push(format!("the run wrote {:?}", compiled.output));
    }
    if let Some((certain, mut differ)) = resolutions {
        wrong.append(&mut differ);
        if let Expect::Compiles { certain: wanted } = expect
            && *wanted != certain
        {
            wrong.push(format!("oxabl certain: {certain}"));
        }
    }
    wrong
}

/// One connection order of a variant: the directory of its cases, the
/// databases in the order of connection, and the file of each case.
struct Order<'a> {
    at: usize,
    work: Shared,
    variant: &'a Variant,
    databases: Vec<&'a Database>,
    cases: &'a [&'a Case],
    files: Vec<String>,
}

impl Order<'_> {
    /// Writes the programs, their list and the driver.
    fn write(&mut self) {
        for (at, case) in self.cases.iter().enumerate() {
            let class = format!("c{at}");
            let file = match case.is_class() {
                true => format!("{class}.cls"),
                false => format!("{class}.p"),
            };
            let program = lines_of(&case.program.replace("{C}", &class));
            self.work.write(&file, &program);
            if matches!(case.expect[self.at], Expect::Runs(_)) {
                self.work.write(&format!("{file}.run"), "");
            }
            self.files.push(file);
        }
        for (file, content) in &self.variant.files {
            self.work.write(file, &lines_of(content));
        }
        self.work
            .write("cases.lst", &(self.files.join("\n") + "\n"));
        let aliases: String = self
            .variant
            .session
            .iter()
            .map(|(alias, database)| format!("CREATE ALIAS {alias} FOR DATABASE {database}.\n"))
            .collect();
        self.work
            .write("driver.p", &DRIVER.replace("{ALIASES}", &aliases));
    }

    /// Why cases are wrong, after the driver ran.
    fn compare(&self, home: &Path) -> Vec<String> {
        let results = self.work.read("results.txt");
        let project = Project {
            dir: &self.work,
            home,
        };
        project.configure(self.variant, &self.databases);
        let findings = project.findings();
        let mut aliases = BTreeMap::from([("dictdb".to_string(), self.databases[0].name.clone())]);
        aliases.extend(self.variant.session.iter().cloned());

        let mut wrong = Vec::new();
        let order = self.at;
        for (case, file) in self.cases.iter().zip(&self.files) {
            let Some(compiled) = compiled(&self.work, &results, file, &aliases) else {
                wrong.push(format!("{} [{order}]: not compiled", case.name));
                continue;
            };
            let codes = findings.get(file.as_str()).cloned().unwrap_or_default();
            let resolutions = compiled
                .numbers
                .is_empty()
                .then(|| project.resolutions(file, &compiled.xref));
            eprintln!(
                "EVIDENCE {} [{order}] {} {codes:?} {:?} {:?} {}{}",
                case.name,
                numbers(&compiled.numbers),
                resolutions.as_ref().map(|(certain, _)| *certain),
                compiled.xref.values().flatten().collect::<BTreeSet<_>>(),
                compiled.output,
                compiled.message
            );
            wrong.extend(
                judge(&case.expect[order], &compiled, &codes, resolutions)
                    .into_iter()
                    .map(|why| format!("{} [{order}]: {why}", case.name)),
            );
        }
        wrong
    }
}

/// The compiler and oxabl over every case of the variant `name`.
fn variant_cases(avm: &Avm, root: &Shared, home: &Path, suite: &Suite, name: &str) -> Vec<String> {
    let variant = &suite.variants[name];
    let cases: Vec<&Case> = suite
        .cases
        .iter()
        .filter(|case| case.variant == name)
        .collect();
    if cases.is_empty() {
        return Vec::new();
    }
    let dir = root.join(name);
    let store = dir.join("db");
    let paths: Vec<String> = variant
        .databases
        .iter()
        .map(|database| avm.make(&store, database))
        .collect();
    let mut wrong = Vec::new();
    for at in 0..2 {
        let mut order = Order {
            at,
            work: dir.join(&format!("o{at}")),
            variant,
            databases: variant.databases.iter().collect(),
            cases: &cases,
            files: Vec::new(),
        };
        let mut connected = paths.clone();
        if at == 1 {
            order.databases.reverse();
            connected.reverse();
        }
        order.write();
        avm.run(&order.work, &connected, "driver.p");
        wrong.extend(order.compare(home));
    }
    wrong
}

pub(super) fn avm() -> (Avm, Target) {
    let target = setup();
    let avm = Avm {
        create: json_list("OXABL_OPENEDGE_SCRATCH_CREATE"),
        command: json_list("OXABL_OPENEDGE_SCRATCH_COMMAND"),
    };
    (avm, target)
}

/// Each program of the case file does on the compiler what its case says, and
/// oxabl says nothing that the compiler does not.
#[test]
#[ignore = "needs a real AVM and scratch databases; see the module docs"]
fn each_case_agrees_with_the_compiler() {
    let (avm, target) = avm();
    let path = std::env::var_os("OXABL_OPENEDGE_MULTI_CASES").map_or_else(
        || Path::new(env!("CARGO_MANIFEST_DIR")).join(CASES),
        PathBuf::from,
    );
    let suite = Suite::read(&path);
    let name = unique_name("oxabl-multi");
    let root = Root(Shared {
        host: target.workspace.join(&name),
        worker: format!("{}/{name}", target.worker_root.trim_end_matches('/')),
    });
    fs::create_dir_all(&root.0.host).unwrap();
    let home = root.0.join("home");

    let wrong: Vec<String> = suite
        .variants
        .keys()
        .flat_map(|variant| variant_cases(&avm, &root.0, &home.host, &suite, variant))
        .collect();

    assert!(
        wrong.is_empty(),
        "{} differences:\n{}",
        wrong.len(),
        wrong.join("\n")
    );
}
