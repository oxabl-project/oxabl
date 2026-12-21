//! A seeded property test of the edit engine (`docs/design/schema-edit.md`).
//!
//! Each seed picks a printed schema, makes a few random edits, and checks that
//! the text the engine writes loads to the model that `apply_model` gives for
//! the same edits, and that the trailer count is right for the new text. The
//! generator is the SplitMix64 mixer in this file; a failure prints the seed,
//! and `OXABL_EDIT_SEED=<n>` runs that seed alone.
//!
//! The models are compared through the printer, which writes every value that
//! the model keeps, and, with the `test-support` feature (which the other
//! crates of the workspace turn on), through `test_support::model_text` too.

use std::collections::HashSet;
use std::path::PathBuf;

use oxabl_common::{FileId, FileSpan};
use oxabl_schema::{
    AttrValue, DfEdit, DfTree, EditError, Field, Index, LineEnd, ObjectKind, ObjectRef,
    PrintOptions, Schema, SchemaLoader, SchemaType, Table, Verb, apply_model, apply_text,
    attribute_text, parse_df_tree, plan_edits, print_field, print_index, print_schema, print_table,
    trailer_count,
};
use oxabl_workspace::InMemoryFileSystem;

const SEEDS: u64 = 500;
/// The fewest seeds that must give a plan, so that the test cannot pass by
/// planning nothing.
const PLANNED_MIN: u32 = 300;
/// The fewest planned edits of each kind over all the seeds.
const KIND_MIN: u32 = 40;

const FIXTURES: &[(&str, &str)] = &[
    ("sp2k", include_str!("../fixtures/sp2k.df")),
    ("table", include_str!("../fixtures/print/table.df")),
    ("field", include_str!("../fixtures/print/field.df")),
    (
        "field-types",
        include_str!("../fixtures/print/field-types.df"),
    ),
    ("index", include_str!("../fixtures/print/index.df")),
    ("sequence", include_str!("../fixtures/print/sequence.df")),
    ("edit", EDIT),
];

/// A small schema with two tables that share field and index names, a sequence
/// and a comment.
const EDIT: &str = "ADD SEQUENCE \"NextOrder\"
  INITIAL 1
  INCREMENT 1
  CYCLE-ON-LIMIT no

ADD TABLE \"Customer\"
  AREA \"Schema Area\"
  VALEXP \"CAN-FIND(FIRST Order WHERE Order.Id = Id)\"

ADD FIELD \"Id\" OF \"Customer\" AS integer
  FORMAT \"->>>9\"
  ORDER 10

ADD FIELD \"Name\" OF \"Customer\" AS character
  FORMAT \"x(20)\" # the name
  ORDER 20

ADD TABLE \"Order\"
  AREA \"Schema Area\"

ADD FIELD \"Id\" OF \"Order\" AS integer
  ORDER 10

ADD INDEX \"ById\" ON \"Customer\"
  PRIMARY
  INDEX-FIELD \"Id\" ASCENDING

ADD INDEX \"ById\" ON \"Order\"
  INDEX-FIELD \"Id\" ASCENDING
";

/// SplitMix64.
struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^ (z >> 31)
    }

    fn below(&mut self, bound: usize) -> usize {
        usize::try_from(self.next() % u64::try_from(bound).expect("a bound")).expect("a bound")
    }

    fn pick<'a, T>(&mut self, items: &'a [T]) -> &'a T {
        &items[self.below(items.len())]
    }

    fn flag(&mut self) -> bool {
        self.next() & 1 == 1
    }
}

fn load(text: &str) -> (Schema, Vec<oxabl_common::Diagnostic>) {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/f.df");
    fs.insert(path.clone(), text.to_string());
    SchemaLoader::load_files(&[path], &fs)
}

/// The text of a loaded fixture in the layout of the printer, with a trailer.
fn printed(text: &str) -> String {
    let (schema, _) = load(text);
    let options = PrintOptions {
        codepage: Some("utf-8".to_string()),
        line_end: LineEnd::Lf,
    };
    print_schema(&schema, &options)
}

/// The values of a model, as one text.
fn model(schema: &Schema) -> String {
    let printed = print_schema(schema, &PrintOptions::default());
    #[cfg(feature = "test-support")]
    return format!(
        "{}\n{printed}",
        oxabl_schema::test_support::model_text(schema)
    );
    #[cfg(not(feature = "test-support"))]
    printed
}

/// The objects of a schema, as the edits name them.
struct Objects {
    all: Vec<ObjectRef>,
}

impl Objects {
    fn of(schema: &Schema) -> Objects {
        let mut all = Vec::new();
        for sequence in schema.sequences() {
            all.push(ObjectRef::sequence(&sequence.display_name));
        }
        for (_, table) in schema.tables() {
            all.push(ObjectRef::table(&table.display_name));
            for field in &table.fields {
                all.push(ObjectRef::field(&table.display_name, &field.display_name));
            }
            for index in &table.indexes {
                all.push(ObjectRef::index(&table.display_name, &index.display_name));
            }
        }
        Objects { all }
    }
}

/// Texts to set. The empty text is left out: an `ADD` reads `LABEL ""` as an
/// empty value and an `UPDATE`, which `apply_model` reads a set as, clears it.
const TEXTS: &[&str] = &[
    "x",
    "a b",
    "q\"q",
    "é",
    "100%",
    "# not a comment",
    "a;b",
    "line\nbreak",
];

/// The attributes that the generator sets, with the model value of each.
fn pool(rng: &mut Rng, kind: ObjectKind) -> (&'static str, AttrValue<'static>) {
    let text = AttrValue::Text(rng.pick(TEXTS));
    let number = AttrValue::Integer(i128::try_from(rng.below(10_000)).expect("small"));
    let flag = AttrValue::Flag(rng.flag());
    let on = AttrValue::Flag(true);
    let table = [
        ("AREA", text),
        ("LABEL", text),
        ("DESCRIPTION", text),
        ("CATEGORY", text),
        ("BUFFER-POOL", text),
        ("FROZEN", on),
        ("HIDDEN", on),
        ("MULTITENANT", flag),
    ];
    let field = [
        ("FORMAT", text),
        ("LABEL", text),
        ("HELP", text),
        ("DESCRIPTION", text),
        ("COLUMN-LABEL", text),
        ("VALEXP", text),
        ("VALMSG", text),
        ("VIEW-AS", text),
        ("INITIAL", AttrValue::Text("12")),
        ("POSITION", number),
        ("ORDER", number),
        ("DECIMALS", number),
        ("MAX-WIDTH", number),
        ("EXTENT", number),
        ("SQL-WIDTH", number),
        ("MANDATORY", flag),
        ("CASE-SENSITIVE", flag),
    ];
    let index = [
        ("AREA", text),
        ("DESCRIPTION", text),
        ("UNIQUE", on),
        ("INACTIVE", on),
        ("WORD", on),
    ];
    let sequence = [
        ("INITIAL", number),
        ("INCREMENT", number),
        ("MIN-VAL", number),
        ("MAX-VAL", number),
        ("CYCLE-ON-LIMIT", flag),
    ];
    match kind {
        ObjectKind::Table => *rng.pick(&table),
        ObjectKind::Field => *rng.pick(&field),
        ObjectKind::Index => *rng.pick(&index),
        _ => *rng.pick(&sequence),
    }
}

fn span() -> FileSpan {
    FileSpan {
        file: FileId::UNKNOWN,
        span: oxabl_ast::Span { start: 0, end: 0 },
    }
}

/// The names that a plan must keep apart: a table that one edit renames or
/// removes cannot also get a directive from another edit, because the text
/// of an added directive is not edited.
#[derive(Default)]
struct Guard {
    locked: HashSet<String>,
    members_added: HashSet<String>,
}

struct Generator<'a> {
    rng: Rng,
    objects: &'a Objects,
    tree: &'a DfTree,
    guard: Guard,
    fresh: u32,
}

impl Generator<'_> {
    fn name(&mut self, prefix: &str) -> String {
        self.fresh += 1;
        format!("{prefix}{}", self.fresh)
    }

    /// The attribute keywords that the directive of `object` has.
    fn keywords(&self, object: &ObjectRef) -> Vec<String> {
        for directive in self.tree.directives() {
            let names: Vec<String> = directive
                .names
                .iter()
                .map(|&n| {
                    self.tree
                        .token_text(n)
                        .trim_matches('"')
                        .to_ascii_lowercase()
                })
                .collect();
            let table_ok = |at: usize| {
                object
                    .table
                    .as_ref()
                    .is_some_and(|t| names.get(at).is_some_and(|n| *n == t.to_ascii_lowercase()))
            };
            let hit = directive.object == object.kind
                && directive.verb == Verb::Add
                && names
                    .first()
                    .is_some_and(|n| *n == object.name.to_ascii_lowercase())
                && (object.table.is_none() || table_ok(1));
            if hit {
                return directive
                    .attributes
                    .iter()
                    .map(|a| a.name(self.tree).to_string())
                    .collect();
            }
        }
        Vec::new()
    }

    fn edit(&mut self) -> Option<DfEdit> {
        let object = self.rng.pick(&self.objects.all).clone();
        let table_name = match object.kind {
            ObjectKind::Table => Some(object.name.to_ascii_lowercase()),
            _ => None,
        };
        match self.rng.below(10) {
            0..=2 => {
                let (keyword, value) = pool(&mut self.rng, object.kind);
                let attribute = attribute_text(object.kind, keyword, &value)?;
                Some(DfEdit::SetAttribute { object, attribute })
            }
            3..=4 => {
                let keywords = self.keywords(&object);
                if keywords.is_empty() {
                    return None;
                }
                let keyword = self.rng.pick(&keywords).clone();
                Some(DfEdit::RemoveAttribute { object, keyword })
            }
            5..=6 => self.add(),
            7 => {
                if let Some(name) = table_name {
                    if self.guard.members_added.contains(&name) {
                        return None;
                    }
                    self.guard.locked.insert(name);
                }
                Some(DfEdit::RemoveDirective { object })
            }
            _ => {
                let name = table_name;
                if name
                    .as_ref()
                    .is_some_and(|n| self.guard.members_added.contains(n))
                {
                    return None;
                }
                if let Some(name) = name {
                    self.guard.locked.insert(name);
                }
                let new_name = self.name("N");
                Some(DfEdit::Rename { object, new_name })
            }
        }
    }

    fn add(&mut self) -> Option<DfEdit> {
        let tables: Vec<&ObjectRef> = self
            .objects
            .all
            .iter()
            .filter(|o| o.kind == ObjectKind::Table)
            .collect();
        let anywhere = self.rng.flag();
        let anchor: Option<ObjectRef> = if anywhere {
            Some(self.rng.pick(&self.objects.all).clone())
        } else {
            None
        };
        match self.rng.below(4) {
            0 => {
                let name = self.name("S");
                let text =
                    format!("ADD SEQUENCE \"{name}\"\n  INITIAL 7\n  CYCLE-ON-LIMIT yes\n\n");
                Some(DfEdit::AddDirective {
                    after: anchor,
                    directive: text,
                })
            }
            1 => {
                let name = self.name("T");
                let mut table = Table::new(&name, span());
                table.area = Some("Schema Area".to_string());
                let mut text = print_table(&table);
                let field = Field::new(self.name("F"), SchemaType::Character, span());
                text.push_str(&print_field(&table, &field));
                Some(DfEdit::AddDirective {
                    after: anchor,
                    directive: text,
                })
            }
            kind => {
                if tables.is_empty() {
                    return None;
                }
                let owner = (*self.rng.pick(&tables)).clone();
                let lower = owner.name.to_ascii_lowercase();
                if self.guard.locked.contains(&lower) {
                    return None;
                }
                // The directive must come after the table's own `ADD`.
                let anchor = match self
                    .objects
                    .all
                    .iter()
                    .filter(|o| {
                        o.table
                            .as_deref()
                            .is_some_and(|t| t.eq_ignore_ascii_case(&owner.name))
                    })
                    .count()
                {
                    0 => Some(owner.clone()),
                    n if self.rng.below(n + 1) == 0 => Some(owner.clone()),
                    _ => {
                        let mine: Vec<&ObjectRef> = self
                            .objects
                            .all
                            .iter()
                            .filter(|o| {
                                o.table
                                    .as_deref()
                                    .is_some_and(|t| t.eq_ignore_ascii_case(&owner.name))
                            })
                            .collect();
                        Some((*self.rng.pick(&mine)).clone())
                    }
                };
                let anchor = if anywhere && anchor.is_some() && self.rng.flag() {
                    None
                } else {
                    anchor
                };
                let table = Table::new(&owner.name, span());
                let text = if kind == 2 {
                    print_field(
                        &table,
                        &Field::new(self.name("F"), SchemaType::Integer, span()),
                    )
                } else {
                    print_index(&table, &Index::new(self.name("I"), span()))
                };
                self.guard.members_added.insert(lower);
                Some(DfEdit::AddDirective {
                    after: anchor,
                    directive: text,
                })
            }
        }
    }
}

/// How many planned seeds made each kind of edit.
#[derive(Default, Debug)]
struct Tally {
    planned: u32,
    kinds: [u32; 5],
}

fn kind_of(edit: &DfEdit) -> usize {
    match edit {
        DfEdit::SetAttribute { .. } => 0,
        DfEdit::RemoveAttribute { .. } => 1,
        DfEdit::AddDirective { .. } => 2,
        DfEdit::RemoveDirective { .. } => 3,
        DfEdit::Rename { .. } => 4,
    }
}

/// The failure of one seed, as text.
fn check(seed: u64, tally: &mut Tally) -> Result<(), String> {
    let mut rng = Rng(seed);
    let (name, source) = *rng.pick(FIXTURES);
    let text = printed(source);
    let tree = parse_df_tree(&text, FileId::new(1));
    let (schema, diagnostics) = load(&text);
    if !diagnostics.is_empty() {
        return Err(format!(
            "the printed {name} does not load clean: {diagnostics:?}"
        ));
    }
    let objects = Objects::of(&schema);
    if objects.all.is_empty() {
        return Ok(());
    }
    let mut generator = Generator {
        rng,
        objects: &objects,
        tree: &tree,
        guard: Guard::default(),
        fresh: 0,
    };
    let wanted = 1 + generator.rng.below(4);
    let mut edits = Vec::new();
    for _ in 0..wanted * 3 {
        if edits.len() == wanted {
            break;
        }
        edits.extend(generator.edit());
    }
    let report = |why: &str| format!("seed {seed}, fixture {name}\nedits: {edits:#?}\n{why}");
    let plan = match plan_edits(&tree, &edits) {
        Ok(plan) => plan,
        Err(EditError::Overlap(_)) => return Ok(()),
        Err(error) => return Err(report(&format!("no plan: {error:?}"))),
    };
    tally.planned += 1;
    for edit in &edits {
        tally.kinds[kind_of(edit)] += 1;
    }
    let after = apply_text(&text, &plan);
    let (got, got_diagnostics) = load(&after);
    if !got_diagnostics.is_empty() {
        return Err(report(&format!(
            "the new text loads with {got_diagnostics:?}\n{after}"
        )));
    }
    let mut expected = schema.clone();
    apply_model(&mut expected, &edits).map_err(|e| report(&format!("no model edit: {e:?}")))?;
    let (want, have) = (model(&expected), model(&got));
    if want != have {
        let first = want.lines().zip(have.lines()).find(|(a, b)| a != b);
        return Err(report(&format!(
            "the text and the model disagree\nmodel: {:?}\ntext:  {:?}\n{after}",
            first.map(|f| f.0),
            first.map(|f| f.1)
        )));
    }
    let new_tree = parse_df_tree(&after, FileId::new(1));
    let trailer = new_tree
        .trailer()
        .ok_or_else(|| report("the trailer is gone"))?;
    let count = trailer_count(&after[..trailer.span.start as usize]);
    if !after.ends_with(&format!("{count:010}\n")) {
        return Err(report(&format!(
            "the trailer count is not {count}\n{after}"
        )));
    }
    Ok(())
}

#[test]
fn random_edits_give_the_model_that_the_text_loads_to_with_a_right_trailer() {
    let seeds: Vec<u64> = match std::env::var("OXABL_EDIT_SEED") {
        Ok(seed) => vec![seed.parse().expect("OXABL_EDIT_SEED is a number")],
        Err(_) => (0..SEEDS).collect(),
    };
    let replay = seeds.len() == 1;
    let mut tally = Tally::default();
    for seed in seeds {
        if let Err(why) = check(seed, &mut tally) {
            panic!(
                "{why}\nreplay: OXABL_EDIT_SEED={seed} cargo test -p oxabl_schema --test edit_property"
            );
        }
    }
    assert!(
        replay || tally.planned >= PLANNED_MIN,
        "only {} of {SEEDS} seeds gave a plan",
        tally.planned
    );
    assert!(
        replay || tally.kinds.iter().all(|&n| n >= KIND_MIN),
        "a kind of edit is rare in the planned seeds: {tally:?}"
    );
}

/// Each pair of `fixtures/delta/`: the first schema and the delta in one text,
/// so that a file holds `ADD` directives with the `RENAME`, `UPDATE` and `DROP`
/// that follow them.
fn delta_texts() -> Vec<String> {
    let pairs: [(&str, &str); 4] = [
        (
            include_str!("../fixtures/delta/dump-inc/a.df"),
            include_str!("../fixtures/delta/dump-inc/delta.df"),
        ),
        (
            include_str!("../fixtures/delta/rename-then-add/a.df"),
            include_str!("../fixtures/delta/rename-then-add/delta.df"),
        ),
        (
            include_str!("../fixtures/delta/drop-and-update/a.df"),
            include_str!("../fixtures/delta/drop-and-update/delta.df"),
        ),
        (
            include_str!("../fixtures/delta/primary-index/a.df"),
            include_str!("../fixtures/delta/primary-index/delta.df"),
        ),
    ];
    pairs
        .iter()
        .map(|(first, delta)| {
            let body = first.rfind("\n.\n").map_or(*first, |at| &first[..=at]);
            format!("{body}\n{delta}")
        })
        .collect()
}

/// The objects that the `ADD` directives of a text name, and every name of the
/// text, which a rename may take.
fn added_objects(tree: &DfTree) -> (Vec<ObjectRef>, Vec<String>) {
    let mut objects = Vec::new();
    let mut names = Vec::new();
    for directive in tree.directives() {
        let quoted: Vec<String> = directive
            .names
            .iter()
            .map(|&at| tree.token_text(at).trim_matches('"').to_string())
            .collect();
        names.extend(quoted.iter().cloned());
        if directive.verb != Verb::Add {
            continue;
        }
        let object = match (directive.object, quoted.as_slice()) {
            (ObjectKind::Table, [name, ..]) => ObjectRef::table(name),
            (ObjectKind::Sequence, [name, ..]) => ObjectRef::sequence(name),
            (ObjectKind::Field, [name, table, ..]) => ObjectRef::field(table, name),
            (ObjectKind::Index, [name, table, ..]) => ObjectRef::index(table, name),
            _ => continue,
        };
        objects.push(object);
    }
    (objects, names)
}

/// A rename of a file that holds `RENAME`, `UPDATE` and `DROP` directives never
/// makes the loader say more about it than before. Without the guard of the
/// plan, a rename onto the new name of a `RENAME`, or of an object that a later
/// directive names through another name, loads with `SCHEMA0020`.
#[test]
fn a_planned_rename_of_a_delta_never_adds_a_diagnostic_to_the_load() {
    let (mut planned, mut refused) = (0u32, 0u32);
    for (at, text) in delta_texts().iter().enumerate() {
        let tree = parse_df_tree(text, FileId::new(1));
        let (objects, names) = added_objects(&tree);
        assert!(!objects.is_empty(), "text {at} has no object");
        let before = load(text).1;
        for seed in 0..120u64 {
            let mut rng = Rng(seed * 31 + at as u64);
            let object = rng.pick(&objects).clone();
            // Half of the new names are taken by an object of the text.
            let new_name = if rng.flag() {
                rng.pick(&names).clone()
            } else {
                format!("fresh{}", rng.below(5))
            };
            let edit = DfEdit::Rename { object, new_name };
            match plan_edits(&tree, std::slice::from_ref(&edit)) {
                Ok(plan) => {
                    planned += 1;
                    let after = apply_text(text, &plan);
                    let diagnostics = load(&after).1;
                    for code in ["SCHEMA0001", "SCHEMA0020"] {
                        let count = |list: &[oxabl_common::Diagnostic]| {
                            list.iter().filter(|d| d.code.0 == code).count()
                        };
                        assert!(
                            count(&diagnostics) <= count(&before),
                            "text {at}, seed {seed}, {edit:?}: {code} was added\n{after}"
                        );
                    }
                }
                Err(_) => refused += 1,
            }
        }
    }
    assert!(
        planned > 40 && refused > 40,
        "{planned} planned, {refused} refused"
    );
}
