//! The relations between tables: each kind of evidence, the key that a
//! relation needs, the overrides file, and the cost of the name match.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_pipeline::relations::{
    Evidence, MAX_KEYS_PER_NAME, NAME_STEP, Relation, RelationOverrides, RelationState, Relations,
    read_overrides,
};
use oxabl_pipeline::usage::{FileUsage, UsageIndex};
use oxabl_pipeline::{ConfigOverrides, LintPipeline, PipelineConfig};
use oxabl_schema::Schema;
use oxabl_schema::test_support::schema_from_df;
use oxabl_workspace::{InMemoryFileSystem, RealFileSystem};

/// A table of a test schema: its name, its fields (`name:type`) and its
/// indexes (name, unique, fields).
type TableSpec<'a> = (&'a str, &'a [&'a str], &'a [(&'a str, bool, &'a [&'a str])]);

fn df(tables: &[TableSpec<'_>]) -> String {
    let mut out = String::new();
    for (table, fields, indexes) in tables {
        out.push_str(&format!("ADD TABLE \"{table}\"\n  AREA \"Data\"\n\n"));
        for (order, field) in fields.iter().enumerate() {
            let (name, kind) = field.split_once(':').unwrap_or((field, "integer"));
            out.push_str(&format!(
                "ADD FIELD \"{name}\" OF \"{table}\" AS {kind}\n  ORDER {}\n\n",
                (order + 1) * 10
            ));
        }
        for (position, (name, unique, parts)) in indexes.iter().enumerate() {
            out.push_str(&format!(
                "ADD INDEX \"{name}\" ON \"{table}\"\n  AREA \"Data\"\n"
            ));
            if *unique {
                out.push_str("  UNIQUE\n");
            }
            if position == 0 {
                out.push_str("  PRIMARY\n");
            }
            for part in *parts {
                out.push_str(&format!("  INDEX-FIELD \"{part}\" ASCENDING\n"));
            }
            out.push('\n');
        }
    }
    out.push_str(".\n");
    out
}

const SHOP: &[TableSpec<'static>] = &[
    (
        "customer",
        &["CustNum", "CustName:character", "Region:character"],
        &[
            ("CustNum", true, &["CustNum"]),
            ("Region", false, &["Region"]),
        ],
    ),
    (
        "ordhead",
        &["OrdNum", "CustNum", "Ref", "Status:character"],
        &[
            ("OrdNum", true, &["OrdNum"]),
            ("CustNum", false, &["CustNum"]),
        ],
    ),
    (
        "ordline",
        &["OrdNum", "LineNum", "Qty"],
        &[("OrdLine", true, &["OrdNum", "LineNum"])],
    ),
    (
        "tag",
        &["Code:character", "Label:character"],
        &[("Code", false, &["Code"])],
    ),
    (
        "item",
        &["Code:character", "Descr:character"],
        &[("Descr", false, &["Descr"])],
    ),
];

/// A workspace on disk with the usage rows of its programs.
struct Shop {
    _tmp: tempfile::TempDir,
    schema: Schema,
    parts: Vec<Arc<FileUsage>>,
}

impl Shop {
    fn new(programs: &[(&str, &str)]) -> Shop {
        Shop::over(SHOP, programs, &[])
    }

    /// The programs over a schema of `tables`; each of the `includes` is
    /// written beside them and is no root.
    fn over(
        tables: &[TableSpec<'_>],
        programs: &[(&str, &str)],
        includes: &[(&str, &str)],
    ) -> Shop {
        let config = "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n";
        let files = [("schema.df".to_string(), df(tables))];
        Shop::load(
            &files,
            config,
            &ConfigOverrides::default(),
            programs,
            includes,
        )
    }

    /// The programs over two databases, `dba` and `dbb`.
    fn databases(dba: &[TableSpec<'_>], dbb: &[TableSpec<'_>], programs: &[(&str, &str)]) -> Shop {
        let config = "[workspace]\nname = \"p\"\n[workspace.schema]\n\
                      files = [\"dba.df\", \"dbb.df\"]\n\
                      [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
        let files = [
            ("dba.df".to_string(), df(dba)),
            ("dbb.df".to_string(), df(dbb)),
        ];
        let overrides = ConfigOverrides {
            allow_multi_database: true,
            ..ConfigOverrides::default()
        };
        Shop::load(&files, config, &overrides, programs, &[])
    }

    fn load(
        schema_files: &[(String, String)],
        config_text: &str,
        config_overrides: &ConfigOverrides,
        programs: &[(&str, &str)],
        includes: &[(&str, &str)],
    ) -> Shop {
        let tmp = tempfile::TempDir::new().unwrap();
        let root = tmp.path().to_path_buf();
        for (name, text) in schema_files {
            fs::write(root.join(name), text).unwrap();
        }
        fs::write(root.join("oxabl.toml"), config_text).unwrap();
        for (name, text) in programs.iter().chain(includes) {
            fs::write(root.join(name), text).unwrap();
        }
        let first = root.join(programs[0].0);
        let (mut config, warnings) = PipelineConfig::resolve(&first, config_overrides);
        assert!(warnings.is_empty(), "{warnings:?}");
        config.include_paths = vec![root.clone()];
        let real = RealFileSystem;
        let run = LintPipeline::new(&config, &real).with_usage(true);
        let mut parts = Vec::new();
        for (name, text) in programs {
            let handle = run.with_file(root.join(name));
            let expansion = handle.expand(text);
            let result = handle.analyze(&expansion);
            parts.push(Arc::clone(
                result.usage().expect("a run with usage keeps rows"),
            ));
        }
        Shop {
            schema: config.schema.clone(),
            _tmp: tmp,
            parts,
        }
    }

    fn relations(&self, overrides: &RelationOverrides) -> Relations {
        let index = UsageIndex::build(self.parts.clone(), Vec::new());
        Relations::infer(&self.schema, index.join_evidence(), overrides)
    }
}

fn plain(programs: &[(&str, &str)]) -> Relations {
    Shop::new(programs).relations(&RelationOverrides::default())
}

fn one<'r>(relations: &'r Relations, from: &str, to: &str) -> &'r Relation {
    let found: Vec<&Relation> = relations
        .between(from, to)
        .filter(|r| r.from == from && r.to == to)
        .collect();
    let [relation] = found.as_slice() else {
        panic!("{from} -> {to}: {found:?}");
    };
    relation
}

fn kinds(relation: &Relation) -> Vec<&'static str> {
    relation.evidence.iter().map(Evidence::as_str).collect()
}

const IDLE: (&str, &str) = ("idle.p", "DISPLAY 1.\n");

#[test]
fn a_name_match_with_a_unique_key_is_a_relation_of_500() {
    let relations = plain(&[IDLE]);
    let relation = one(&relations, "ordhead", "customer");
    assert_eq!(relation.pairs, vec![("CustNum".into(), "CustNum".into())]);
    assert_eq!(relation.key, "CustNum");
    assert_eq!(relation.confidence, 500);
    assert_eq!(relation.state, RelationState::Inferred);
    assert_eq!(kinds(relation), ["name-match"]);
    assert_eq!(relation.evidence_count, 1);
}

#[test]
fn a_key_of_two_fields_needs_both_names() {
    let relations = plain(&[IDLE]);
    // `ordline` has `OrdNum` and the key of `ordhead` is `OrdNum` alone.
    one(&relations, "ordline", "ordhead");
    // `ordhead` has no `LineNum`, so it does not point to `ordline`.
    assert_eq!(relations.between("ordhead", "ordline").count(), 1);
}

#[test]
fn a_name_match_with_no_unique_index_is_no_relation() {
    let relations = plain(&[IDLE]);
    // `item` and `tag` share `Code`, and no unique index holds it.
    assert_eq!(relations.between("item", "tag").count(), 0);
    assert_eq!(relations.of_table("tag").count(), 0);
}

#[test]
fn an_of_join_raises_the_name_match_to_800() {
    let relations = plain(&[(
        "a.p",
        "FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.\n",
    )]);
    let relation = one(&relations, "ordhead", "customer");
    assert_eq!(relation.confidence, 800);
    assert_eq!(kinds(relation), ["of", "name-match"]);
    assert_eq!(relation.evidence_count, 2);
    let Some(Evidence::Of { place }) = relation.evidence.first() else {
        panic!("{:?}", relation.evidence);
    };
    assert_eq!(place.place.path.file_name().unwrap(), "a.p");
    assert_eq!(place.root.file_name().unwrap(), "a.p");
    assert!(!place.place.include);
}

const REF_JOIN: &str = "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK \
     WHERE ordhead.Ref = customer.CustNum: END.\n";

fn programs(count: usize) -> Vec<(String, String)> {
    (0..count)
        .map(|n| (format!("j{n}.p"), REF_JOIN.to_string()))
        .collect()
}

fn relations_of(count: usize) -> Relations {
    let owned = programs(count);
    let borrowed: Vec<(&str, &str)> = owned
        .iter()
        .map(|(a, b)| (a.as_str(), b.as_str()))
        .collect();
    plain(&borrowed)
}

#[test]
fn a_join_of_a_where_counts_300_for_each_unit_and_stops_counting_at_five() {
    // `Ref` is no name of the key, so the join is the only evidence.
    let expected = [
        (1, 300),
        (2, 510),
        (3, 657),
        (4, 760),
        (5, 832),
        (6, 832),
        (7, 832),
    ];
    for (count, confidence) in expected {
        let relations = relations_of(count);
        let relation = relations
            .between("ordhead", "customer")
            .find(|r| r.pairs == vec![("Ref".to_string(), "CustNum".to_string())])
            .unwrap_or_else(|| panic!("{count} units: {:?}", relations.all()));
        assert_eq!(relation.confidence, confidence, "{count} units");
        assert_eq!(relation.evidence_count, u32::try_from(count).unwrap());
        assert_eq!(relation.evidence.len(), count, "{count} units keep all");
        assert!(relation.evidence.iter().all(|e| e.as_str() == "join"));
    }
}

#[test]
fn the_evidence_kept_is_bounded_and_the_count_is_not() {
    let relations = relations_of(25);
    let relation = relations
        .between("ordhead", "customer")
        .find(|r| r.pairs[0].0 == "Ref")
        .unwrap();
    assert_eq!(relation.evidence.len(), 20);
    assert_eq!(relation.evidence_count, 25);
}

#[test]
fn a_join_inside_one_unit_is_one_evidence() {
    let text = format!("{REF_JOIN}{REF_JOIN}{REF_JOIN}");
    let relations = plain(&[("a.p", &text)]);
    let relation = relations
        .between("ordhead", "customer")
        .find(|r| r.pairs[0].0 == "Ref")
        .unwrap();
    assert_eq!(relation.evidence_count, 1);
    assert_eq!(relation.confidence, 300);
}

#[test]
fn a_join_whose_other_side_is_no_key_is_the_evidence_of_nothing() {
    let relations = plain(&[(
        "a.p",
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.Status = customer.Region: END.\n",
    )]);
    // The only relation between the two is the name match of `CustNum`.
    let found: Vec<&Relation> = relations.between("ordhead", "customer").collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(kinds(found[0]), ["name-match"]);
}

#[test]
fn a_join_in_one_branch_of_an_or_is_the_evidence_of_nothing() {
    let relations = plain(&[(
        "a.p",
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK \
         WHERE ordhead.Ref = customer.CustNum OR ordhead.Status = \"x\": END.\n",
    )]);
    assert!(
        relations
            .between("ordhead", "customer")
            .all(|r| r.pairs[0].0 != "Ref")
    );
}

#[test]
fn a_join_on_the_key_names_adds_to_the_name_match() {
    // `ordline.OrdNum = ordhead.OrdNum`: `ordhead` holds the key.
    let relations = plain(&[(
        "a.p",
        "FOR EACH ordhead NO-LOCK, EACH ordline NO-LOCK WHERE ordline.OrdNum = ordhead.OrdNum: END.\n",
    )]);
    let relation = one(&relations, "ordline", "ordhead");
    assert_eq!(kinds(relation), ["join", "name-match"]);
    // 300 and 500 as independent evidence.
    assert_eq!(relation.confidence, 650);
}

fn overrides_in(root: &str, text: &str) -> (RelationOverrides, Vec<String>) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(root).join("oxabl-relations.toml"), text);
    read_overrides(&fs, Path::new(root))
}

#[test]
fn a_confirmed_relation_is_1000_with_no_other_evidence() {
    let (overrides, warnings) = overrides_in(
        "/w",
        "[[confirm]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"Ref\", \"CustNum\"]]\n",
    );
    assert!(warnings.is_empty(), "{warnings:?}");
    let relations = Shop::new(&[IDLE]).relations(&overrides);
    let confirmed = relations
        .between("ordhead", "customer")
        .find(|r| r.pairs[0].0 == "Ref")
        .unwrap();
    assert_eq!(confirmed.confidence, 1000);
    assert_eq!(confirmed.state, RelationState::Confirmed);
    assert!(confirmed.evidence.is_empty());
    // It is the first of the pair: the most confident.
    assert_eq!(
        relations
            .between("ordhead", "customer")
            .next()
            .unwrap()
            .state,
        RelationState::Confirmed
    );
}

#[test]
fn a_confirm_of_an_inferred_relation_keeps_its_evidence() {
    let (overrides, _) = overrides_in(
        "/w",
        "[[confirm]]\nfrom = \"OrdHead\"\nto = \"CUSTOMER\"\nfields = [[\"custnum\", \"custnum\"]]\n",
    );
    let relations = Shop::new(&[IDLE]).relations(&overrides);
    let relation = one(&relations, "ordhead", "customer");
    assert_eq!(relation.confidence, 1000);
    assert_eq!(kinds(relation), ["name-match"]);
    assert_eq!(relations.between("ordhead", "customer").count(), 1);
}

#[test]
fn a_rejected_relation_stays_with_its_evidence_and_confidence_0() {
    let (overrides, warnings) = overrides_in(
        "/w",
        "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n",
    );
    assert!(warnings.is_empty(), "{warnings:?}");
    let relations = Shop::new(&[IDLE]).relations(&overrides);
    let relation = one(&relations, "ordhead", "customer");
    assert_eq!(relation.state, RelationState::Rejected);
    assert_eq!(relation.confidence, 0);
    assert_eq!(kinds(relation), ["name-match"]);
}

/// A misspelled list or key must not read as an empty file: the person would
/// think that a relation is rejected while completion still offers it.
#[test]
fn a_misspelled_list_or_key_is_a_warning_and_no_entry() {
    for text in [
        "[[rejected]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n",
        "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\nnote = \"x\"\n",
    ] {
        let (overrides, warnings) = overrides_in("/w", text);
        assert_eq!(warnings.len(), 1, "{text}: {warnings:?}");
        assert!(
            warnings[0].starts_with("oxabl-relations.toml: "),
            "{warnings:?}"
        );
        assert!(overrides.reject.is_empty() && overrides.confirm.is_empty());
    }
}

#[test]
fn an_entry_that_names_no_field_or_no_key_is_a_warning_and_no_relation() {
    let (overrides, parse) = overrides_in(
        "/w",
        "[[confirm]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"Nope\", \"CustNum\"]]\n\n\
         [[confirm]]\nfrom = \"ordhead\"\nto = \"missing\"\nfields = [[\"Ref\", \"CustNum\"]]\n\n\
         [[confirm]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"Ref\", \"Region\"]]\n\n\
         [[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = []\n",
    );
    assert!(parse.is_empty(), "{parse:?}");
    let relations = Shop::new(&[IDLE]).relations(&overrides);
    let warnings = relations.warnings();
    assert_eq!(warnings.len(), 4, "{warnings:?}");
    assert!(warnings[0].contains("[[confirm]] entry 1") && warnings[0].contains("`Nope`"));
    assert!(warnings[1].contains("unknown table `missing`"));
    assert!(warnings[2].contains("cover no unique key of table `customer`"));
    assert!(warnings[3].contains("[[reject]] entry 1") && warnings[3].contains("no fields"));
    // None of them made a relation: only the name match is left.
    assert_eq!(relations.between("ordhead", "customer").count(), 1);
}

#[test]
fn a_file_that_does_not_parse_gives_a_warning_and_no_entry() {
    let (overrides, warnings) = overrides_in("/w", "[[confirm]]\nfrom = \"a\"\n");
    assert!(overrides.is_empty());
    assert_eq!(warnings.len(), 1);
    assert!(
        warnings[0].starts_with("oxabl-relations.toml:"),
        "{warnings:?}"
    );
    let (none, quiet) = read_overrides(&InMemoryFileSystem::new(), Path::new("/w"));
    assert!(none.is_empty() && quiet.is_empty());
}

#[test]
fn an_overrides_list_past_the_bound_is_cut_with_a_warning() {
    let mut text = String::new();
    for _ in 0..10_001 {
        text.push_str("[[reject]]\nfrom = \"a\"\nto = \"b\"\nfields = [[\"x\", \"y\"]]\n");
    }
    let (overrides, warnings) = overrides_in("/w", &text);
    assert_eq!(overrides.reject.len(), 10_000);
    assert_eq!(warnings.len(), 1);
    assert!(warnings[0].contains("10001") && warnings[0].contains("10000"));
}

/// A schema of `tables` tables of 10 fields. Table `i` has the unique key
/// `Id<i>` and a field `Id<i + 1>`: each table matches one other.
fn chain(tables: usize) -> Schema {
    let mut text = String::new();
    for i in 0..tables {
        text.push_str(&format!("ADD TABLE \"t{i}\"\n  AREA \"Data\"\n\n"));
        let mut names = vec![format!("Id{i}"), format!("Id{}", (i + 1) % tables)];
        names.extend((0..8).map(|n| format!("F{n}x{i}")));
        for (order, name) in names.iter().enumerate() {
            text.push_str(&format!(
                "ADD FIELD \"{name}\" OF \"t{i}\" AS integer\n  ORDER {}\n\n",
                (order + 1) * 10
            ));
        }
        text.push_str(&format!(
            "ADD INDEX \"Id\" ON \"t{i}\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
             INDEX-FIELD \"Id{i}\" ASCENDING\n\n"
        ));
    }
    text.push_str(".\n");
    schema_from_df(&text)
}

fn name_steps(tables: usize, label: &str) -> (usize, usize) {
    let schema = chain(tables);
    let relations = oxabl_common::test_tally::within(
        || label.to_string(),
        || Relations::infer(&schema, std::iter::empty(), &RelationOverrides::default()),
    );
    let steps = oxabl_common::test_tally::counts()
        .expect("the test-panics feature is on")
        .into_iter()
        .filter(|(held, name, _)| held == label && *name == NAME_STEP)
        .map(|(_, _, n)| n)
        .sum();
    (steps, relations.len())
}

/// The relations of one file: the name match leaves a table that the file does
/// not touch alone, so its cost does not grow with the schema.
#[test]
fn the_relations_of_a_file_cost_the_name_match_of_its_tables_only() {
    let steps_for = |tables: usize, label: &str| {
        let schema = chain(tables);
        let touched = ["t0"]
            .iter()
            .map(|name| {
                schema
                    .resolve_table(&oxabl_schema::fold_atom(name))
                    .unwrap()
            })
            .collect();
        let relations = oxabl_common::test_tally::within(
            || label.to_string(),
            || {
                Relations::infer_touching(
                    &schema,
                    std::iter::empty(),
                    &RelationOverrides::default(),
                    touched,
                )
            },
        );
        let steps: usize = oxabl_common::test_tally::counts()
            .expect("the test-panics feature is on")
            .into_iter()
            .filter(|(held, name, _)| held == label && *name == NAME_STEP)
            .map(|(_, _, n)| n)
            .sum();
        let found: Vec<(String, String)> = relations
            .all()
            .iter()
            .map(|r| (r.from.clone(), r.to.clone()))
            .collect();
        (steps, found)
    };
    let (small, small_found) = steps_for(100, "touch-100");
    let (large, large_found) = steps_for(1_000, "touch-1000");
    // `t0` matches the key of `t1` and holds the key that `t99` (or `t999`) matches.
    assert_eq!(small_found.len(), 2, "{small_found:?}");
    assert_eq!(large_found.len(), 2, "{large_found:?}");
    // Ten times the tables, the same steps: the key of `t0`, its own field and
    // the field that matches the key of `t1`.
    assert!(small > 0, "{small}");
    assert_eq!(small, large);
}

/// A confirmed relation of two tables that the file does not touch is not a
/// relation of the file.
#[test]
fn a_confirmed_relation_of_other_tables_is_not_a_relation_of_the_file() {
    let schema = chain(10);
    let (overrides, warnings) = overrides_in(
        "/w",
        "[[confirm]]\nfrom = \"t5\"\nto = \"t6\"\nfields = [[\"Id6\", \"Id6\"]]\n",
    );
    assert!(warnings.is_empty(), "{warnings:?}");
    let id = |name: &str| {
        schema
            .resolve_table(&oxabl_schema::fold_atom(name))
            .unwrap()
    };
    let relations = |touched: &[&str]| {
        Relations::infer_touching(
            &schema,
            std::iter::empty(),
            &overrides,
            touched.iter().map(|name| id(name)).collect(),
        )
    };
    assert_eq!(relations(&["t0"]).between("t5", "t6").count(), 0);
    let both = relations(&["t6"]);
    let confirmed = both.between("t5", "t6").next().unwrap();
    assert_eq!(confirmed.state, RelationState::Confirmed);
}

#[test]
fn the_name_match_costs_the_fields_and_not_the_tables_times_the_keys() {
    let (small, small_found) = name_steps(1_000, "names-1000");
    let (large, large_found) = name_steps(4_000, "names-4000");
    assert_eq!((small_found, large_found), (1_000, 4_000));
    assert!(small > 0 && large > 0, "{small} {large}");
    // Four times the tables, at most four and a half times the steps.
    assert!(
        large * 2 <= small * 9,
        "{small} steps for 1,000 tables, {large} for 4,000"
    );
}

#[test]
fn many_tables_that_match_a_few_keys_are_cut_at_the_bound() {
    // The most keys that one name may lead, and 6,300 tables with the field:
    // 50,400 pairs, over the 50,000 that are kept.
    let mut text = String::new();
    for i in 0..MAX_KEYS_PER_NAME {
        text.push_str(&format!(
            "ADD TABLE \"k{i}\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"Id\" OF \"k{i}\" AS integer\n  ORDER 10\n\n\
             ADD INDEX \"Id\" ON \"k{i}\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
             INDEX-FIELD \"Id\" ASCENDING\n\n"
        ));
    }
    for i in 0..6_300 {
        text.push_str(&format!(
            "ADD TABLE \"t{i}\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"Id\" OF \"t{i}\" AS integer\n  ORDER 10\n\n"
        ));
    }
    text.push_str(".\n");
    let schema = schema_from_df(&text);
    let relations = Relations::infer(&schema, std::iter::empty(), &RelationOverrides::default());
    assert!(relations.truncated());
    assert_eq!(relations.len(), 50_000);
}

/// `chain(tables)` with one more unique key on every table: the field `Code`,
/// which every table has. Each table is a candidate for each key of `Code`.
fn chain_with_shared_key(tables: usize) -> Schema {
    let mut text = String::new();
    for i in 0..tables {
        text.push_str(&format!("ADD TABLE \"t{i}\"\n  AREA \"Data\"\n\n"));
        let mut names = vec![
            format!("Id{i}"),
            format!("Id{}", (i + 1) % tables),
            "Code".to_string(),
        ];
        names.extend((0..7).map(|n| format!("F{n}x{i}")));
        for (order, name) in names.iter().enumerate() {
            text.push_str(&format!(
                "ADD FIELD \"{name}\" OF \"t{i}\" AS integer\n  ORDER {}\n\n",
                (order + 1) * 10
            ));
        }
        text.push_str(&format!(
            "ADD INDEX \"Id\" ON \"t{i}\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
             INDEX-FIELD \"Id{i}\" ASCENDING\n\n\
             ADD INDEX \"Code\" ON \"t{i}\"\n  AREA \"Data\"\n  UNIQUE\n  \
             INDEX-FIELD \"Code\" ASCENDING\n\n"
        ));
    }
    text.push_str(".\n");
    schema_from_df(&text)
}

fn shared_name_steps(tables: usize, label: &str) -> (usize, Relations) {
    let schema = chain_with_shared_key(tables);
    let relations = oxabl_common::test_tally::within(
        || label.to_string(),
        || Relations::infer(&schema, std::iter::empty(), &RelationOverrides::default()),
    );
    let steps = oxabl_common::test_tally::counts()
        .expect("the test-panics feature is on")
        .into_iter()
        .filter(|(held, name, _)| held == label && *name == NAME_STEP)
        .map(|(_, _, n)| n)
        .sum();
    (steps, relations)
}

#[test]
fn a_key_field_name_that_every_table_has_costs_no_more_than_the_other_names() {
    let (small, small_found) = shared_name_steps(250, "shared-250");
    let (large, large_found) = shared_name_steps(1_000, "shared-1000");
    assert!(small > 0 && large > 0, "{small} {large}");
    // Four times the tables, at most four and a half times the steps: `Code`
    // leads a key of every table and must not pair each table with each key.
    assert!(
        large * 2 <= small * 9,
        "{small} steps for 250 tables, {large} for 1,000"
    );
    // A name that leads that many keys says nothing about which table a field
    // points to: only the chain gives relations.
    assert_eq!(small_found.len(), 250);
    assert_eq!(large_found.len(), 1_000);
    assert!(large_found.all().iter().all(|r| r.pairs[0].0 != "Code"));
}

#[test]
fn a_key_name_that_few_tables_lead_stays_a_relation_for_each_table_that_has_it() {
    // One table leads the key `Code`: each of the other tables that has the
    // field points to it, however many they are.
    let mut text = String::from(
        "ADD TABLE \"head\"\n  AREA \"Data\"\n\n\
         ADD FIELD \"Code\" OF \"head\" AS integer\n  ORDER 10\n\n\
         ADD INDEX \"Code\" ON \"head\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
         INDEX-FIELD \"Code\" ASCENDING\n\n",
    );
    for i in 0..300 {
        text.push_str(&format!(
            "ADD TABLE \"t{i}\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"Code\" OF \"t{i}\" AS integer\n  ORDER 10\n\n"
        ));
    }
    text.push_str(".\n");
    let schema = schema_from_df(&text);
    let relations = Relations::infer(&schema, std::iter::empty(), &RelationOverrides::default());
    assert_eq!(relations.len(), 300);
    assert_eq!(relations.between("t7", "head").count(), 1);
}

#[test]
fn fields_of_different_types_are_no_name_match() {
    let schema = schema_from_df(
        "ADD TABLE \"head\"\n  AREA \"Data\"\n\n\
         ADD FIELD \"Num\" OF \"head\" AS integer\n  ORDER 10\n\n\
         ADD INDEX \"Num\" ON \"head\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
         INDEX-FIELD \"Num\" ASCENDING\n\n\
         ADD TABLE \"same\"\n  AREA \"Data\"\n\n\
         ADD FIELD \"Num\" OF \"same\" AS integer\n  ORDER 10\n\n\
         ADD TABLE \"wide\"\n  AREA \"Data\"\n\n\
         ADD FIELD \"Num\" OF \"wide\" AS int64\n  ORDER 10\n\n\
         ADD TABLE \"text\"\n  AREA \"Data\"\n\n\
         ADD FIELD \"Num\" OF \"text\" AS character\n  ORDER 10\n\n.\n",
    );
    let relations = Relations::infer(&schema, std::iter::empty(), &RelationOverrides::default());
    // An integer and an int64 hold the same numbers; a character does not.
    assert_eq!(relations.between("same", "head").count(), 1);
    assert_eq!(relations.between("wide", "head").count(), 1);
    assert_eq!(relations.between("text", "head").count(), 0);
}

/// Tables of the keys that one statement or several can cover: `ordline` has
/// the key `(OrdNum, LineNum)`, and `shipline` names its two fields otherwise.
const LINES: &[TableSpec<'static>] = &[
    (
        "ordline",
        &["OrdNum", "LineNum", "Qty"],
        &[("OrdLine", true, &["OrdNum", "LineNum"])],
    ),
    (
        "shipline",
        &["Ord", "Ln", "Carrier:character"],
        &[("Ord", false, &["Ord"])],
    ),
];

fn lines_of(program: &str) -> Relations {
    Shop::over(LINES, &[("a.p", program)], &[]).relations(&RelationOverrides::default())
}

#[test]
fn the_two_fields_of_a_key_in_one_statement_are_a_join_on_the_key() {
    let relations = lines_of(
        "FOR EACH ordline NO-LOCK, EACH shipline NO-LOCK \
         WHERE shipline.Ord = ordline.OrdNum AND shipline.Ln = ordline.LineNum: END.\n",
    );
    let relation = one(&relations, "shipline", "ordline");
    assert_eq!(
        relation.pairs,
        vec![
            ("Ord".to_string(), "OrdNum".to_string()),
            ("Ln".to_string(), "LineNum".to_string())
        ]
    );
    assert_eq!(kinds(relation), ["join"]);
}

#[test]
fn the_fields_of_a_key_in_two_statements_of_one_unit_are_no_join_on_the_key() {
    // Each statement compares one field of the key: no statement joins on it.
    let relations = lines_of(
        "FOR EACH ordline NO-LOCK, EACH shipline NO-LOCK WHERE shipline.Ord = ordline.OrdNum: END.\n\
         FOR EACH ordline NO-LOCK, EACH shipline NO-LOCK WHERE shipline.Ln = ordline.LineNum: END.\n",
    );
    assert_eq!(
        relations.between("shipline", "ordline").count(),
        0,
        "{:?}",
        relations.all()
    );
}

#[test]
fn a_statement_of_a_nested_block_does_not_take_the_comparisons_of_its_block() {
    // The inner `FOR EACH` sits in the outer one, over the same two tables.
    let relations = lines_of(
        "FOR EACH ordline NO-LOCK, EACH shipline NO-LOCK WHERE shipline.Ord = ordline.OrdNum:\n\
         FOR EACH ordline NO-LOCK, EACH shipline NO-LOCK WHERE shipline.Ln = ordline.LineNum: END.\n\
         END.\n",
    );
    assert_eq!(
        relations.between("shipline", "ordline").count(),
        0,
        "{:?}",
        relations.all()
    );
}

#[test]
fn an_include_that_three_roots_expand_is_one_evidence_of_one_written_join() {
    let roots = [("a.p", "{j.i}"), ("b.p", "{j.i}"), ("c.p", "{j.i}")];
    let shop = Shop::over(SHOP, &roots, &[("j.i", REF_JOIN)]);
    let relations = shop.relations(&RelationOverrides::default());
    let relation = relations
        .between("ordhead", "customer")
        .find(|r| r.pairs[0].0 == "Ref")
        .unwrap_or_else(|| panic!("{:?}", relations.all()));
    assert_eq!(relation.evidence_count, 1, "{relation:?}");
    assert_eq!(relation.confidence, 300);
    // The root that is kept is the first by name, whatever the order of the pass.
    let Some(Evidence::Join { place }) = relation.evidence.first() else {
        panic!("{:?}", relation.evidence);
    };
    assert!(place.place.include);
    assert_eq!(place.place.path.file_name().unwrap(), "j.i");
    assert_eq!(place.root.file_name().unwrap(), "a.p");
}

#[test]
fn two_joins_written_in_an_include_and_in_a_root_are_two_evidences() {
    // The same text in two files is two written joins.
    let roots = [("a.p", REF_JOIN), ("b.p", "{j.i}")];
    let shop = Shop::over(SHOP, &roots, &[("j.i", REF_JOIN)]);
    let relations = shop.relations(&RelationOverrides::default());
    let relation = relations
        .between("ordhead", "customer")
        .find(|r| r.pairs[0].0 == "Ref")
        .unwrap();
    assert_eq!(relation.evidence_count, 2, "{relation:?}");
}

#[test]
fn two_phrases_of_one_statement_on_two_buffers_of_one_table_are_no_join_on_the_key() {
    // `ordline` and its buffer `b2` are two phrases of one `FOR`. Each phrase
    // compares one field of the key with the same table: no phrase holds both.
    let relations = lines_of(
        "DEFINE BUFFER b2 FOR ordline.\n\
         FOR EACH shipline NO-LOCK, EACH ordline NO-LOCK WHERE ordline.OrdNum = shipline.Ord, \
         EACH b2 NO-LOCK WHERE b2.LineNum = shipline.Ln: END.\n",
    );
    assert_eq!(
        relations.between("shipline", "ordline").count(),
        0,
        "{:?}",
        relations.all()
    );
}

/// A class with a superclass that is not read: its `customer` and `ordhead`
/// can be temp-tables of the superclass, so a join of them is no evidence of a
/// relation of the schema tables.
#[test]
fn the_joins_of_a_class_with_an_unread_base_class_are_no_evidence() {
    let class = |statement: &str| {
        format!(
            "CLASS H INHERITS Missing.Base:\n  METHOD PUBLIC VOID Run():\n    {statement}\n  \
             END METHOD.\nEND CLASS.\n"
        )
    };
    let has = |relations: &Relations, kind: &str| {
        relations
            .between("ordhead", "customer")
            .any(|relation| kinds(relation).contains(&kind))
    };
    for (statement, kind) in [
        (
            "FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.",
            "of",
        ),
        (REF_JOIN.trim_end(), "join"),
    ] {
        let relations = plain(&[("H.cls", &class(statement))]);
        assert!(!has(&relations, kind), "{kind}: {relations:?}");
        // The control: a class that inherits nothing gives the evidence.
        let own = format!(
            "CLASS H:\n  METHOD PUBLIC VOID Run():\n    {statement}\n  END METHOD.\nEND CLASS.\n"
        );
        let relations = plain(&[("H.cls", &own)]);
        assert!(has(&relations, kind), "{kind}: {relations:?}");
    }
}

const CUSTOMER: TableSpec<'static> = (
    "customer",
    &["CustNum", "CustName:character"],
    &[("CustNum", true, &["CustNum"])],
);

/// `customer` is in both databases and `ordhead` in `dbb` only.
fn two_databases() -> Shop {
    Shop::databases(
        &[CUSTOMER],
        &[
            CUSTOMER,
            (
                "ordhead",
                &["OrdNum", "CustNum"],
                &[("OrdNum", true, &["OrdNum"])],
            ),
        ],
        &[(
            "join.p",
            "FOR EACH dbb.ordhead NO-LOCK, EACH dba.customer NO-LOCK\n\
             WHERE dba.customer.CustNum = dbb.ordhead.CustNum: END.\n",
        )],
    )
}

#[test]
fn a_join_of_two_databases_is_a_relation_that_names_both() {
    let relations = two_databases().relations(&RelationOverrides::default());
    let joined = one(&relations, "dbb.ordhead", "dba.customer");
    assert_eq!(
        (joined.from.as_str(), joined.to.as_str()),
        ("dbb.ordhead", "dba.customer")
    );
    assert_eq!(kinds(joined), ["join", "name-match"]);
    // The table of the same name in the other database has the name match only.
    let other = one(&relations, "dbb.ordhead", "dbb.customer");
    assert_eq!(kinds(other), ["name-match"]);
    // A bare name is no name of a relation.
    assert_eq!(relations.of_table("customer").count(), 0);
}

#[test]
fn an_entry_names_a_table_of_two_databases_with_its_database() {
    let (overrides, parse) = overrides_in(
        "/w",
        "[[confirm]]\nfrom = \"DBB.ordhead\"\nto = \"dba.customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n\n\
         [[reject]]\nfrom = \"ordhead\"\nto = \"dbb.customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n",
    );
    assert!(parse.is_empty(), "{parse:?}");
    let relations = two_databases().relations(&overrides);
    assert!(
        relations.warnings().is_empty(),
        "{:?}",
        relations.warnings()
    );
    let confirmed = one(&relations, "dbb.ordhead", "dba.customer");
    assert_eq!(confirmed.state, RelationState::Confirmed);
    // `ordhead` is in one database, so its name alone names it.
    let rejected = one(&relations, "dbb.ordhead", "dbb.customer");
    assert_eq!(rejected.state, RelationState::Rejected);
}

#[test]
fn an_entry_whose_name_two_databases_hold_is_a_warning_and_ignored() {
    let (overrides, parse) = overrides_in(
        "/w",
        "[[confirm]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n\n\
         [[confirm]]\nfrom = \"xx.ordhead\"\nto = \"dba.customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n\n\
         [[confirm]]\nfrom = \"dba.ordhead\"\nto = \"dba.customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n",
    );
    assert!(parse.is_empty(), "{parse:?}");
    let relations = two_databases().relations(&overrides);
    let warnings = relations.warnings();
    assert_eq!(warnings.len(), 3, "{warnings:?}");
    assert!(
        warnings[0].contains("`customer` is in more than one database; write it as `dba.customer`"),
        "{warnings:?}"
    );
    assert!(warnings[1].contains("unknown table `xx.ordhead`"));
    assert!(warnings[2].contains("unknown table `dba.ordhead`"));
    assert!(
        relations
            .all()
            .iter()
            .all(|relation| relation.state == RelationState::Inferred)
    );
}

#[test]
fn a_report_of_one_table_reads_its_database() {
    let shop = two_databases();
    let relations = shop.relations(&RelationOverrides::default());
    let view = relations.view(&shop.schema, Some("ordhead")).unwrap();
    assert_eq!(view.table.as_deref(), Some("dbb.ordhead"));
    assert_eq!(view.rows.len(), 2);
    let view = relations.view(&shop.schema, Some("dba.customer")).unwrap();
    assert_eq!(view.table.as_deref(), Some("dba.customer"));
    assert!(
        view.rows
            .iter()
            .all(|r| r.from == "dba.customer" || r.to == "dba.customer")
    );
    // Two databases hold the name, so it means no table.
    assert!(relations.view(&shop.schema, Some("customer")).is_none());
}
