//! DF013 `delta-drops-used-object`: a `DROP` or `RENAME` of an object that the
//! workspace uses is reported at the name of the object, with the places that
//! the uses answer gives. The rule is silent when the uses are not known.

use std::cell::RefCell;

use oxabl_common::{Diagnostic, Severity};
use oxabl_lint::{DF013, DfInput, Registry, SchemaObject, SchemaUses};

use super::df_engine::{at, fixture, schema_group_on};

const BASE: &str = "\
ADD TABLE \"customer\"
  AREA \"Schema Area\"

ADD FIELD \"CustNum\" OF \"customer\" AS integer
  POSITION 2

ADD FIELD \"Region\" OF \"customer\" AS character
  POSITION 3

ADD INDEX \"CustNum\" ON \"customer\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING

ADD INDEX \"Region\" ON \"customer\"
  INDEX-FIELD \"Region\" ASCENDING

ADD SEQUENCE \"NextCust\"
  INITIAL 0

.
";

/// A uses answer that knows `known` objects, each with its places, and records
/// what it was asked.
struct Fake {
    known: Vec<(String, Vec<&'static str>)>,
    asked: RefCell<Vec<(String, usize)>>,
}

impl Fake {
    fn new(known: &[(&str, &[&'static str])]) -> Fake {
        Fake {
            known: known
                .iter()
                .map(|(key, places)| ((*key).to_string(), places.to_vec()))
                .collect(),
            asked: RefCell::default(),
        }
    }
}

fn key(object: &SchemaObject<'_>) -> String {
    match object {
        SchemaObject::Table(name) => format!("table {name}"),
        SchemaObject::Field { table, name } => format!("field {table}.{name}"),
        SchemaObject::Index { table, name } => format!("index {table}.{name}"),
        SchemaObject::Sequence(name) => format!("sequence {name}"),
    }
}

impl SchemaUses for Fake {
    fn breaking_uses(
        &self,
        _: Option<&str>,
        _: &SchemaObject<'_>,
        _: usize,
    ) -> (Vec<String>, usize) {
        (Vec::new(), 0)
    }

    fn index_chosen(&self, _: Option<&str>, _: &str, _: &str) -> Option<bool> {
        None
    }

    fn object_uses(
        &self,
        _: Option<&str>,
        objects: &[SchemaObject<'_>],
        limit: usize,
    ) -> Vec<Option<(Vec<String>, usize)>> {
        objects
            .iter()
            .map(|object| self.one(object, limit))
            .collect()
    }
}

impl Fake {
    fn one(&self, object: &SchemaObject<'_>, limit: usize) -> Option<(Vec<String>, usize)> {
        let key = key(object);
        self.asked.borrow_mut().push((key.clone(), limit));
        let (_, places) = self.known.iter().find(|(known, _)| *known == key)?;
        Some((
            places
                .iter()
                .take(limit)
                .map(|p| (*p).to_string())
                .collect(),
            places.len(),
        ))
    }
}

/// An implementation that predates `object_uses`: only the two older methods.
struct Old;

impl SchemaUses for Old {
    fn breaking_uses(
        &self,
        _: Option<&str>,
        _: &SchemaObject<'_>,
        _: usize,
    ) -> (Vec<String>, usize) {
        (Vec::new(), 0)
    }

    fn index_chosen(&self, _: Option<&str>, _: &str, _: &str) -> Option<bool> {
        Some(true)
    }
}

/// The DF013 findings of the delta `text` after `BASE`, with `uses`.
fn found(text: &str, uses: Option<&dyn SchemaUses>) -> Vec<Diagnostic> {
    let fixture = fixture(&[BASE], text);
    let input = DfInput {
        uses,
        ..fixture.input()
    };
    Registry::builtin()
        .run_df(&input, &schema_group_on())
        .into_iter()
        .filter(|d| d.code.0 == DF013)
        .collect()
}

fn delta(directive: &str) -> String {
    format!("{directive}\n\n.\n")
}

const PLACES: &[&str] = &["a.p:12", "b.p:7", "c.p:3", "d.p:1"];

fn everything() -> Fake {
    Fake::new(&[
        ("table customer", PLACES),
        ("field customer.Region", PLACES),
        ("index customer.Region", PLACES),
        ("sequence NextCust", PLACES),
    ])
}

// One case for each form of a DROP and a RENAME that the rule judges.

#[test]
fn each_form_of_drop_and_rename_is_judged_at_the_old_name() {
    let forms: [(&str, &str, &str); 8] = [
        (
            "DROP TABLE \"customer\"",
            "\"customer\"",
            "`DROP TABLE \"customer\"` drops a table that 4 places of the code use",
        ),
        (
            "DROP FIELD \"Region\" OF \"customer\"",
            "\"Region\"",
            "`DROP FIELD \"Region\" OF \"customer\"` drops a field that 4 places of the code use",
        ),
        (
            "DROP INDEX \"Region\" ON \"customer\"",
            "\"Region\"",
            "`DROP INDEX \"Region\" ON \"customer\"` drops an index that 4 searches of the code choose",
        ),
        (
            "DROP SEQUENCE \"NextCust\"",
            "\"NextCust\"",
            "`DROP SEQUENCE \"NextCust\"` drops a sequence that 4 files of the code use",
        ),
        (
            "RENAME TABLE \"customer\" TO \"client\"",
            "\"customer\"",
            "`RENAME TABLE \"customer\" TO \"client\"` renames a table that 4 places of the code use",
        ),
        (
            "RENAME FIELD \"Region\" OF \"customer\" TO \"Area\"",
            "\"Region\"",
            "`RENAME FIELD \"Region\" OF \"customer\" TO \"Area\"` renames a field that 4 places of the code use",
        ),
        (
            "RENAME INDEX \"Region\" TO \"Area\" ON \"customer\"",
            "\"Region\"",
            "`RENAME INDEX \"Region\" TO \"Area\" ON \"customer\"` renames an index that 4 searches of the code choose",
        ),
        (
            "RENAME SEQUENCE \"NextCust\" TO \"NextClient\"",
            "\"NextCust\"",
            "`RENAME SEQUENCE \"NextCust\" TO \"NextClient\"` renames a sequence that 4 files of the code use",
        ),
    ];
    for (directive, place, message) in forms {
        let text = delta(directive);
        let fake = everything();
        let hits = found(&text, Some(&fake));
        assert_eq!(hits.len(), 1, "{directive}: {hits:?}");
        assert_eq!(at(&text, &hits[0]), place, "{directive}");
        assert!(
            hits[0].message.starts_with(message),
            "{directive}: {}",
            hits[0].message
        );
        assert!(
            hits[0].message.ends_with(", such as a.p:12, b.p:7, c.p:3"),
            "{}",
            hits[0].message
        );
        assert_eq!(hits[0].severity, Severity::Warning);
    }
}

#[test]
fn the_rule_asks_about_the_names_as_the_directive_writes_them() {
    let text = delta("DROP FIELD \"Region\" OF \"customer\"");
    let fake = everything();
    found(&text, Some(&fake));
    // The names are those of the directive, and the limit is the three places
    // that a message shows.
    assert_eq!(
        *fake.asked.borrow(),
        [("field customer.Region".to_string(), 3)]
    );
    // A doubled quote is one quote, as the loader reads it.
    let text = delta("DROP SEQUENCE \"Next\"\"Cust\"");
    let fake = Fake::new(&[("sequence Next\"Cust", &["a.p:1"])]);
    let hits = found(&text, Some(&fake));
    assert_eq!(hits.len(), 1, "{hits:?}");
    assert!(
        hits[0].message.starts_with(
            "`DROP SEQUENCE \"Next\"\"Cust\"` drops a sequence that 1 file of the code uses"
        ),
        "{}",
        hits[0].message
    );
}

#[test]
fn a_count_of_one_is_singular() {
    let text = delta("DROP INDEX \"Region\" ON \"customer\"");
    let fake = Fake::new(&[("index customer.Region", &["a.p:12"])]);
    let hits = found(&text, Some(&fake));
    assert_eq!(hits.len(), 1);
    assert_eq!(
        hits[0].message,
        "`DROP INDEX \"Region\" ON \"customer\"` drops an index that 1 search of the code \
         chooses, such as a.p:12"
    );
}

#[test]
fn more_uses_than_places_shown_are_counted() {
    let text = delta("DROP TABLE \"customer\"");
    let many: Vec<&'static str> = vec!["a.p:1"; 40];
    let fake = Fake::new(&[("table customer", many.as_slice())]);
    let hits = found(&text, Some(&fake));
    assert_eq!(hits.len(), 1);
    assert!(
        hits[0]
            .message
            .contains("that 40 places of the code use, such as a.p:1, a.p:1, a.p:1"),
        "{}",
        hits[0].message
    );
    assert!(
        !hits[0].message.contains("a.p:1, a.p:1, a.p:1,"),
        "{}",
        hits[0].message
    );
}

// Silence: what the rule cannot say, it does not say.

#[test]
fn with_no_uses_the_rule_is_silent() {
    // The control: the same delta with uses gives a finding.
    let text = delta("DROP FIELD \"Region\" OF \"customer\"");
    assert_eq!(found(&text, Some(&everything())).len(), 1);
    assert!(found(&text, None).is_empty());
}

#[test]
fn an_object_that_the_answer_does_not_know_gives_no_finding() {
    // `None` from `object_uses` is "not known", whatever else the answer says.
    let text = delta("DROP FIELD \"Region\" OF \"customer\"");
    let fake = Fake::new(&[("field customer.CustNum", &["a.p:1"])]);
    assert!(found(&text, Some(&fake)).is_empty());
    assert_eq!(fake.asked.borrow().len(), 1, "the rule did ask");
}

#[test]
fn an_implementation_without_object_uses_leaves_the_rule_silent() {
    let text = delta("DROP FIELD \"Region\" OF \"customer\"");
    assert!(found(&text, Some(&Old)).is_empty());
    // The same file reports as soon as the answer knows the uses.
    assert_eq!(found(&text, Some(&everything())).len(), 1);
}

#[test]
fn a_count_of_zero_gives_no_finding_whatever_the_gaps() {
    // A pass with a gap answers `Some((no places, 0))`: it cannot say "used".
    let text = delta("DROP FIELD \"Region\" OF \"customer\"");
    let gap = Fake::new(&[("field customer.Region", &[])]);
    assert!(found(&text, Some(&gap)).is_empty());
    assert_eq!(gap.asked.borrow().len(), 1, "the rule did ask");
    // Control: one known use in the same place reports.
    let used = Fake::new(&[("field customer.Region", &["a.p:1"])]);
    assert_eq!(found(&text, Some(&used)).len(), 1);
}

#[test]
fn an_add_an_update_and_a_change_never_fire() {
    for directive in [
        "ADD FIELD \"Area\" OF \"customer\" AS character\n  POSITION 4",
        "UPDATE FIELD \"Region\" OF \"customer\"\n  LABEL \"Region\"",
        "UPDATE TABLE \"customer\"\n  LABEL \"Customers\"",
        "UPDATE INDEX \"Region\" ON \"customer\"\n  INACTIVE",
        "UPDATE SEQUENCE \"NextCust\"\n  INITIAL 5",
    ] {
        let text = delta(directive);
        let fake = everything();
        assert!(found(&text, Some(&fake)).is_empty(), "{directive}");
        assert!(fake.asked.borrow().is_empty(), "{directive}");
    }
}

#[test]
fn each_directive_of_a_delta_is_judged() {
    let text = "\
DROP FIELD \"Region\" OF \"customer\"

DROP INDEX \"Region\" ON \"customer\"

DROP SEQUENCE \"NextCust\"

.
";
    let hits = found(text, Some(&everything()));
    let places: Vec<&str> = hits.iter().map(|d| at(text, d)).collect();
    assert_eq!(places, ["\"Region\"", "\"Region\"", "\"NextCust\""]);
}

#[test]
fn the_rule_is_in_the_schema_group_and_off_by_default() {
    let text = delta("DROP FIELD \"Region\" OF \"customer\"");
    let fixture = fixture(&[BASE], &text);
    let fake = everything();
    let input = DfInput {
        uses: Some(&fake),
        ..fixture.input()
    };
    let registry = Registry::builtin();
    let off = registry.run_df(&input, &oxabl_common::LintSeverityMap::new());
    assert!(off.iter().all(|d| d.code.0 != DF013), "{off:?}");
    let meta = registry.rule("DF013").unwrap().meta();
    assert_eq!(meta.group, "schema");
    assert_eq!(meta.name, "delta-drops-used-object");
}
