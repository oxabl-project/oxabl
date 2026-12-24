//! The fields and indexes of an [`EffectiveTable`]: what a `DEFINE TEMP-TABLE`
//! takes from its `LIKE` source, and the fields of an `OF` join. A join is by
//! the unique index of one table that the other table has all fields of, and
//! by nothing when the compiler would refuse it (more than one such index).

use oxabl_ast::StatementKind;
use oxabl_schema::{EffectiveTable, Schema, of_join_fields};

const DF: &str = r#"
ADD TABLE "customer"
ADD FIELD "CustNum" OF "customer" AS integer
ADD INDEX "CustNum" ON "customer"
  UNIQUE
  PRIMARY
  INDEX-FIELD "CustNum" ASCENDING

ADD TABLE "ordhead"
ADD FIELD "OrdNum" OF "ordhead" AS integer
ADD FIELD "CustNum" OF "ordhead" AS integer
ADD INDEX "OrdNum" ON "ordhead"
  UNIQUE
  PRIMARY
  INDEX-FIELD "OrdNum" ASCENDING
ADD INDEX "CustOrder" ON "ordhead"
  UNIQUE
  INDEX-FIELD "CustNum" ASCENDING
  INDEX-FIELD "OrdNum" ASCENDING

ADD TABLE "x"
ADD FIELD "a" OF "x" AS integer
ADD FIELD "b" OF "x" AS integer
ADD INDEX "a" ON "x"
  UNIQUE
  PRIMARY
  INDEX-FIELD "a" ASCENDING
ADD INDEX "b" ON "x"
  UNIQUE
  INDEX-FIELD "b" ASCENDING

ADD TABLE "y"
ADD FIELD "a" OF "y" AS integer
ADD FIELD "b" OF "y" AS integer
ADD INDEX "a" ON "y"
  PRIMARY
  INDEX-FIELD "a" ASCENDING

ADD TABLE "p"
ADD FIELD "a" OF "p" AS integer
ADD FIELD "b" OF "p" AS integer
ADD INDEX "a" ON "p"
  UNIQUE
  PRIMARY
  INDEX-FIELD "a" ASCENDING

ADD TABLE "q2"
ADD FIELD "a" OF "q2" AS integer
ADD FIELD "b" OF "q2" AS integer
ADD INDEX "b" ON "q2"
  UNIQUE
  PRIMARY
  INDEX-FIELD "b" ASCENDING

ADD TABLE "inact"
ADD FIELD "CustNum" OF "inact" AS integer
ADD INDEX "CustNum" ON "inact"
  UNIQUE
  INACTIVE
  INDEX-FIELD "CustNum" ASCENDING

ADD TABLE "z"
ADD FIELD "q" OF "z" AS integer
ADD INDEX "q" ON "z"
  PRIMARY
  INDEX-FIELD "q" ASCENDING
"#;

fn table(name: &str) -> EffectiveTable {
    let dir = tempfile::tempdir().expect("tempdir");
    std::fs::write(dir.path().join("a.df"), DF).expect("write");
    let (schema, diags) = Schema::from_df_dir(dir.path());
    assert!(diags.is_empty(), "{diags:?}");
    EffectiveTable::from_schema(schema.table(name).expect("table"))
}

#[test]
fn the_unique_key_of_the_other_table_is_the_join() {
    let found = of_join_fields(&table("ordhead"), &table("customer"));
    assert_eq!(found, Some(vec!["CustNum".to_string()]));
}

#[test]
fn the_unique_key_of_the_own_table_is_the_join_when_the_other_has_none() {
    let found = of_join_fields(&table("customer"), &table("ordhead"));
    assert_eq!(found, Some(vec!["CustNum".to_string()]));
}

#[test]
fn two_unique_indexes_that_the_other_table_covers_are_refused() {
    assert_eq!(of_join_fields(&table("y"), &table("x")), None);
}

#[test]
fn tables_with_no_common_unique_key_have_no_join() {
    assert_eq!(of_join_fields(&table("z"), &table("customer")), None);
}

/// OpenEdge was asked about a unique index on one side only (OF01, OF02). A
/// unique index on each side may be refused as well (error 446), and the model
/// does not guess which of the two the compiler takes.
#[test]
fn a_unique_index_on_each_side_is_not_decided() {
    assert_eq!(of_join_fields(&table("p"), &table("q2")), None);
    assert_eq!(of_join_fields(&table("q2"), &table("p")), None);
}

/// An inactive index is not known to count: OpenEdge was not asked.
#[test]
fn an_inactive_unique_index_is_not_decided() {
    assert_eq!(of_join_fields(&table("ordhead"), &table("inact")), None);
    assert_eq!(of_join_fields(&table("inact"), &table("ordhead")), None);
}

/// The source of the `LIKE` of the temp-tables below.
const SOURCE: &str = r#"
ADD TABLE "s"
ADD FIELD "k" OF "s" AS integer
ADD FIELD "n" OF "s" AS character
ADD INDEX "pk" ON "s"
  PRIMARY
  UNIQUE
  INDEX-FIELD "k" ASCENDING
ADD INDEX "byName" ON "s"
  INDEX-FIELD "n" ASCENDING
ADD INDEX "both" ON "s"
  INDEX-FIELD "k" ASCENDING
  INDEX-FIELD "n" ASCENDING
"#;

/// The fields of the temp-table that `clauses` declare `LIKE` the source, and
/// its indexes by name, each with whether it is the primary one.
fn temp_table(clauses: &str) -> (Vec<String>, Vec<(String, bool)>) {
    let dir = tempfile::tempdir().expect("tempdir");
    std::fs::write(dir.path().join("a.df"), SOURCE).expect("write");
    let (schema, diags) = Schema::from_df_dir(dir.path());
    assert!(diags.is_empty(), "{diags:?}");
    let source = EffectiveTable::from_schema(schema.table("s").expect("table"));
    let code = format!("DEFINE TEMP-TABLE tt LIKE s {clauses}.");
    let program = oxabl_parser::try_parse(&code).expect("parses");
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let pools = &program.pools;
    let Some(StatementKind::DefineTempTable(def)) =
        program.top_level().next().map(|statement| &statement.kind)
    else {
        panic!("not a temp-table: {code}");
    };
    let table = EffectiveTable::declare(
        Some(source),
        &def.use_indexes,
        def.fields.iter().map(|field| pools.ident(field.name)),
        &def.indexes,
        &pools.names,
    );
    let indexes = table
        .indexes
        .into_iter()
        .map(|index| (index.name, index.primary))
        .collect();
    (table.fields, indexes)
}

fn indexes_of(clauses: &str) -> Vec<(String, bool)> {
    temp_table(clauses).1
}

fn named(indexes: &[(&str, bool)]) -> Vec<(String, bool)> {
    indexes
        .iter()
        .map(|&(name, primary)| (name.to_string(), primary))
        .collect()
}

#[test]
fn a_temp_table_takes_the_fields_and_indexes_of_its_source() {
    let (fields, indexes) = temp_table("FIELD extra AS integer");
    assert_eq!(fields, ["k", "n", "extra"]);
    assert_eq!(
        indexes,
        named(&[("pk", true), ("byName", false), ("both", false)])
    );
}

#[test]
fn an_own_index_without_use_index_replaces_the_inherited_ones() {
    assert_eq!(indexes_of("INDEX own n"), named(&[("own", true)]));
}

#[test]
fn use_index_takes_the_named_indexes_in_the_order_of_the_source() {
    assert_eq!(
        indexes_of("USE-INDEX BOTH AS PRIMARY USE-INDEX byname"),
        named(&[("byName", false), ("both", true)])
    );
    // With none marked, the primary index of the source stays primary.
    assert_eq!(
        indexes_of("USE-INDEX byName USE-INDEX pk"),
        named(&[("pk", true), ("byName", false)])
    );
    // When the primary index of the source is not taken, the first one is.
    assert_eq!(
        indexes_of("USE-INDEX both USE-INDEX byName"),
        named(&[("byName", true), ("both", false)])
    );
}

#[test]
fn an_own_primary_index_replaces_the_inherited_primary_index() {
    assert_eq!(
        indexes_of("USE-INDEX pk INDEX own IS PRIMARY n"),
        named(&[("pk", false), ("own", true)])
    );
    assert_eq!(
        indexes_of("USE-INDEX pk INDEX own n"),
        named(&[("pk", true), ("own", false)])
    );
}

/// The direction of an index field, of a table and of a temp-table. A field of
/// a temp-table with no direction takes that of the field before it.
#[test]
fn an_index_keeps_the_direction_of_each_field() {
    let dir = tempfile::tempdir().expect("tempdir");
    let df = "ADD TABLE \"s\"\n\
              ADD FIELD \"k\" OF \"s\" AS integer\n\
              ADD FIELD \"n\" OF \"s\" AS character\n\
              ADD INDEX \"i\" ON \"s\"\n  PRIMARY\n  \
              INDEX-FIELD \"k\" DESCENDING\n  INDEX-FIELD \"n\" ASCENDING\n";
    std::fs::write(dir.path().join("a.df"), df).expect("write");
    let (schema, diags) = Schema::from_df_dir(dir.path());
    assert!(diags.is_empty(), "{diags:?}");
    let table = EffectiveTable::from_schema(schema.table("s").expect("table"));
    assert_eq!(table.indexes[0].descending, [true, false]);

    let source = "DEFINE TEMP-TABLE t FIELD a AS INTEGER FIELD b AS INTEGER FIELD c AS INTEGER \
                  INDEX i1 a b DESCENDING c INDEX i2 a DESCENDING b ASCENDING c.";
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let Some(StatementKind::DefineTempTable(def)) = program.top_level().next().map(|s| &s.kind)
    else {
        panic!("a temp-table");
    };
    let table = EffectiveTable::declare(None, &[], [], &def.indexes, &program.pools.names);
    let directions: Vec<&[bool]> = table
        .indexes
        .iter()
        .map(|index| &index.descending[..])
        .collect();
    assert_eq!(
        directions,
        [&[false, true, true][..], &[true, false, false]]
    );
}
