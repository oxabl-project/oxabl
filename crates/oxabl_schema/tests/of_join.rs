//! The fields of an `OF` join: the unique index of one table that the other
//! table has all fields of, and nothing when the compiler would refuse the
//! join (more than one such index).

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
