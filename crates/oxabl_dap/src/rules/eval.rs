//! The value of a condition, from the values that a `Scope` reads. The evaluation never asks
//! for more than a read: a `Scope` answers a `Reference` or says why it cannot.
//!
//! The rules follow ABL where the adapter can rely on it, and refuse where it cannot:
//!
//! - `=` and `<>` with the unknown value: `? = ?` is true, and a known value is not equal to
//!   `?`. Two unknown values are equal for every comparison (`? <= ?` is true, `? < ?` is
//!   false). Any other comparison of `?` with a known value is unknown. An unknown condition does
//!   not stop.
//! - Text compares for equality only, with no regard to trailing blanks, for ASCII text. Two
//!   texts that differ only in case are an error, because the lists do not say whether the
//!   variable or the field is `CASE-SENSITIVE`. Order depends on the collation of the code page,
//!   and case on the code page too, so text with another character is compared only when it is
//!   equal byte for byte.
//! - `AND`, `OR` and `NOT` follow the three values: `false AND ?` is false, `true OR ?` is true.
//! - A number and a text, or a logical value and a number, are never compared: that is an error,
//!   and the caller does not take it as "false".

use std::cmp::Ordering;

use super::expr::{Expr, Op, Reference, Val};

/// Where the values of the references come from.
pub trait Scope {
    /// The value of a reference, or why it cannot be read.
    ///
    /// # Errors
    ///
    /// The reason that the value is not known, for the person.
    fn read(&mut self, reference: &Reference) -> Result<Val, String>;
}

/// The value of an expression.
///
/// # Errors
///
/// The reason that no value follows: a read that failed, or operands of kinds that are not
/// compared.
pub fn value(expr: &Expr, scope: &mut dyn Scope) -> Result<Val, String> {
    match expr {
        Expr::Literal(value) => Ok(value.clone()),
        Expr::Ref(reference) => scope.read(reference),
        Expr::Not(inner) => {
            let inner = logical(&value(inner, scope)?, "NOT")?;
            Ok(from_tri(inner.map(|truth| !truth)))
        }
        Expr::And(left, right) => {
            let left = logical(&value(left, scope)?, "AND")?;
            // A false left side decides with no read of the right one.
            if left == Some(false) {
                return Ok(Val::Logical(false));
            }
            let right = logical(&value(right, scope)?, "AND")?;
            Ok(from_tri(match (left, right) {
                (_, Some(false)) => Some(false),
                (Some(true), Some(true)) => Some(true),
                _ => None,
            }))
        }
        Expr::Or(left, right) => {
            let left = logical(&value(left, scope)?, "OR")?;
            if left == Some(true) {
                return Ok(Val::Logical(true));
            }
            let right = logical(&value(right, scope)?, "OR")?;
            Ok(from_tri(match (left, right) {
                (_, Some(true)) => Some(true),
                (Some(false), Some(false)) => Some(false),
                _ => None,
            }))
        }
        Expr::Compare(op, left, right) => {
            let left = value(left, scope)?;
            let right = value(right, scope)?;
            compare(*op, &left, &right).map(from_tri)
        }
    }
}

/// Whether a condition holds. The unknown value does not hold.
///
/// # Errors
///
/// As `value`, and a condition that is not a logical value.
pub fn holds(expr: &Expr, scope: &mut dyn Scope) -> Result<bool, String> {
    match value(expr, scope)? {
        Val::Logical(truth) => Ok(truth),
        Val::Unknown => Ok(false),
        other => Err(format!(
            "the condition is {}, not a logical value",
            other.kind()
        )),
    }
}

fn from_tri(truth: Option<bool>) -> Val {
    truth.map_or(Val::Unknown, Val::Logical)
}

fn logical(value: &Val, operator: &str) -> Result<Option<bool>, String> {
    match value {
        Val::Logical(truth) => Ok(Some(*truth)),
        Val::Unknown => Ok(None),
        other => Err(format!(
            "{operator} needs logical values, and one is {}",
            other.kind()
        )),
    }
}

fn apply(op: Op, order: Ordering) -> bool {
    match op {
        Op::Eq => order == Ordering::Equal,
        Op::Ne => order != Ordering::Equal,
        Op::Lt => order == Ordering::Less,
        Op::Gt => order == Ordering::Greater,
        Op::Le => order != Ordering::Greater,
        Op::Ge => order != Ordering::Less,
    }
}

fn compare(op: Op, left: &Val, right: &Val) -> Result<Option<bool>, String> {
    match (left, right) {
        // Two unknown values are equal, as ABL has it (`? <= ?` and `? >= ?` are true, `? < ?`
        // and `? > ?` are false: seen on 12.8).
        (Val::Unknown, Val::Unknown) => Ok(Some(matches!(op, Op::Eq | Op::Le | Op::Ge))),
        (Val::Unknown, _) | (_, Val::Unknown) => Ok(match op {
            Op::Eq => Some(false),
            Op::Ne => Some(true),
            _ => None,
        }),
        (Val::Num(left), Val::Num(right)) => Ok(Some(apply(op, left.compare(*right)))),
        (Val::Text(left), Val::Text(right)) => compare_text(op, left, right).map(Some),
        (Val::Logical(left), Val::Logical(right)) => match op {
            Op::Eq => Ok(Some(left == right)),
            Op::Ne => Ok(Some(left != right)),
            _ => Err("logical values are compared with = and <> only".to_string()),
        },
        (left, right) => Err(format!("{} is compared with {}", left.kind(), right.kind())),
    }
}

fn compare_text(op: Op, left: &str, right: &str) -> Result<bool, String> {
    let equal = match (op, left == right) {
        (Op::Eq | Op::Ne, true) => true,
        (Op::Eq | Op::Ne, false) => {
            if !(left.is_ascii() && right.is_ascii()) {
                return Err(
                    "text with a character outside ASCII is compared only when it is equal: \
                     case and collation depend on the code page"
                        .to_string(),
                );
            }
            let (left, right) = (left.trim_end_matches(' '), right.trim_end_matches(' '));
            if left == right {
                true
            } else if left.eq_ignore_ascii_case(right) {
                // The lists do not say that a variable or a field is CASE-SENSITIVE, and the
                // answer of ABL depends on it. A guess of "equal" or "not equal" could hide a stop.
                return Err(
                    "the two texts differ only in case, and the result depends on whether the \
                     variable or field is CASE-SENSITIVE, which the AVM does not say"
                        .to_string(),
                );
            } else {
                false
            }
        }
        _ => {
            return Err(
                "text is compared with = and <> only: the order depends on the code page"
                    .to_string(),
            );
        }
    };
    Ok(if op == Op::Eq { equal } else { !equal })
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::super::expr::{Num, parse};
    use super::*;

    #[derive(Default)]
    struct Values {
        known: HashMap<String, Val>,
        reads: Vec<String>,
    }

    impl Scope for Values {
        fn read(&mut self, reference: &Reference) -> Result<Val, String> {
            let name = reference.to_string().to_ascii_lowercase();
            self.reads.push(name.clone());
            self.known
                .get(&name)
                .cloned()
                .ok_or_else(|| format!("{name} has no value"))
        }
    }

    fn num(text: &str) -> Val {
        Val::Num(Num::parse(text).unwrap())
    }

    fn scope() -> Values {
        let mut values = Values::default();
        for (name, value) in [
            ("icount", num("3")),
            ("drate", num("2.5")),
            ("ctag", Val::Text("Beta  ".into())),
            ("lflag", Val::Logical(true)),
            ("iunknown", Val::Unknown),
            ("cunicode", Val::Text("caf\u{e9}".into())),
            ("tt.num", num("7")),
        ] {
            values.known.insert(name.to_string(), value);
        }
        values
    }

    fn run(text: &str) -> Result<bool, String> {
        holds(&parse(text).unwrap(), &mut scope())
    }

    #[test]
    fn numbers_logical_values_and_text_compare() {
        for (text, expected) in [
            ("iCount = 3", true),
            ("iCount <> 3", false),
            ("iCount > 2 AND iCount <= 3", true),
            ("iCount GE 4", false),
            ("dRate = 2.50", true),
            ("dRate < iCount", true),
            ("iCount = 3.0", true),
            ("lFlag", true),
            ("lFlag = yes", true),
            ("lFlag = no", false),
            ("NOT lFlag", false),
            ("tt.num = 7", true),
            ("cTag = \"Beta\"", true),
            ("cTag <> \"Beta\"", false),
            ("cTag = \"gamma\"", false),
            ("cTag <> \"gamma\"", true),
            ("cUnicode = \"caf\u{e9}\"", true),
            ("(iCount = 1 OR iCount = 3) AND NOT lFlag = no", true),
        ] {
            assert_eq!(run(text), Ok(expected), "{text}");
        }
    }

    #[test]
    fn the_unknown_value_follows_the_rules_of_abl() {
        for (text, expected) in [
            ("iUnknown = ?", Ok(true)),
            ("iUnknown <> ?", Ok(false)),
            ("iCount = ?", Ok(false)),
            ("iCount <> ?", Ok(true)),
            ("iUnknown = 5", Ok(false)),
            ("iUnknown <> 5", Ok(true)),
            // An ordering with `?` is unknown, and an unknown condition does not hold.
            ("iUnknown < 5", Ok(false)),
            ("NOT (iUnknown < 5)", Ok(false)),
            ("iUnknown < 5 OR iCount = 3", Ok(true)),
            // Two unknown values are equal: the five comparisons that hold for equal values.
            ("iUnknown <= ?", Ok(true)),
            ("iUnknown >= ?", Ok(true)),
            ("iUnknown < ?", Ok(false)),
            ("iUnknown > ?", Ok(false)),
            ("NOT (iUnknown < ?)", Ok(true)),
            ("iCount > ?", Ok(false)),
            ("iUnknown < 5 AND iCount = 3", Ok(false)),
            ("iUnknown < 5 AND iCount = 4", Ok(false)),
            ("NOT (iUnknown < 5 AND iCount = 4)", Ok(true)),
        ] {
            assert_eq!(run(text), expected, "{text}");
        }
    }

    #[test]
    fn what_cannot_be_compared_is_an_error_and_never_false() {
        for text in [
            "iCount = \"3\"",
            "cTag = 3",
            "lFlag = 1",
            "iCount AND lFlag",
            "NOT iCount",
            "iCount",
            "\"x\"",
            "cTag < \"gamma\"",
            "lFlag > no",
            "cUnicode = \"cafe\"",
            // Only the case differs: the answer depends on CASE-SENSITIVE.
            "cTag = \"beta\"",
            "cTag <> \"BETA\"",
            "nothing = 1",
        ] {
            assert!(run(text).is_err(), "{text}");
        }
    }

    #[test]
    fn a_decided_and_or_reads_no_more() {
        let mut values = scope();
        let expr = parse("iCount = 4 AND nothing = 1").unwrap();
        assert_eq!(holds(&expr, &mut values), Ok(false));
        assert_eq!(values.reads, ["icount"]);
        let mut values = scope();
        let expr = parse("iCount = 3 OR nothing = 1").unwrap();
        assert_eq!(holds(&expr, &mut values), Ok(true));
        assert_eq!(values.reads, ["icount"]);
        // The right side is read when the left one does not decide.
        let mut values = scope();
        assert!(holds(&parse("iCount = 3 AND nothing = 1").unwrap(), &mut values).is_err());
    }
}
