//! `extent-out-of-range` lint (LINT0007).
//!
//! Fires on a constant subscript of a database field that the schema says is
//! out of range: `0` or a negative number, a number above the field's
//! `EXTENT`, or any subscript on a field that has no `EXTENT`.
//!
//! # Why
//!
//! ABL arrays start at 1. The compiler refuses a literal subscript outside
//! `1 TO extent` with error 367 (`Array subscript is less than 1 or greater
//! than extent`), and a subscript on a field with no `EXTENT` with error 13809
//! (`... is not an ABL array or an indexed property, therefore using a
//! subscript is not valid`). The schema holds the extent of every field, and a
//! constant subscript needs no flow analysis, so the check is exact.
//!
//! ```abl
//! /* Customer.Phone has EXTENT 3 */
//! cPhone = Customer.Phone[0].
//! cPhone = Customer.Phone[4].
//! cPhone = Customer.Name[1].
//! ```
//!
//! # What is not reported
//!
//! - A file with no schema loaded.
//! - A subscript that is not an integer constant (`Customer.Phone[i]`): its
//!   value is not known here. The compiler accepts it, and a bad value fails at
//!   run time with error 26 (`Array subscript n is out of range`).
//! - A field with a dynamic extent (`EXTENT 0` in the schema): any positive
//!   subscript may be valid at run time. `0` and a negative number are still
//!   reported, because they are never valid.
//! - Variables, parameters, properties and temp-table fields declared with
//!   their own type. Only a field of a database table is judged; the
//!   declaration of a variable is in the file, and `type-mismatch-assignment`
//!   handles its types. A bare field of a temp-table declared `LIKE` a database
//!   table is judged: `LIKE` copies `EXTENT`, and the semantic pass resolves
//!   the bare name to the database field. A qualified name (`tt.arr`) is not
//!   typed yet, so it is not judged.

use oxabl_ast::{AstPools, ExprId, Expression, ExpressionKind, Literal, NodeId, StmtList};
use oxabl_common::Diagnostic;
use oxabl_semantic::{AnalysisContext, Resolution, ResolvedType, Semantic, SymbolKind};

use super::LINT0007;
use super::syntactic::file_span;
use crate::shared::RunShared;

const HELP_RANGE: &str = "The compiler refuses this subscript (error 367): an array \
                          subscript runs from 1 to the EXTENT of the field. Use a subscript \
                          inside that range.";
const HELP_SCALAR: &str = "The compiler refuses a subscript on a field with no EXTENT \
                           (error 13809). Remove the subscript, or check that the schema is \
                           the right one.";

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// [`run`] with the expression index that the run shares.
pub fn check(
    program: StmtList,
    sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    if !ctx.schema_loaded {
        return Vec::new();
    }
    let mut v = Subscripts {
        sem,
        ctx,
        diags: Vec::new(),
    };
    for &id in &shared.expressions(program, ctx).subscripts {
        v.expression(ctx.pools.expr(id));
    }
    v.diags
}

struct Subscripts<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
}

/// What the schema says about the array operand of a subscript.
enum Shape {
    /// An `EXTENT n` field; `None` is a dynamic extent.
    Array(Option<u32>),
    /// A field with no `EXTENT`.
    Scalar,
}

/// Why a constant subscript is out of range.
enum Problem {
    NoExtent,
    BelowOne,
    Above(u32),
}

impl Problem {
    fn of(shape: &Shape, value: i64) -> Option<Problem> {
        match shape {
            Shape::Scalar => Some(Problem::NoExtent),
            Shape::Array(_) if value < 1 => Some(Problem::BelowOne),
            Shape::Array(Some(extent)) if value > i64::from(*extent) => {
                Some(Problem::Above(*extent))
            }
            Shape::Array(_) => None,
        }
    }

    fn message(&self, name: &str, value: i64) -> String {
        match self {
            Problem::NoExtent => {
                format!("field `{name}` has no EXTENT, so the subscript `{value}` is not allowed")
            }
            Problem::BelowOne => {
                format!("subscript `{value}` of field `{name}` is below 1, the first element")
            }
            Problem::Above(extent) => {
                format!("subscript `{value}` of field `{name}` is above its EXTENT of {extent}")
            }
        }
    }

    fn help(&self) -> &'static str {
        match self {
            Problem::NoExtent => HELP_SCALAR,
            Problem::BelowOne | Problem::Above(_) => HELP_RANGE,
        }
    }
}

impl Subscripts<'_> {
    fn expression(&mut self, expr: &Expression) {
        let ExpressionKind::ArrayAccess { array, index } = &expr.kind else {
            return;
        };
        let pools = self.ctx.pools;
        let Some(value) = constant_integer(pools, *index) else {
            return;
        };
        let Some(shape) = self.field_shape(*array) else {
            return;
        };
        let Some(name) = field_name(pools, *array) else {
            return;
        };
        let Some(problem) = Problem::of(&shape, value) else {
            return;
        };
        let span = pools.expr(*index).span;
        self.diags.push(
            Diagnostic::error(
                LINT0007,
                problem.message(name, value),
                file_span(self.ctx, span),
            )
            .with_help(problem.help().to_string()),
        );
    }
}

impl Subscripts<'_> {
    /// The schema shape of `array` when it is a database field, else `None`.
    fn field_shape(&self, array: ExprId) -> Option<Shape> {
        let expr = self.ctx.pools.expr(array);
        let Some(Resolution::Resolved(sym)) = self.sem.references.get(expr.id) else {
            return None;
        };
        let symbol = self.sem.symbols.get(*sym);
        // A synthesized schema field has no declaring node in this file.
        if symbol.kind != SymbolKind::Field || symbol.declaration != NodeId::DUMMY {
            return None;
        }
        match symbol.data_type.as_ref()? {
            ResolvedType::Array { extent, .. } => Some(Shape::Array(*extent)),
            ResolvedType::Primitive(_) => Some(Shape::Scalar),
            _ => None,
        }
    }
}

/// The field's own name as written, for the message.
fn field_name(pools: &AstPools, array: ExprId) -> Option<&str> {
    match &pools.expr(array).kind {
        ExpressionKind::FieldAccess { field: name, .. } | ExpressionKind::Identifier(name) => {
            Some(pools.ident(*name))
        }
        _ => None,
    }
}

/// The value of an integer literal, or of a minus sign in front of one.
fn constant_integer(pools: &AstPools, index: ExprId) -> Option<i64> {
    match &pools.expr(index).kind {
        ExpressionKind::Literal(Literal::Integer(lit)) => Some(lit.value),
        ExpressionKind::Negate(inner) => match &pools.expr(*inner).kind {
            ExpressionKind::Literal(Literal::Integer(lit)) => lit.value.checked_neg(),
            _ => None,
        },
        _ => None,
    }
}
