//! `where-fails-early` lint (DB013), group `strict.access`.
//!
//! Fires on a `WHERE` in which a test of a variable stands before an `OR` or an
//! `AND`, and the other side converts, indexes or dereferences that same
//! variable with a function that can raise.
//!
//! # Why
//!
//! A term of a `WHERE` that reads no field of the query is computed once,
//! before the search starts, whatever the other side of the `OR` or `AND` says.
//! The test on its left does not guard it. A term that reads a field is
//! computed for each record, and it is computed in the same way: a `WHERE`
//! computes both sides of an `AND` and an `OR`, so `VALID-HANDLE(tt.h)` does not
//! guard `tt.h:PRIVATE-DATA`. OpenEdge 12.8.9 raised error 76 for
//! `WHERE c = "abc" OR tt.a = INTEGER(c)` with `c` set to `"abc"`, with one
//! record in the table and with none. The same expression in an `IF` is guarded.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttOrder NO-UNDO
//!     FIELD OrderNum AS INTEGER
//!     INDEX OrderNum IS PRIMARY UNIQUE OrderNum.
//! DEFINE VARIABLE cLimit AS CHARACTER NO-UNDO.
//!
//! FOR EACH ttOrder
//!     WHERE cLimit = "all" OR ttOrder.OrderNum = INTEGER(cLimit):
//!     DISPLAY ttOrder.OrderNum.
//! END.
//! ```
//!
//! Fixed: the value is computed before the query, and the `WHERE` holds no
//! call that can raise.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttOrder NO-UNDO
//!     FIELD OrderNum AS INTEGER
//!     INDEX OrderNum IS PRIMARY UNIQUE OrderNum.
//! DEFINE VARIABLE cLimit AS CHARACTER NO-UNDO.
//! DEFINE VARIABLE iLimit AS INTEGER NO-UNDO.
//!
//! IF cLimit <> "all" THEN iLimit = INTEGER(cLimit).
//! FOR EACH ttOrder
//!     WHERE cLimit = "all" OR ttOrder.OrderNum = iLimit:
//!     DISPLAY ttOrder.OrderNum.
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! One finding for each such call. The test and the call are on the two sides of
//! one `OR` or `AND`, the test on the left. The test reads no field. The call
//! reads no field and names a variable, a parameter or a property that the test
//! names too. These are the calls that raised on OpenEdge 12.8.9, each with a
//! variable `c` that held `"abc"`, a variable `n` that held 0 and an unknown
//! object `o`:
//!
//! | Call | Error |
//! | --- | --- |
//! | `INTEGER(c)`, `INT64(c)`, `DECIMAL(c)` | 76 |
//! | `LOGICAL(c)` (also for a blank `c`) | 87 |
//! | `ENTRY(n, "a,b")`, `ENTRY(2, c)` with a blank list or a list of one entry | 560 |
//! | `ex[n]` for an array `ex` of 3 elements | 26 |
//! | `o:GetInteger("x")` for an object that is not valid | 3135 |
//! | `tt.h:PRIVATE-DATA` for a handle field `tt.h`, guarded by `VALID-HANDLE(tt.h)` | 3135, 3140 |
//!
//! The statements `FOR`, `FOR EACH` and `FIND` raised in the same way, and `FIND
//! ... NO-ERROR` found nothing and set the error status. A database table
//! raised error 76 for `FOR EACH Rec WHERE c = "abc" OR Rec.a = INTEGER(c)`
//! too. These did not raise, and are not reported:
//!
//! - an unguarded call: `INTEGER(c)` alone in a `WHERE` is a normal program;
//! - a conversion of a value that is not text: `INTEGER(d)` of a DECIMAL 3.7,
//!   `DECIMAL(n)` of an INTEGER and `LOGICAL(lf)` of a LOGICAL raised nothing.
//!   The subject must be `CHARACTER` or `LONGCHAR` for sure: a variable, a
//!   parameter, a property or a field of that type, or an expression of it. The
//!   result of a built-in function has no type in the model (`INTEGER(TRIM(c))`),
//!   so it is not judged;
//! - `ENTRY(1, c)`: with a blank `c` it raised nothing. `ENTRY(1, c)` and
//!   `ENTRY(2, c)` with `c = ?` raised nothing either, so a test of the list
//!   for `?` guards nothing and gives no finding;
//! - a call that reads a field (`INTEGER(c + STRING(tt.a))`), which is
//!   computed for each record;
//! - `INTEGER("")`, `DECIMAL("")` and `DATE("abc")`, and a test of a blank
//!   value (`c = ""`) before `INTEGER(c)` or `DECIMAL(c)`: the call raises for
//!   no value that the test keeps out;
//! - division by zero (`n = 0 OR 10 / n`);
//! - `ENTRY(i, list)` behind a test that does not bear on the position. The
//!   test must name the position (`i > 2`), or test the list for a blank value
//!   or for `NUM-ENTRIES(list)`. `DO i = 1 TO NUM-ENTRIES(c): FOR EACH tt WHERE
//!   c = "*" OR tt.s = ENTRY(i, c)` ran with a list of one entry and with a
//!   list of two and raised nothing, and so is silent, whatever the test names,
//!   when `i` is the counter of an enclosing `DO` that runs from 1 or more to
//!   `NUM-ENTRIES` of the same list with no step. `ENTRY(i, c)` with `i` = 3
//!   and the list `a,b` raised 560 behind `i > 2`;
//! - an array subscript behind a test that does not name the subscript;
//! - a handle variable (`NOT VALID-HANDLE(hv) OR hv:PRIVATE-DATA = "x"` with an
//!   unknown handle), and a method of an object that the program never tested;
//! - a `CAN-FIND` (`CAN-FIND(FIRST tt WHERE c = "abc" OR tt.a = INTEGER(c))`
//!   found no record and raised nothing);
//! - an `IF`, a `WHILE` and every other condition: they are guarded;
//! - a test on the right of the call: the call is computed before it, as before
//!   any other side.
//!
//! `OPEN QUERY` raised the same in each of its record phrases. The parser skips
//! `PRESELECT`, which raised too; the rule does not read it. A name that the file does not resolve to a variable (an
//! abbreviated field, an unread base class member) makes the call a call that
//! reads a field, and gives no finding.

use oxabl_ast::{
    AstPools, ExprId, Expression, ExpressionKind, Literal, NodeId, Span, Statement, StatementKind,
    StmtList,
};
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_semantic::{
    AnalysisContext, PrimitiveTy, Resolution, ResolvedType, Semantic, SymbolId, SymbolKind,
};
use rustc_hash::FxHashSet;

use crate::RunShared;

use super::DB013;
use super::handle_support::{quote, warning};
use super::syntactic::{Visitor, file_span, source_of, walk_expression};

/// Kebab-case rule name.
pub const NAME: &str = "where-fails-early";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A WHERE term that converts or calls a variable, computed before the search, behind a test of that variable that cannot guard it";

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// [`run`] over what a registry run shares.
pub(crate) fn check(
    program: StmtList,
    sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    if ctx.parse_recovered || !ctx.elided_includes.is_empty() {
        return Vec::new();
    }
    let mut statements = Statements {
        model: Model { sem, ctx },
        counted: Vec::new(),
        out: Vec::new(),
    };
    for stmt in shared.statement_lists(program, ctx).all(ctx.pools) {
        statements.statement(stmt);
    }
    statements.out.sort_by_key(|d| d.span.span.start);
    statements.out
}

/// The `WHERE` of each `FOR`, `FIND` and record phrase of an `OPEN QUERY`.
struct Statements<'a> {
    model: Model<'a>,
    /// The counted `DO` blocks met so far.
    counted: Vec<Counted>,
    out: Vec<Diagnostic>,
}

/// A block `DO v = 1 TO NUM-ENTRIES(list)`: inside it `ENTRY(v, list)` is
/// always a position of the list.
struct Counted {
    span: Span,
    /// The counter and the list, folded.
    var: String,
    list: String,
}

impl Statements<'_> {
    fn statement(&mut self, stmt: &Statement) {
        if let StatementKind::Do {
            loop_var: Some(var),
            from: Some(from),
            to: Some(to),
            by,
            ..
        } = &stmt.kind
            && let Some(list) = self.counted_list(*from, *to, *by)
        {
            self.counted.push(Counted {
                span: stmt.span,
                var: self.model.pools().ident(*var).to_ascii_lowercase(),
                list,
            });
        }
        let pools = self.model.ctx.pools;
        match &stmt.kind {
            StatementKind::ForEach { where_clause, .. }
            | StatementKind::Find { where_clause, .. } => self.read(stmt.span, *where_clause),
            StatementKind::OpenQuery { records, .. } => {
                for record in pools.stmts.query_records(*records) {
                    self.read(stmt.span, record.where_clause);
                }
            }
            _ => {}
        }
    }
}

impl Statements<'_> {
    /// Reports the calls of `where_clause`, of the statement at `span`.
    fn read(&mut self, span: Span, where_clause: Option<ExprId>) {
        let Some(where_clause) = where_clause else {
            return;
        };
        let counted: Vec<(&str, &str)> = self
            .counted
            .iter()
            .filter(|c| c.span.start <= span.start && span.end <= c.span.end)
            .map(|c| (c.var.as_str(), c.list.as_str()))
            .collect();
        let mut pairs = Pairs {
            model: self.model,
            counted: &counted,
            reported: Vec::new(),
            can_finds: Vec::new(),
            out: &mut self.out,
        };
        walk_expression(&mut pairs, self.model.ctx.pools, where_clause);
    }

    /// The list, folded, of a counter that runs from a literal of 1 or more to
    /// `NUM-ENTRIES(list)` with no step.
    fn counted_list(&self, from: ExprId, to: ExprId, by: Option<ExprId>) -> Option<String> {
        let pools = self.model.pools();
        let one_or_more = matches!(
            pools.expr(from).kind,
            ExpressionKind::Literal(Literal::Integer(n)) if n.value >= 1
        );
        let ExpressionKind::FunctionCall { name, arguments } = pools.expr(to).kind else {
            return None;
        };
        let [list] = pools.exprs(arguments) else {
            return None;
        };
        let ExpressionKind::Identifier(list) = pools.expr(*list).kind else {
            return None;
        };
        (one_or_more && by.is_none() && pools.ident(name).eq_ignore_ascii_case("num-entries"))
            .then(|| pools.ident(list).to_ascii_lowercase())
    }
}

/// The semantic model and the context, for reading names.
#[derive(Clone, Copy)]
struct Model<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
}

/// A variable, parameter or property that an expression names.
#[derive(Clone, Copy)]
struct Mention {
    symbol: SymbolId,
    at: Span,
}

/// What expressions name: the variables, and whether they read no field.
struct Reads {
    mentions: Vec<Mention>,
    /// Every name is a variable, a parameter, a property or a built-in, and
    /// no `CAN-FIND` or preprocessor text stands in it.
    free: bool,
}

fn is_variable(kind: SymbolKind) -> bool {
    matches!(
        kind,
        SymbolKind::Variable | SymbolKind::Parameter | SymbolKind::Property
    )
}

impl Model<'_> {
    fn pools(&self) -> &AstPools {
        self.ctx.pools
    }

    /// The symbol that the name at `expr` resolved to.
    fn symbol(&self, expr: &Expression) -> Option<(SymbolId, SymbolKind)> {
        let Some(Resolution::Resolved(sym)) = self.sem.references.get(expr.id) else {
            return None;
        };
        Some((*sym, self.sem.symbols.get(*sym).kind))
    }

    fn read(&self, ids: &[ExprId]) -> Reads {
        struct Reader<'a> {
            model: Model<'a>,
            reads: Reads,
        }
        impl Visitor for Reader<'_> {
            fn expression(&mut self, expr: &Expression) {
                match expr.kind {
                    ExpressionKind::FieldAccess { .. }
                    | ExpressionKind::CanFind { .. }
                    | ExpressionKind::IncludeReference { .. }
                    | ExpressionKind::IncludeArgReference { .. }
                    | ExpressionKind::PreprocReference(_)
                    | ExpressionKind::PreprocIf(_) => self.reads.free = false,
                    ExpressionKind::Identifier(_) => match self.model.symbol(expr) {
                        Some((symbol, kind)) if is_variable(kind) => {
                            self.reads.mentions.push(Mention {
                                symbol,
                                at: expr.span,
                            });
                        }
                        Some((_, SymbolKind::BuiltIn)) => {}
                        _ => self.reads.free = false,
                    },
                    _ => {}
                }
            }
        }
        let mut reader = Reader {
            model: *self,
            reads: Reads {
                mentions: Vec::new(),
                free: true,
            },
        };
        for &id in ids {
            walk_expression(&mut reader, self.pools(), id);
        }
        reader.reads
    }

    /// Whether the value of `expr` is `CHARACTER` or `LONGCHAR` for sure.
    fn is_text(&self, expr: ExprId) -> bool {
        let id = self.pools().expr(expr).id;
        matches!(
            self.sem.types.get(id),
            Some(ResolvedType::Primitive(
                PrimitiveTy::Character | PrimitiveTy::Longchar
            ))
        )
    }

    /// Whether `expr` names an object variable: a variable of a class type.
    fn is_object(&self, expr: ExprId) -> bool {
        let expr = self.pools().expr(expr);
        let Some((symbol, kind)) = self.symbol(expr) else {
            return false;
        };
        is_variable(kind)
            && matches!(
                self.sem.symbols.get(symbol).data_type,
                Some(ResolvedType::Class(_) | ResolvedType::Unknown)
            )
    }

    /// Whether `expr` is a field of a table: a qualified name, or a bare name
    /// that resolved to a field.
    fn is_field(&self, expr: ExprId) -> bool {
        let expr = self.pools().expr(expr);
        match expr.kind {
            ExpressionKind::FieldAccess { .. } => true,
            ExpressionKind::Identifier(_) => {
                matches!(self.symbol(expr), Some((_, SymbolKind::Field)))
            }
            _ => false,
        }
    }
}

/// How a call can raise.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Raises {
    /// `INTEGER`, `INT64` or `DECIMAL` of text that is not a number.
    Number,
    /// `LOGICAL` of text that is not `yes` or `no`.
    Logical,
    /// `ENTRY` with a position outside the list.
    Entry,
    /// An array subscript outside the array.
    Subscript,
    /// A method of an object that is not valid.
    Method,
    /// An attribute of a handle field that is not valid.
    HandleField,
}

impl Raises {
    fn error(self) -> &'static str {
        match self {
            Raises::Number => "76 when the text is not a number",
            Raises::Logical => "87 when the text is not yes or no",
            Raises::Entry => "560 when the position is outside the list",
            Raises::Subscript => "26 when the subscript is outside the array",
            Raises::Method => "3135 when the object is not valid",
            Raises::HandleField => "3135 when the handle is not valid",
        }
    }
}

/// Whether the position of `ENTRY(position, list)` is the literal 1: the first
/// entry of a blank or an unknown list is not an error.
fn first_position(pools: &AstPools, args: &[ExprId]) -> bool {
    args.first().is_some_and(|&a| {
        matches!(
            pools.expr(a).kind,
            ExpressionKind::Literal(Literal::Integer(n)) if n.value == 1
        )
    })
}

/// How the function `name` can raise, when it can.
fn function_raises(name: &str) -> Option<Raises> {
    let name = name.to_ascii_lowercase();
    let abbreviates = |full: &str| name.len() >= 3 && full.starts_with(&name);
    match name.as_str() {
        "int64" => Some(Raises::Number),
        "logical" => Some(Raises::Logical),
        "entry" => Some(Raises::Entry),
        _ if abbreviates("integer") || abbreviates("decimal") => Some(Raises::Number),
        _ => None,
    }
}

/// The `OR` and `AND` of a `WHERE`.
struct Pairs<'a> {
    model: Model<'a>,
    /// The counters and lists of the `DO` blocks around the statement.
    counted: &'a [(&'a str, &'a str)],
    /// The calls that a finding was made for.
    reported: Vec<Span>,
    /// The `CAN-FIND`s met so far: its `WHERE` raised nothing.
    can_finds: Vec<Span>,
    out: &'a mut Vec<Diagnostic>,
}

impl Visitor for Pairs<'_> {
    fn expression(&mut self, expr: &Expression) {
        match expr.kind {
            ExpressionKind::CanFind { .. } => self.can_finds.push(expr.span),
            ExpressionKind::And(left, right) | ExpressionKind::Or(left, right)
                if !self
                    .can_finds
                    .iter()
                    .any(|s| s.start <= expr.span.start && expr.span.end <= s.end) =>
            {
                self.pair(left, right);
            }
            _ => {}
        }
    }
}

impl Pairs<'_> {
    /// The calls of `right` that a test in `left` cannot guard.
    fn pair(&mut self, left: ExprId, right: ExprId) {
        let model = self.model;
        let tests = model.read(&[left]);
        let valid = valid_handles(model, left);
        // A left that reads a field is a test of the record, not a guard. The
        // test of a handle field reads it, and guards that field only.
        let variables: &[Mention] = if tests.free { &tests.mentions } else { &[] };
        if variables.is_empty() && valid.is_empty() {
            return;
        }
        let mut calls = Calls {
            model,
            left,
            counted: self.counted,
            tests: variables,
            valid: &valid,
            found: Vec::new(),
        };
        walk_expression(&mut calls, model.pools(), right);
        for found in calls.found {
            if !self.reported.contains(&found.call) {
                self.reported.push(found.call);
                self.finding(&found);
            }
        }
    }

    fn finding(&mut self, found: &Found) {
        let ctx = self.model.ctx;
        let call = quote(ctx.source, found.call);
        let name = quote(ctx.source, found.named);
        let (message, help) = if found.raises == Raises::HandleField {
            // The call reads a field, so it is computed for each record, and
            // a `WHERE` computes both sides of an `AND` and an `OR`.
            (
                format!(
                    "`{call}` is computed even when the test of `{name}` before it fails: a \
                     `WHERE` computes both sides, and it raises error {}",
                    found.raises.error()
                ),
                format!("Test `{name}` in the block with `IF`, after the search."),
            )
        } else {
            (
                format!(
                    "`{call}` is computed once, before the search, whatever the test of `{name}` \
                     before it says: it raises error {}",
                    found.raises.error()
                ),
                format!(
                    "Compute the value before the query, or test `{name}` in the block with `IF`."
                ),
            )
        };
        let mut d = warning(ctx, DB013, message, help, found.call);
        d.labels.push(Label {
            span: file_span(ctx, found.test),
            message: format!("`{name}` is tested here"),
        });
        self.out.push(d);
    }
}

/// A call that the test before it does not guard.
struct Found {
    call: Span,
    /// The name in the call.
    named: Span,
    /// Where the test names it.
    test: Span,
    raises: Raises,
}

/// The handle fields that a `VALID-HANDLE` of `left` tests, with the text of
/// each, folded and with no space, and where it is.
fn valid_handles(model: Model, left: ExprId) -> Vec<(String, Span)> {
    struct Valid<'a> {
        model: Model<'a>,
        found: Vec<(String, Span)>,
    }
    impl Visitor for Valid<'_> {
        fn expression(&mut self, expr: &Expression) {
            let pools = self.model.pools();
            if let ExpressionKind::FunctionCall { name, arguments } = expr.kind
                && pools.ident(name).eq_ignore_ascii_case("valid-handle")
                && let [argument] = pools.exprs(arguments)
                && self.model.is_field(*argument)
            {
                let span = pools.expr(*argument).span;
                self.found.push((folded(self.model.ctx.source, span), span));
            }
        }
    }
    let mut valid = Valid {
        model,
        found: Vec::new(),
    };
    walk_expression(&mut valid, model.pools(), left);
    valid.found
}

/// The text at `span`, folded, with no white space.
fn folded(source: &str, span: Span) -> String {
    source_of(source, span)
        .unwrap_or("")
        .chars()
        .filter(|c| !c.is_whitespace())
        .map(|c| c.to_ascii_lowercase())
        .collect()
}

/// The raising calls of the right side that name a variable of the left.
struct Calls<'a> {
    model: Model<'a>,
    left: ExprId,
    counted: &'a [(&'a str, &'a str)],
    /// The variables that the left names.
    tests: &'a [Mention],
    /// The handle fields that `VALID-HANDLE` tests on the left.
    valid: &'a [(String, Span)],
    found: Vec<Found>,
}

impl Visitor for Calls<'_> {
    fn expression(&mut self, expr: &Expression) {
        let model = self.model;
        let pools = model.pools();
        // The expressions whose names make the call, those that it takes its
        // subject from, and how it raises.
        let (raises, parts, subjects): (Raises, Vec<ExprId>, Vec<ExprId>) = match expr.kind {
            ExpressionKind::FunctionCall { name, arguments } => {
                let Some(raises) = function_raises(pools.ident(name)) else {
                    return;
                };
                let args = pools.exprs(arguments).to_vec();
                // The position of `ENTRY` is its subject; the list is judged
                // apart (see `list_guard`).
                let subjects = match raises {
                    Raises::Entry => args.iter().take(1).copied().collect(),
                    _ => args.clone(),
                };
                if raises == Raises::Entry
                    && (self.walks_the_list(&args) || first_position(pools, &args))
                {
                    return;
                }
                // A conversion of a value that is not text raises nothing.
                if matches!(raises, Raises::Number | Raises::Logical)
                    && !args.first().is_some_and(|&a| model.is_text(a))
                {
                    return;
                }
                (raises, args, subjects)
            }
            ExpressionKind::ArrayAccess { array, index } => {
                (Raises::Subscript, vec![array, index], vec![index])
            }
            ExpressionKind::MethodCall {
                object, arguments, ..
            } if model.is_object(object) => {
                let mut parts = pools.exprs(arguments).to_vec();
                parts.push(object);
                (Raises::Method, parts, vec![object])
            }
            ExpressionKind::MethodCall { object, .. }
            | ExpressionKind::MemberAccess { object, .. } => {
                self.handle_field(expr, object);
                return;
            }
            _ => return,
        };
        let reads = model.read(&parts);
        if !reads.free {
            return;
        }
        let subjects = model.read(&subjects).mentions;
        let guard = self.guard_of(&subjects, raises).or_else(|| {
            let ExpressionKind::FunctionCall { arguments, .. } = expr.kind else {
                return None;
            };
            self.list_guard(pools.exprs(arguments))
        });
        let Some((named, test)) = guard else {
            return;
        };
        self.found.push(Found {
            call: expr.span,
            named,
            test,
            raises,
        });
    }
}

impl Calls<'_> {
    /// Whether the position of `ENTRY(position, list)` is the counter of a
    /// `DO` block around the statement that counts to `NUM-ENTRIES(list)`.
    fn walks_the_list(&self, args: &[ExprId]) -> bool {
        let pools = self.model.pools();
        let [position, list] = args else {
            return false;
        };
        let (ExpressionKind::Identifier(position), ExpressionKind::Identifier(list)) =
            (pools.expr(*position).kind, pools.expr(*list).kind)
        else {
            return false;
        };
        let (position, list) = (
            pools.ident(position).to_ascii_lowercase(),
            pools.ident(list).to_ascii_lowercase(),
        );
        self.counted
            .iter()
            .any(|&(v, l)| v == position && l == list)
    }

    /// A test of the left that bears on the list of `ENTRY(position, list)`:
    /// the list compared with a blank value, or `NUM-ENTRIES(list)`. The name
    /// of the list in the call, and where the test names it.
    fn list_guard(&self, args: &[ExprId]) -> Option<(Span, Span)> {
        if self.tests.is_empty() {
            return None;
        }
        let pools = self.model.pools();
        let list = pools.expr(*args.get(1)?);
        let (symbol, kind) = self.model.symbol(list)?;
        if !is_variable(kind) {
            return None;
        }
        struct Bears<'a> {
            model: Model<'a>,
            symbol: SymbolId,
            at: Option<Span>,
        }
        impl Bears<'_> {
            fn names(&self, id: ExprId) -> Option<Span> {
                let expr = self.model.pools().expr(id);
                matches!(self.model.symbol(expr), Some((s, _)) if s == self.symbol)
                    .then_some(expr.span)
            }

            /// `""`. A test for `?` guards nothing: `ENTRY` of an unknown list
            /// is unknown, with no error.
            fn blank(&self, id: ExprId) -> bool {
                let pools = self.model.pools();
                match pools.expr(id).kind {
                    ExpressionKind::Literal(Literal::String(s)) => {
                        pools.names.get(s.value).is_empty()
                    }
                    _ => false,
                }
            }
        }
        impl Visitor for Bears<'_> {
            fn expression(&mut self, expr: &Expression) {
                let pools = self.model.pools();
                let found = match expr.kind {
                    ExpressionKind::Equal(a, b) | ExpressionKind::NotEqual(a, b) => self
                        .names(a)
                        .filter(|_| self.blank(b))
                        .or_else(|| self.names(b).filter(|_| self.blank(a))),
                    ExpressionKind::FunctionCall { name, arguments }
                        if pools.ident(name).eq_ignore_ascii_case("num-entries") =>
                    {
                        pools.exprs(arguments).first().and_then(|a| self.names(*a))
                    }
                    _ => None,
                };
                self.at = self.at.or(found);
            }
        }
        let mut bears = Bears {
            model: self.model,
            symbol,
            at: None,
        };
        walk_expression(&mut bears, pools, self.left);
        bears.at.map(|test| (list.span, test))
    }

    /// The mention of a subject that a test of the left names too, with where
    /// the test names it.
    fn guard_of(&self, subjects: &[Mention], raises: Raises) -> Option<(Span, Span)> {
        subjects.iter().find_map(|subject| {
            let test = self.tests.iter().find(|t| t.symbol == subject.symbol)?;
            // `INTEGER("")` and `DECIMAL("")` raise nothing: a test for a blank
            // value keeps nothing out.
            let blank_only = raises == Raises::Number && self.blank_only(subject.symbol);
            (!blank_only).then_some((subject.at, test.at))
        })
    }

    /// Whether the left names `symbol` only to compare it with `""` or `?`.
    fn blank_only(&self, symbol: SymbolId) -> bool {
        struct Blank<'a> {
            model: Model<'a>,
            symbol: SymbolId,
            blank: usize,
            other: usize,
            compared: FxHashSet<NodeId>,
        }
        impl Blank<'_> {
            fn is_symbol(&self, id: ExprId) -> bool {
                let expr = self.model.pools().expr(id);
                matches!(self.model.symbol(expr), Some((s, _)) if s == self.symbol)
            }

            fn is_blank(&self, id: ExprId) -> bool {
                let pools = self.model.pools();
                match pools.expr(id).kind {
                    ExpressionKind::Literal(Literal::Unknown(_)) => true,
                    ExpressionKind::Literal(Literal::String(s)) => {
                        pools.names.get(s.value).is_empty()
                    }
                    _ => false,
                }
            }
        }
        impl Visitor for Blank<'_> {
            fn expression(&mut self, expr: &Expression) {
                match expr.kind {
                    ExpressionKind::Equal(a, b) | ExpressionKind::NotEqual(a, b) => {
                        for (name, other) in [(a, b), (b, a)] {
                            if self.is_symbol(name) && self.is_blank(other) {
                                self.blank += 1;
                                self.compared.insert(self.model.pools().expr(name).id);
                            }
                        }
                    }
                    ExpressionKind::Identifier(_)
                        if self.is_symbol_expr(expr) && !self.compared.contains(&expr.id) =>
                    {
                        self.other += 1;
                    }
                    _ => {}
                }
            }
        }
        impl Blank<'_> {
            fn is_symbol_expr(&self, expr: &Expression) -> bool {
                matches!(self.model.symbol(expr), Some((s, _)) if s == self.symbol)
            }
        }
        let mut blank = Blank {
            model: self.model,
            symbol,
            blank: 0,
            other: 0,
            compared: FxHashSet::default(),
        };
        walk_expression(&mut blank, self.model.pools(), self.left);
        blank.blank > 0 && blank.other == 0
    }

    /// `f:member` of a handle field that the left tests with `VALID-HANDLE`.
    fn handle_field(&mut self, expr: &Expression, object: ExprId) {
        let model = self.model;
        let at = model.pools().expr(object).span;
        let text = folded(model.ctx.source, at);
        if let Some((_, test)) = self.valid.iter().find(|(t, _)| *t == text) {
            self.found.push(Found {
                call: expr.span,
                named: at,
                test: *test,
                raises: Raises::HandleField,
            });
        }
    }
}
