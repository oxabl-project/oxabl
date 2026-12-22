//! `member-call-mismatch` lint (CL006), group `strict.calls`.
//!
//! Fires on a call of a method of a built-in type, or a `NEW` of a built-in
//! class, that no overload can take: no overload has the number of
//! arguments, or each overload with that number has an argument that it
//! cannot take.
//!
//! # Why
//!
//! ```abl
//! DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
//! oErr = NEW Progress.Lang.AppError("Order not found", 0).
//! MESSAGE oErr:GetMessage().
//! ```
//!
//! `GetMessage` takes the index of the message. The call does not compile.
//!
//! Fixed:
//!
//! ```abl
//! DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
//! oErr = NEW Progress.Lang.AppError("Order not found", 0).
//! MESSAGE oErr:GetMessage(1).
//! ```
//!
//! # What is and is not reported
//!
//! The overloads come from the catalog of the built-in classes
//! (`docs/design/builtin-classes.md`). The catalog can lack a member, so the
//! rule judges only a type that the catalog has whole, and only a receiver
//! whose type is that built-in type (a user class that inherits one is not
//! judged). An argument removes an overload only when it never converts to
//! the parameter, with the mode of the parameter: a `CHARACTER` where an
//! `INTEGER` is wanted, a class where a primitive is wanted, a constant where
//! an `OUTPUT` or `INPUT-OUTPUT` parameter wants a variable. A narrowing, `?`,
//! an argument whose type oxabl does not know, a `TABLE`, `DATASET` or
//! `BUFFER` parameter and a pair of classes give no finding.
//!
//! Never reported: a call with an `{include}` or a preprocessor reference
//! among its arguments, or text the preprocessor removed; a call in an
//! include analysed alone; a call of a row that only the documentation lists;
//! `SUPER(...)` and `THIS-OBJECT(...)` in a constructor. A set with static and
//! instance overloads is judged only by the count.
//!
//! The hint names the numbers of arguments that the overloads take, or the
//! first argument that none of them takes (`docs/design/finding-hints.md`).

use oxabl_ast::{ExpressionKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{
    AnalysisContext, CallMisfit, CallParamKind, MisfitKind, ParamMode, ResolvedType, Semantic,
    TypeStop, builtin::Catalog, builtin_call_misfit,
};

use super::CL006;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "member-call-mismatch";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A call of a built-in method, or a NEW of a built-in class, that no overload takes";

/// Entry point.
///
/// Reads every expression of the parse, not a walk of the statements: the verdict of a call needs
/// only the facts that the semantic passes keep for its node, and a node that no pass reached has
/// none.
pub fn run(_program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut diags: Vec<Diagnostic> = ctx
        .pools
        .exprs
        .iter()
        .filter(|expr| {
            matches!(
                expr.kind,
                ExpressionKind::MethodCall { .. } | ExpressionKind::New { .. }
            )
        })
        .filter_map(|expr| builtin_call_misfit(sem, ctx, expr))
        .map(|misfit| diagnostic(sem, ctx, &misfit))
        .collect();
    diags.sort_by_key(|d| d.span.span.start);
    diags
}

fn diagnostic(sem: &Semantic, ctx: &AnalysisContext, misfit: &CallMisfit) -> Diagnostic {
    let class = Catalog::shipped().ty(misfit.class).name();
    let what = match misfit.member {
        Some(member) => format!("no overload of `{class}:{member}`"),
        None => format!("no constructor of `{class}`"),
    };
    let named = |t: &ResolvedType| match t {
        ResolvedType::Unknown | ResolvedType::Error => "`?`".to_string(),
        t => format!("`{}`", t.display_abl(&sem.symbols, ctx.schema)),
    };
    let mut hint = None;
    let message = match &misfit.kind {
        MisfitKind::Count { passed, taken } => {
            let callee = match misfit.member {
                Some(member) => format!("`{member}`"),
                None => format!("`NEW {class}`"),
            };
            hint = Some(format!("{callee} takes {}.", counts(taken)));
            format!("{what} takes {}", counts(&[*passed]))
        }
        MisfitKind::Types { arguments, stop } => {
            hint = stop.as_ref().map(|stop| {
                let TypeStop { position, wanted } = stop;
                let wanted: Vec<String> = wanted
                    .iter()
                    .map(|kind| match kind {
                        CallParamKind::Value(t) => named(t),
                        CallParamKind::Buffer => "a `BUFFER`".to_string(),
                        CallParamKind::Table => "a `TABLE`".to_string(),
                        CallParamKind::TableHandle => "a `TABLE-HANDLE`".to_string(),
                        CallParamKind::Dataset => "a `DATASET`".to_string(),
                        CallParamKind::DatasetHandle => "a `DATASET-HANDLE`".to_string(),
                    })
                    .collect();
                format!(
                    "argument {position} is the first that does not fit: it is {}, and {} is \
                     taken there.",
                    named(&arguments[position - 1]),
                    wanted.join(" or ")
                )
            });
            let types: Vec<String> = arguments.iter().map(named).collect();
            format!(
                "{what} takes arguments of these types: {}",
                types.join(", ")
            )
        }
        MisfitKind::Mode { position, mode } => {
            let mode = match mode {
                ParamMode::Input => "INPUT",
                ParamMode::Output => "OUTPUT",
                ParamMode::InputOutput => "INPUT-OUTPUT",
            };
            format!(
                "{what} takes a constant as argument {position}: the parameter is {mode} and wants a variable"
            )
        }
    };
    let diagnostic = Diagnostic::warning(CL006, message, file_span(ctx, misfit.span))
        .with_help("Check the parameters of the method in the Progress documentation.".to_string());
    match hint {
        Some(hint) => diagnostic.with_hint(hint),
        None => diagnostic,
    }
}

/// "1 argument", "2 arguments", "0, 1 or 3 arguments".
fn counts(taken: &[usize]) -> String {
    assert!(!taken.is_empty(), "a count of some overload");
    let (rest, last) = (&taken[..taken.len() - 1], taken[taken.len() - 1]);
    let word = if taken == [1] {
        "argument"
    } else {
        "arguments"
    };
    let rest: Vec<String> = rest.iter().map(usize::to_string).collect();
    match rest.is_empty() {
        true => format!("{last} {word}"),
        false => format!("{} or {last} {word}", rest.join(", ")),
    }
}
