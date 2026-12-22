//! The class contract lints, group `strict.calls`: `missing-interface-member`
//! (CL008), `missing-abstract-member` (CL009), `missing-override` (CL010) and
//! `override-without-base` (CL011).
//!
//! Each fires where the compiler refuses a class for what its supertypes
//! declare.
//!
//! # Why
//!
//! ```abl
//! CLASS app.Square INHERITS app.Base IMPLEMENTS app.IShape:
//!   METHOD PUBLIC CHARACTER Describe():
//!     RETURN "square".
//!   END METHOD.
//!   METHOD PUBLIC OVERRIDE VOID Resize():
//!   END METHOD.
//! END CLASS.
//! ```
//!
//! `app.IShape` requires `Area` (CL008), `app.Base` declares `Draw` `ABSTRACT`
//! (CL009) and has a `Describe` of the same signature (CL010), and no
//! superclass has a `Resize` (CL011).
//!
//! Fixed:
//!
//! ```abl
//! CLASS app.Square INHERITS app.Base IMPLEMENTS app.IShape:
//!   METHOD PUBLIC OVERRIDE CHARACTER Describe():
//!     RETURN "square".
//!   END METHOD.
//!   METHOD PUBLIC VOID Resize():
//!   END METHOD.
//!   METHOD PUBLIC DECIMAL Area():
//!     RETURN 1.
//!   END METHOD.
//!   METHOD PUBLIC OVERRIDE VOID Draw():
//!   END METHOD.
//! END CLASS.
//! ```
//!
//! # What is and is not reported
//!
//! The answers come from [`oxabl_index::contracts`], which is silent about
//! anything it cannot read (`docs/design/class-members.md`, "Class
//! contracts"). A file whose parse recovered from an error is not judged.
//!
//! # Quick fixes
//!
//! CL010 adds `OVERRIDE`. CL008 and CL009 offer a stub of the member before
//! the `END` of the class; `--fix` does not apply it, because the stub does
//! nothing.

use oxabl_ast::{Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Edit, Fix, Severity};
use oxabl_index::contracts::{Contract, ContractFinding, Required};
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::AnalysisContext;

use super::syntactic::file_span;
use super::{CL008, CL009, CL010, CL011};
use crate::RunShared;

/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;

/// Kebab-case name of CL008.
pub const MISSING_INTERFACE_MEMBER: &str = "missing-interface-member";
/// Kebab-case name of CL009.
pub const MISSING_ABSTRACT_MEMBER: &str = "missing-abstract-member";
/// Kebab-case name of CL010.
pub const MISSING_OVERRIDE: &str = "missing-override";
/// Kebab-case name of CL011.
pub const OVERRIDE_WITHOUT_BASE: &str = "override-without-base";

/// Entry point of CL008.
pub fn missing_interface_member(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    missing_members(program, ctx, shared, CL008)
}

/// Entry point of CL009.
pub fn missing_abstract_member(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    missing_members(program, ctx, shared, CL009)
}

/// The findings of CL008 or CL009.
fn missing_members(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
    code: &'static str,
) -> Vec<Diagnostic> {
    let findings = shared.contracts(program, ctx);
    findings
        .iter()
        .filter_map(|finding| {
            let class = text(ctx, finding.name);
            let (required, message, help) = match &finding.contract {
                Contract::MissingInterfaceMember(required) if code == CL008 => (
                    required,
                    format!(
                        "class `{class}` does not implement {} `{}` of interface `{}`",
                        required.noun, required.member, required.owner
                    ),
                    format!(
                        "Add the {}. The class does not compile without it.",
                        required.noun
                    ),
                ),
                Contract::MissingAbstractMember(required) if code == CL009 => (
                    required,
                    format!(
                        "class `{class}` does not implement abstract {} `{}` of class `{}`",
                        required.noun, required.member, required.owner
                    ),
                    format!(
                        "Add the {} with `OVERRIDE`, or declare the class `ABSTRACT`.",
                        required.noun
                    ),
                ),
                _ => return None,
            };
            let mut diagnostic =
                Diagnostic::warning(code, message, file_span(ctx, finding.name)).with_help(help);
            if let Some(fix) = stub_fix(program, ctx, shared, finding, required) {
                diagnostic = diagnostic.with_fix(fix);
            }
            Some(diagnostic)
        })
        .collect()
}

/// Entry point of CL010.
pub fn missing_override(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    let findings = shared.contracts(program, ctx);
    findings
        .iter()
        .filter_map(|finding| {
            let Contract::MissingOverride {
                member,
                base,
                fixable,
            } = &finding.contract
            else {
                return None;
            };
            let mut diagnostic = Diagnostic::warning(
                CL010,
                format!(
                    "method `{member}` has no `OVERRIDE`, but class `{base}` has a method of the \
                     same signature"
                ),
                file_span(ctx, finding.name),
            )
            .with_help("Add `OVERRIDE`, or change the name or the parameters.".to_string());
            if let Some(fix) = fixable
                .then(|| override_fix(ctx, shared, finding))
                .flatten()
            {
                diagnostic = diagnostic.with_fix(fix);
            }
            Some(diagnostic)
        })
        .collect()
}

/// Entry point of CL011.
pub fn override_without_base(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    let findings = shared.contracts(program, ctx);
    findings
        .iter()
        .filter_map(|finding| {
            let Contract::OverrideWithoutBase {
                member,
                inherited_name,
            } = &finding.contract
            else {
                return None;
            };
            let why = if *inherited_name {
                format!("no inherited method `{member}` has these parameters")
            } else {
                format!("no superclass has a method `{member}` that it can override")
            };
            Some(
                Diagnostic::warning(
                    CL011,
                    format!("method `{member}` has `OVERRIDE`, but {why}"),
                    file_span(ctx, finding.name),
                )
                .with_help(
                    "Remove `OVERRIDE`, or use the name and parameters of the inherited method."
                        .to_string(),
                ),
            )
        })
        .collect()
}

fn text<'a>(ctx: &AnalysisContext<'a>, span: Span) -> &'a str {
    &ctx.source[span.start as usize..span.end as usize]
}

/// The tokens of `tokens` that lie in `span`.
fn tokens_in(tokens: &[Token], span: Span) -> &[Token] {
    let from = tokens.partition_point(|t| t.start < span.start);
    let to = tokens.partition_point(|t| t.start < span.end);
    &tokens[from..to]
}

/// `OVERRIDE` after the access mode of the method header, where the compiler's
/// grammar has it.
fn override_fix(
    ctx: &AnalysisContext,
    shared: &RunShared,
    finding: &ContractFinding,
) -> Option<Fix> {
    let header = Span {
        start: finding.declaration.start,
        end: finding.name.start,
    };
    let at = tokens_in(shared.tokens(ctx), header)
        .iter()
        .take_while(|t| {
            matches!(
                t.kind,
                Kind::Method
                    | Kind::Public
                    | Kind::Protected
                    | Kind::Private
                    | Kind::PackagePrivate
                    | Kind::PackageProtected
            )
        })
        .last()?
        .end;
    Some(Fix::new(
        "Add OVERRIDE",
        Edit {
            span: file_span(ctx, Span { start: at, end: at }),
            new_text: " OVERRIDE".to_string(),
            statement: file_span(
                ctx,
                Span {
                    start: finding.declaration.start,
                    end: finding.name.end,
                },
            ),
        },
        true,
    ))
}

/// The white space before `at` on its line, `None` when other text is there.
fn indent(source: &str, at: u32) -> Option<&str> {
    let before = &source[..at as usize];
    let line = &before[before.rfind('\n').map_or(0, |newline| newline + 1)..];
    line.trim().is_empty().then_some(line)
}

/// The stub of `required` before the `END` of the class, indented as the first
/// member of the class is.
fn stub_fix(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
    finding: &ContractFinding,
    required: &Required,
) -> Option<Fix> {
    let stub = required.stub.as_deref()?;
    let end = tokens_in(shared.tokens(ctx), finding.declaration)
        .iter()
        .rev()
        .find(|t| t.kind == Kind::End)?
        .start;
    let end_indent = indent(ctx.source, end)?;
    let first_member = class_body(program, ctx, finding.declaration)
        .and_then(|body| ctx.pools.stmt_iter(body).next())
        .and_then(|member| indent(ctx.source, member.span.start))
        .filter(|member| member.len() > end_indent.len() && member.starts_with(end_indent));
    let member_indent = first_member.map_or_else(|| format!("{end_indent}    "), String::from);

    // A blank line separates the stub from what is above it.
    let above = ctx.source[..end as usize - end_indent.len()].trim_end_matches([' ', '\t', '\r']);
    let mut new_text = String::new();
    if end_indent.is_empty() && !above.trim_end_matches('\n').is_empty() && !above.ends_with("\n\n")
    {
        new_text.push('\n');
    }
    // A body line of the stub is one level below the member.
    let level = &member_indent[end_indent.len()..];
    for (at, line) in stub.lines().enumerate() {
        // The insertion point is after the indentation of the `END` line.
        new_text.push_str(if at == 0 { level } else { &member_indent });
        match line.strip_prefix("    ") {
            Some(body) => {
                new_text.push_str(level);
                new_text.push_str(body);
            }
            None => new_text.push_str(line),
        }
        new_text.push('\n');
    }
    new_text.push_str(end_indent);
    Some(Fix::new(
        format!("Add a stub of {} {}", required.noun, required.member),
        Edit {
            span: file_span(ctx, Span { start: end, end }),
            new_text,
            statement: file_span(
                ctx,
                Span {
                    start: end,
                    end: finding.declaration.end,
                },
            ),
        },
        false,
    ))
}

/// The body of the class statement at `declaration`.
fn class_body(program: StmtList, ctx: &AnalysisContext, declaration: Span) -> Option<StmtList> {
    ctx.pools
        .stmt_iter(program)
        .find_map(|stmt: &Statement| match &stmt.kind {
            StatementKind::Class { body, .. } if stmt.span == declaration => Some(*body),
            _ => None,
        })
}
