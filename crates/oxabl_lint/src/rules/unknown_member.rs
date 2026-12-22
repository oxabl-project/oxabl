//! `unknown-member` lint (CL007), group `strict.calls`.
//!
//! Fires on a member name that the type of the receiver does not have: no
//! method, property, event or enum member of the type or of its supertypes has
//! it. The type is a built-in type, or a class or interface of the workspace.
//!
//! # Why
//!
//! ```abl
//! DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
//! oErr = NEW Progress.Lang.AppError("Order not found", 0).
//! MESSAGE oErr:GetMesage(1).
//! ```
//!
//! `GetMesage` is a typing error. The call does not compile.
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
//! The members of a built-in type come from the catalog of the built-in classes
//! (`docs/design/builtin-classes.md`). The catalog can lack a member, so the
//! rule judges only a type that the catalog has whole: a type with a member
//! that the catalog could not read, a type that does not load, a generic type
//! and an enum whose members the catalog does not list are not judged.
//!
//! A class of the workspace is judged only when oxabl read every class and
//! interface of its chain whole (`docs/design/class-members.md`, "Unknown
//! members"). A name that any of them has, with any access, is no finding.
//!
//! A name that the type has in another namespace (a property called as a
//! method) or that its access hides is a name the type has, so it is no finding
//! of this rule. Nothing in an include analysed alone is reported.
//!
//! The finding names a clearly near member (`docs/design/finding-hints.md`).

use std::cell::OnceCell;

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, FileSpan, Severity};
use oxabl_index::absent_member::{Receiver, absent_member};
use oxabl_index::contracts::ContractInput;
use oxabl_lexer::Token;
use oxabl_semantic::{
    AnalysisContext, ClassKind, ClassRef, Semantic, UnknownBuiltinMember,
    builtin::{AccessModifier, BuiltinMemberKind, BuiltinTypeId, Catalog, MemberView, Tail},
    unknown_builtin_member, unreached_member,
};

use super::CL007;
use super::spelling::{Near, Speller, suggest};
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "unknown-member";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A member name that the type of the receiver does not have";

/// Entry point.
///
/// Reads every expression of the parse, not a walk of the statements: a member name that no pass
/// reached has no reference, and so no finding.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut speller = Speller::default();
    let mut diags: Vec<Diagnostic> = ctx
        .pools
        .exprs
        .iter()
        .filter_map(|expr| Some((unknown_builtin_member(sem, ctx, expr)?, expr.span)))
        .map(|(found, phrase)| {
            let class = Catalog::shipped().ty(found.class).name();
            let name = &ctx.source[found.span.start as usize..found.span.end as usize];
            let diagnostic = Diagnostic::warning(
                CL007,
                format!("built-in type `{class}` has no member `{name}`"),
                file_span(ctx, found.span),
            )
            .with_help("Check the name in the Progress documentation.".to_string());
            let spans = [file_span(ctx, found.span), file_span(ctx, phrase)];
            hint(diagnostic, &mut speller, &found, name, spans)
        })
        .collect();
    diags.extend(workspace_findings(program, sem, ctx));
    diags.sort_by_key(|d| d.span.span.start);
    diags
}

/// The members that no class of the chain of a workspace receiver has.
fn workspace_findings(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let tokens: OnceCell<Vec<Token>> = OnceCell::new();
    let mut speller: Speller<String> = Speller::default();
    let mut diags = Vec::new();
    for expr in ctx.pools.exprs.iter() {
        let Some(unreached) = unreached_member(sem, ctx, expr) else {
            continue;
        };
        let receiver = match &unreached.class {
            ClassRef::Local(sym) => Receiver::Local(sem.symbols.get(*sym).declaration),
            ClassRef::Named(name) => Receiver::Named(name),
            ClassRef::Builtin(_) => continue,
        };
        let tokens = match ctx.tokens.is_empty() {
            false => ctx.tokens,
            true => tokens.get_or_init(|| oxabl_lexer::tokenize(ctx.source)),
        };
        let input = ContractInput {
            statements: program,
            pools: ctx.pools,
            tokens,
            source: ctx.source,
            elided: ctx.elided,
            elided_includes: ctx.elided_includes,
            index: ctx.index,
            builtin_catalog_behind: ctx.builtin_catalog_behind,
        };
        let at = unreached.span;
        let name = &ctx.source[at.start as usize..at.end as usize];
        let Some(absent) = absent_member(&input, receiver, name) else {
            continue;
        };
        let diagnostic = Diagnostic::warning(
            CL007,
            format!("class `{}` has no member `{name}`", absent.class),
            file_span(ctx, at),
        )
        .with_help(
            "No class or interface that it inherits or implements declares the name.".to_string(),
        );
        let near = speller.near(absent.class.clone(), name, 0, || {
            absent.members.iter().map(|member| (member.as_str(), 0))
        });
        let spans = [file_span(ctx, at), file_span(ctx, expr.span)];
        diags.push(suggest(diagnostic, near, spans[0], spans[1]));
    }
    diags
}

/// The members of one type that one kind of use can mean.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct Members {
    class: BuiltinTypeId,
    call: bool,
    by_type_name: bool,
}

impl Members {
    /// The type, its supertypes and the members that every type of its kind has.
    fn iter(self) -> impl Iterator<Item = MemberView<'static>> {
        let catalog = Catalog::shipped();
        let view = catalog.ty(self.class);
        let tails = [
            Some(Tail::Object),
            (view.kind() == ClassKind::Enum).then_some(Tail::Enum),
            view.is_flags_enum().then_some(Tail::FlagsEnum),
        ];
        catalog
            .surface(self.class)
            .into_iter()
            .chain(
                tails
                    .into_iter()
                    .flatten()
                    .flat_map(|tail| catalog.tail(tail)),
            )
            .map(|id| catalog.member(id))
            .filter(move |member| self.reaches(member))
    }

    fn reaches(self, member: &MemberView) -> bool {
        let kind = member.kind();
        let kind_fits = match kind {
            BuiltinMemberKind::Method => self.call,
            BuiltinMemberKind::Constructor => false,
            BuiltinMemberKind::Property
            | BuiltinMemberKind::Event
            | BuiltinMemberKind::Variable
            | BuiltinMemberKind::EnumValue => !self.call,
        };
        let is_static = member.is_static() || kind == BuiltinMemberKind::EnumValue;
        kind_fits && is_static == self.by_type_name
    }
}

/// `diagnostic` with the near member. One that is `PROTECTED` is named with
/// that word and gets no fix, because the use cannot reach it.
fn hint(
    diagnostic: Diagnostic,
    speller: &mut Speller<Members>,
    found: &UnknownBuiltinMember,
    name: &str,
    [at, phrase]: [FileSpan; 2],
) -> Diagnostic {
    let members = Members {
        class: found.class,
        call: found.call,
        by_type_name: found.by_type_name,
    };
    let near = speller.near(members, name, 0, || {
        members.iter().map(|member| (member.name(), 0))
    });
    let protected = |name: &str| {
        members
            .iter()
            .any(|m| m.name() == name && m.access() == AccessModifier::Protected)
    };
    match &near {
        Near::One(one) if protected(one) => {
            diagnostic.with_hint(format!("did you mean `{one}`, which is `PROTECTED`?"))
        }
        Near::Two(one, two) if protected(one) || protected(two) => {
            let named = |name: &str| match protected(name) {
                true => format!("`{name}` (`PROTECTED`)"),
                false => format!("`{name}`"),
            };
            diagnostic.with_hint(format!("did you mean {} or {}?", named(one), named(two)))
        }
        _ => suggest(diagnostic, near, at, phrase),
    }
}
