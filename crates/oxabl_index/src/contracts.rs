//! The contract between a class and its supertypes: the members it must
//! implement and the methods it overrides (`docs/design/class-members.md`,
//! "Class contracts").
//!
//! Every answer here ends in a finding about a member that the compiler
//! refuses, so anything that cannot be read gives silence: a supertype that
//! does not resolve, a member list that another compile may complete, a
//! parameter that cannot be compared.

use std::sync::Arc;

use oxabl_ast::{AccessModifier, AstPools, Span, Statement, StatementKind, StmtList};
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::{
    ClassDescriptor, ClassKind, ClassMembers, ClassResolution, ImportContext, IndexAnswer,
    IndexName, MemberDescriptor, MemberParam, MemberParamShape, MemberType, ParamMode,
    ResolvedType, SymbolKind, WorkspaceIndex,
    builtin::{BuiltinMemberKind, BuiltinType, BuiltinTypeId, Catalog, MemberView, Tail},
};

use crate::hierarchy::{
    Declaring, RecordNames, SameSignature, same_builtin_signature, same_builtin_type,
    same_signature,
};

/// The most superclasses, or interfaces, that one class is judged with. A
/// longer chain, or a cycle, is not judged.
pub(crate) const MAX_SUPERTYPES: usize = 64;

/// One broken contract of a class of the analysed file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ContractFinding {
    /// The statement of the class, for a missing member, or of the method.
    pub declaration: Span,
    /// The name in that statement.
    pub name: Span,
    pub contract: Contract,
}

/// Which contract is broken.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Contract {
    /// A member of an interface in `IMPLEMENTS` that no class of the chain
    /// declares (messages 12942 and 14755).
    MissingInterfaceMember(Required),
    /// An `ABSTRACT` member of a superclass that the concrete class does not
    /// implement (message 15144).
    MissingAbstractMember(Required),
    /// A method with the signature of an inherited one and no `OVERRIDE`
    /// (message 13000).
    MissingOverride {
        member: String,
        base: String,
        /// Whether adding `OVERRIDE` is all that the method needs.
        fixable: bool,
    },
    /// `OVERRIDE` on a method that no inherited method matches (messages
    /// 13001, 12952, 12954, 12956 and 14605).
    OverrideWithoutBase {
        member: String,
        /// Whether a superclass has a method of the name with other
        /// parameters.
        inherited_name: bool,
    },
}

/// A member that a class does not implement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Required {
    pub member: String,
    /// `method`, `property` or `event`.
    pub noun: &'static str,
    /// The interface or abstract class that declares the member.
    pub owner: String,
    /// The text that implements the member, keywords in upper case, lines
    /// ended with `\n` and not indented. `None` when oxabl cannot write it.
    pub stub: Option<String>,
}

/// What [`class_contracts`] reads of the analysed file.
pub struct ContractInput<'a> {
    pub statements: StmtList,
    pub pools: &'a AstPools,
    pub tokens: &'a [Token],
    pub source: &'a str,
    /// Offsets where the preprocessor removed text, sorted.
    pub elided: &'a [u32],
    /// The offsets of `elided` where an include did not arrive, sorted.
    pub elided_includes: &'a [u32],
    pub index: &'a dyn WorkspaceIndex,
    /// Whether the project's OpenEdge is newer than the catalog of built-in
    /// types.
    pub builtin_catalog_behind: bool,
}

/// The broken contracts of the classes that `input` declares, in the order of
/// the text.
pub fn class_contracts(input: &ContractInput<'_>) -> Vec<ContractFinding> {
    let mut findings = Vec::new();
    for stmt in input.pools.stmt_iter(input.statements) {
        if matches!(stmt.kind, StatementKind::Class { .. }) {
            judge(input, stmt, &mut findings);
        }
    }
    findings
}

/// A class of the chain, with its own members.
pub(crate) struct Level {
    pub(crate) class: Arc<ClassDescriptor>,
    pub(crate) members: Arc<ClassMembers>,
}

/// Where the chain of workspace classes ends.
enum Top {
    /// At a built-in class, `Progress.Lang.Object` when the chain names none.
    Builtin(BuiltinTypeId),
    /// At a supertype that oxabl does not read.
    Unknown,
}

/// The class under judgement, then its superclasses.
struct Chain {
    levels: Vec<Level>,
    top: Top,
}

struct Judge<'a> {
    index: &'a dyn WorkspaceIndex,
    catalog: &'static Catalog<'static>,
    behind: bool,
    records: RecordNames,
    chain: Chain,
}

fn judge(input: &ContractInput<'_>, stmt: &Statement, findings: &mut Vec<ContractFinding>) {
    let StatementKind::Class {
        name,
        is_abstract,
        body,
        ..
    } = &stmt.kind
    else {
        return;
    };
    // An include that did not arrive ahead of the class may hold a `USING`
    // that gives the names of the header another meaning.
    if input
        .elided_includes
        .first()
        .is_some_and(|&at| at < stmt.span.start)
    {
        return;
    }
    let facts = crate::class_of(
        input.statements,
        stmt,
        input.pools,
        input.tokens,
        input.source,
    );
    let Some((class, members)) = facts else {
        return;
    };
    let Some(object) = input
        .catalog_object()
        .filter(|_| input.index.searches_any_path())
    else {
        return;
    };
    let chain = chain_of(input.index, Level { class, members }, object);
    let judge = Judge {
        index: input.index,
        catalog: Catalog::shipped(),
        behind: input.builtin_catalog_behind,
        records: RecordNames::unknown(),
        chain,
    };
    // Text that the preprocessor removed may declare a member.
    let whole = judge.chain.levels[0].class.members_complete && !elided_in(input, stmt.span);
    if whole {
        let mut missing = judge.interface_members();
        if !*is_abstract {
            missing.extend(judge.abstract_members());
        }
        findings.extend(missing.into_iter().map(|contract| ContractFinding {
            declaration: stmt.span,
            name: name.span,
            contract,
        }));
    }
    judge_methods(input, &judge, *body, findings);
}

/// The broken `OVERRIDE` contracts of the methods in `body`.
fn judge_methods(
    input: &ContractInput<'_>,
    judge: &Judge<'_>,
    body: StmtList,
    findings: &mut Vec<ContractFinding>,
) {
    for method in input.pools.stmt_iter(body) {
        let StatementKind::Method {
            name, is_override, ..
        } = &method.kind
        else {
            continue;
        };
        if elided_in(input, header(input, method.span, name.span)) {
            continue;
        }
        let Some(member) = crate::method_member(method, input.pools, input.tokens, input.source)
        else {
            continue;
        };
        let contract = if *is_override {
            judge.override_without_base(&member)
        } else {
            judge.missing_override(&member)
        };
        findings.extend(contract.map(|contract| ContractFinding {
            declaration: method.span,
            name: name.span,
            contract,
        }));
    }
}

impl ContractInput<'_> {
    fn catalog_object(&self) -> Option<BuiltinTypeId> {
        Catalog::shipped().type_named("", "Progress.Lang.Object")
    }
}

/// The header of the method statement `method`: up to the `:` that opens its
/// body.
fn header(input: &ContractInput<'_>, method: Span, name: Span) -> Span {
    let from = input.tokens.partition_point(|t| t.start < name.end);
    let end = input.tokens[from..]
        .iter()
        .take_while(|t| t.start < method.end)
        .find(|t| t.kind == Kind::Colon)
        .map_or(method.end, |t| t.start);
    Span {
        start: method.start,
        end,
    }
}

/// Whether the preprocessor removed text inside `span`.
pub(crate) fn elided_in(input: &ContractInput<'_>, span: Span) -> bool {
    let from = input.elided.partition_point(|&at| at < span.start);
    input.elided.get(from).is_some_and(|&at| at <= span.end)
}

/// The class `name` that `within` writes: a class of the workspace with its
/// members, or a built-in type.
pub(crate) enum Looked {
    Workspace(Level),
    Builtin(BuiltinTypeId),
    Unknown,
}

pub(crate) fn look_up(
    index: &dyn WorkspaceIndex,
    imports: &ImportContext,
    name: &IndexName,
) -> Looked {
    match imports.resolve_class(name.as_written(), index) {
        ClassResolution::Class(found) => {
            match (index.class(&found.name), index.class_members(&found.name)) {
                (IndexAnswer::Found(class), IndexAnswer::Found(members)) => {
                    Looked::Workspace(Level { class, members })
                }
                _ => Looked::Unknown,
            }
        }
        ClassResolution::Builtin(known) => Looked::Builtin(known),
        _ => Looked::Unknown,
    }
}

fn chain_of(index: &dyn WorkspaceIndex, class: Level, object: BuiltinTypeId) -> Chain {
    let mut levels = vec![class];
    let top = loop {
        let Some(last) = levels.last() else {
            break Top::Unknown;
        };
        let Some(parent) = &last.class.inherits else {
            break Top::Builtin(object);
        };
        match look_up(index, &last.class.imports, parent) {
            Looked::Workspace(level) => {
                let cycle = levels
                    .iter()
                    .any(|seen| seen.class.name == level.class.name);
                if cycle || level.class.kind != ClassKind::Class || levels.len() >= MAX_SUPERTYPES {
                    break Top::Unknown;
                }
                levels.push(level);
            }
            Looked::Builtin(known) => break Top::Builtin(known),
            Looked::Unknown => break Top::Unknown,
        }
    };
    Chain { levels, top }
}

/// The interfaces a class names in `IMPLEMENTS`, and their parents.
enum Interface {
    Workspace(Level),
    Builtin(BuiltinTypeId),
}

/// A member that the class must declare.
struct Wanted<'a> {
    member: &'a MemberDescriptor,
    declared_in: &'a Level,
}

impl Judge<'_> {
    fn declaring<'a>(&'a self, level: &'a Level) -> Declaring<'a> {
        Declaring::new(&level.class.imports, self.index, &self.records)
    }

    fn compare(
        &self,
        a: &MemberDescriptor,
        a_in: &Level,
        b: &MemberDescriptor,
        b_in: &Level,
    ) -> SameSignature {
        same_signature(a, &self.declaring(a_in), b, &self.declaring(b_in))
    }

    /// The built-in class the chain ends at, when the table has all of it.
    fn whole_top(&self) -> Option<BuiltinTypeId> {
        let Top::Builtin(top) = self.chain.top else {
            return None;
        };
        let class = self.catalog.ty(top);
        // A newer OpenEdge may add members to any class but the root one, which
        // is too small to gain a member a project's interface names.
        let root = class.parent().is_none();
        (class.is_complete() && !class.is_generic() && (root || !self.behind)).then_some(top)
    }

    /// The rows of the built-in class `top` of the name `name`, with those of
    /// `Progress.Lang.Object`.
    fn rows_named(&self, top: BuiltinTypeId, name: &str) -> Vec<MemberView<'static>> {
        let Some(name) = self.catalog.member_name(name) else {
            return Vec::new();
        };
        let mut rows: Vec<_> = self.catalog.members_named(top, name).into_iter().collect();
        let held = rows.len();
        for row in self.catalog.tail_named(Tail::Object, name) {
            if !rows[..held].contains(&row) {
                rows.push(row);
            }
        }
        rows.into_iter()
            .map(|row| self.catalog.member(row))
            .collect()
    }

    /// Whether a class of the chain, at or above `from` and below `to`, or the
    /// built-in class when `to` is past the chain, declares a member that can
    /// implement `wanted`.
    fn declares(&self, wanted: &Wanted<'_>, to: usize) -> bool {
        let member = wanted.member;
        let in_workspace = self.chain.levels[..to.min(self.chain.levels.len())]
            .iter()
            .any(|level| {
                level.members.named(member.name.as_str()).any(|own| {
                    own.kind == member.kind
                        && !own.is_abstract_in_concrete(level)
                        && (member.kind != SymbolKind::Function
                            || self.compare(own, level, member, wanted.declared_in)
                                != SameSignature::No)
                })
            });
        if in_workspace || to <= self.chain.levels.len() {
            return in_workspace;
        }
        let Top::Builtin(top) = self.chain.top else {
            return false;
        };
        let declaring = self.declaring(wanted.declared_in);
        self.rows_named(top, member.name.as_str())
            .iter()
            .any(|row| {
                !row.is_abstract()
                    && kind_of(row.kind()) == Some(member.kind)
                    && (member.kind != SymbolKind::Function
                        || same_builtin_signature(member, &declaring, row, self.catalog)
                            != SameSignature::No)
            })
    }

    /// Whether the built-in member `row` has a declaration in the chain.
    fn declares_builtin(&self, row: &MemberView<'_>) -> bool {
        let Some(kind) = kind_of(row.kind()) else {
            return true;
        };
        self.chain.levels.iter().any(|level| {
            level
                .members
                .named(&row.name().to_ascii_lowercase())
                .any(|own| {
                    own.kind == kind
                        && !own.is_abstract_in_concrete(level)
                        && (kind != SymbolKind::Function
                            || same_builtin_signature(
                                own,
                                &self.declaring(level),
                                row,
                                self.catalog,
                            ) != SameSignature::No)
                })
        })
    }

    /// Whether the built-in class at the top implements the built-in interface
    /// member `row`.
    fn top_implements(&self, row: &MemberView<'_>) -> bool {
        let Top::Builtin(top) = self.chain.top else {
            return false;
        };
        self.rows_named(top, row.name())
            .iter()
            .any(|own| !own.is_abstract() && own.kind() == row.kind())
    }

    fn interfaces(&self) -> Vec<Interface> {
        let class = &self.chain.levels[0].class;
        let mut pending: Vec<(Arc<ImportContext>, IndexName)> = class
            .implements
            .iter()
            .map(|name| (Arc::clone(&class.imports), name.clone()))
            .collect();
        pending.reverse();
        let mut seen: Vec<IndexName> = Vec::new();
        let mut found = Vec::new();
        while let Some((imports, name)) = pending.pop() {
            if found.len() >= MAX_SUPERTYPES {
                break;
            }
            match look_up(self.index, &imports, &name) {
                Looked::Workspace(level) => {
                    if level.class.kind != ClassKind::Interface || seen.contains(&level.class.name)
                    {
                        continue;
                    }
                    seen.push(level.class.name.clone());
                    for parent in level.class.implements.iter().rev() {
                        pending.push((Arc::clone(&level.class.imports), parent.clone()));
                    }
                    found.push(Interface::Workspace(level));
                }
                Looked::Builtin(known) => found.push(Interface::Builtin(known)),
                Looked::Unknown => {}
            }
        }
        found
    }

    /// Adds the instance members of the interface `level` that `wanted` lacks.
    fn want_members<'a>(&'a self, level: &'a Level, wanted: &mut Vec<Wanted<'a>>) {
        for member in level.members.iter() {
            let new = !wanted.iter().any(|w| {
                w.member.name == member.name
                    && w.member.kind == member.kind
                    && (member.kind != SymbolKind::Function
                        || self.compare(w.member, w.declared_in, member, level)
                            == SameSignature::Yes)
            });
            if noun_of(member.kind).is_some() && !member.is_static && new {
                wanted.push(Wanted {
                    member,
                    declared_in: level,
                });
            }
        }
    }

    /// Adds a finding for each member of the built-in interface `known` that
    /// the chain lacks. `seen` holds the names already reported.
    fn missing_builtin_members(
        &self,
        known: BuiltinTypeId,
        seen: &mut Vec<(BuiltinMemberKind, String)>,
        missing: &mut Vec<Contract>,
    ) {
        let ty = self.catalog.ty(known);
        if ty.kind() != ClassKind::Interface || !ty.is_complete() || ty.is_generic() || self.behind
        {
            return;
        }
        for row in self.catalog.surface(known) {
            let row = self.catalog.member(row);
            let Some(noun) = kind_of(row.kind()).and_then(noun_of) else {
                continue;
            };
            let key = (row.kind(), row.name().to_ascii_lowercase());
            // One finding for the overloads of a name.
            if row.is_static()
                || row.is_docs_only()
                || seen.contains(&key)
                || self.declares_builtin(&row)
                || self.top_implements(&row)
            {
                continue;
            }
            seen.push(key);
            missing.push(Contract::MissingInterfaceMember(Required {
                member: row.name().to_string(),
                noun,
                owner: self.catalog.ty(known).name().to_string(),
                stub: None,
            }));
        }
    }

    /// The members of the interfaces that no class of the chain declares.
    fn interface_members(&self) -> Vec<Contract> {
        let interfaces = self.interfaces();
        // A superclass that oxabl does not read may implement any of them.
        if interfaces.is_empty()
            || self.whole_top().is_none()
            || !self.chain.levels.iter().all(|l| l.class.members_complete)
        {
            return Vec::new();
        }
        let all = self.chain.levels.len() + 1;
        let mut wanted: Vec<Wanted<'_>> = Vec::new();
        let mut missing = Vec::new();
        let mut builtins: Vec<(BuiltinMemberKind, String)> = Vec::new();
        for interface in &interfaces {
            match interface {
                // An interface that an `&IF` or an `{include}` completes may
                // not declare what its statements show.
                Interface::Workspace(level) if level.class.members_complete => {
                    self.want_members(level, &mut wanted);
                }
                Interface::Workspace(_) => {}
                Interface::Builtin(known) => {
                    self.missing_builtin_members(*known, &mut builtins, &mut missing);
                }
            }
        }
        for wanted in wanted {
            if self.declares(&wanted, all) {
                continue;
            }
            missing.push(Contract::MissingInterfaceMember(Required {
                member: wanted.member.name.as_written().to_string(),
                noun: noun_of(wanted.member.kind).unwrap_or("member"),
                owner: wanted.declared_in.class.name.as_written().to_string(),
                stub: self.stub(&wanted, AccessModifier::Public, false),
            }));
        }
        missing
    }

    /// The `ABSTRACT` members of the superclasses that this concrete class
    /// must implement: those up to the first concrete superclass, which is
    /// judged in its own file.
    fn abstract_members(&self) -> Vec<Contract> {
        let levels = &self.chain.levels;
        let mut wanted: Vec<(Wanted<'_>, usize)> = Vec::new();
        let mut all_abstract = true;
        for (at, level) in levels.iter().enumerate().skip(1) {
            if !level.class.is_abstract {
                all_abstract = false;
                break;
            }
            if !levels[..=at].iter().all(|l| l.class.members_complete) {
                all_abstract = false;
                break;
            }
            for member in level.members.iter() {
                if !member.is_abstract || noun_of(member.kind).is_none() {
                    continue;
                }
                let new = !wanted.iter().any(|(w, _)| {
                    w.member.name == member.name
                        && w.member.kind == member.kind
                        && (member.kind != SymbolKind::Function
                            || self.compare(w.member, w.declared_in, member, level)
                                != SameSignature::No)
                });
                let visible = member.access != AccessModifier::PackagePrivate
                    || same_package(&levels[0].class, &level.class);
                if new && visible {
                    wanted.push((
                        Wanted {
                            member,
                            declared_in: level,
                        },
                        at,
                    ));
                }
            }
        }
        let mut missing: Vec<Contract> = wanted
            .into_iter()
            .filter(|(wanted, at)| !self.declares(wanted, *at))
            .map(|(wanted, _)| {
                Contract::MissingAbstractMember(Required {
                    member: wanted.member.name.as_written().to_string(),
                    noun: noun_of(wanted.member.kind).unwrap_or("member"),
                    owner: wanted.declared_in.class.name.as_written().to_string(),
                    stub: self.stub(&wanted, wanted.member.access, true),
                })
            })
            .collect();
        if all_abstract {
            missing.extend(self.builtin_abstract_members());
        }
        missing
    }

    /// The `ABSTRACT` members of the built-in class at the top of a chain whose
    /// superclasses are all abstract.
    fn builtin_abstract_members(&self) -> Vec<Contract> {
        let Some(top) = self.whole_top() else {
            return Vec::new();
        };
        let ty = self.catalog.ty(top);
        if !ty.is_abstract()
            || self.behind
            || !self.chain.levels.iter().all(|l| l.class.members_complete)
        {
            return Vec::new();
        }
        let mut seen: Vec<String> = Vec::new();
        let mut missing = Vec::new();
        for row in self.catalog.surface(top) {
            let row = self.catalog.member(row);
            let Some(noun) = kind_of(row.kind()).and_then(noun_of) else {
                continue;
            };
            let name = row.name().to_ascii_lowercase();
            // A nearer class of the table may implement what a farther one
            // declares abstract.
            if !row.is_abstract()
                || row.is_docs_only()
                || seen.contains(&name)
                || self.top_implements(&row)
                || self.declares_builtin(&row)
            {
                continue;
            }
            seen.push(name);
            missing.push(Contract::MissingAbstractMember(Required {
                member: row.name().to_string(),
                noun,
                owner: ty.name().to_string(),
                stub: None,
            }));
        }
        missing
    }

    /// The finding for a method with no `OVERRIDE`: a superclass has one with
    /// its signature.
    fn missing_override(&self, method: &MemberDescriptor) -> Option<Contract> {
        let own = &self.chain.levels[0];
        for level in &self.chain.levels[1..] {
            for base in level.members.named(method.name.as_str()) {
                if base.kind != SymbolKind::Function || !inherited(base, own, level) {
                    continue;
                }
                match self.compare(method, own, base, level) {
                    SameSignature::No => {}
                    SameSignature::Unknown => return None,
                    SameSignature::Yes => {
                        // One spelling is one type only when it names a class.
                        if !self.types_resolve(method, own) || !self.types_resolve(base, level) {
                            return None;
                        }
                        // Another message refuses these, so `OVERRIDE` is not
                        // what they lack.
                        if base.is_final || narrows(method.access, base.access) {
                            return None;
                        }
                        let same_return = same_value(&method.ty, &base.ty);
                        return Some(Contract::MissingOverride {
                            member: method.name.as_written().to_string(),
                            base: level.class.name.as_written().to_string(),
                            fixable: method.is_static == base.is_static && same_return,
                        });
                    }
                }
            }
        }
        let Top::Builtin(top) = self.chain.top else {
            return None;
        };
        let declaring = self.declaring(own);
        for row in self.rows_named(top, method.name.as_str()) {
            if row.kind() != BuiltinMemberKind::Method || row.is_docs_only() {
                continue;
            }
            match same_builtin_signature(method, &declaring, &row, self.catalog) {
                SameSignature::No => {}
                SameSignature::Unknown => return None,
                SameSignature::Yes => {
                    if row.is_final() || narrows(method.access, row.access()) {
                        return None;
                    }
                    return Some(Contract::MissingOverride {
                        member: method.name.as_written().to_string(),
                        base: self.catalog.ty(row.owner()).name().to_string(),
                        fixable: !method.is_static
                            && !row.is_static()
                            && self.returns(method, &declaring, row.ty()),
                    });
                }
            }
        }
        None
    }

    /// Whether each class that a parameter of `method` names is one.
    fn types_resolve(&self, method: &MemberDescriptor, within: &Level) -> bool {
        method.params.as_deref().is_none_or(|params| {
            params.iter().all(|param| match &param.shape {
                MemberParamShape::Value(ty @ MemberType::Named(_)) => {
                    self.type_text(ty, within).is_some()
                }
                _ => true,
            })
        })
    }

    /// Whether `method` returns the type `ty` of the table of built-in types.
    fn returns(&self, method: &MemberDescriptor, within: &Declaring<'_>, ty: BuiltinType) -> bool {
        match method.ty {
            MemberType::Untyped => ty == BuiltinType::Void,
            _ => same_builtin_type(&method.ty, within, ty, self.catalog) == SameSignature::Yes,
        }
    }

    /// The finding for a method with `OVERRIDE`: no superclass has a method it
    /// can override.
    fn override_without_base(&self, method: &MemberDescriptor) -> Option<Contract> {
        let own = &self.chain.levels[0];
        let mut inherited_name = false;
        for level in &self.chain.levels[1..] {
            for base in level.members.named(method.name.as_str()) {
                if base.kind != SymbolKind::Function || base.access == AccessModifier::Private {
                    continue;
                }
                inherited_name = true;
                if self.compare(method, own, base, level) != SameSignature::No {
                    return None;
                }
            }
            if !level.class.members_complete {
                return None;
            }
        }
        let top = self.whole_top()?;
        if self.behind {
            return None;
        }
        let declaring = self.declaring(own);
        for row in self.rows_named(top, method.name.as_str()) {
            if row.kind() != BuiltinMemberKind::Method {
                continue;
            }
            inherited_name = true;
            if same_builtin_signature(method, &declaring, &row, self.catalog) != SameSignature::No {
                return None;
            }
        }
        method.params.as_ref()?;
        Some(Contract::OverrideWithoutBase {
            member: method.name.as_written().to_string(),
            inherited_name,
        })
    }

    /// The text that implements `wanted`, `None` when a type or a parameter of
    /// it cannot be written from its declaration.
    fn stub(
        &self,
        wanted: &Wanted<'_>,
        access: AccessModifier,
        is_override: bool,
    ) -> Option<String> {
        let member = wanted.member;
        let access = match access {
            AccessModifier::Public => "PUBLIC",
            AccessModifier::Protected => "PROTECTED",
            AccessModifier::PackagePrivate => "PACKAGE-PRIVATE",
            AccessModifier::PackageProtected => "PACKAGE-PROTECTED",
            AccessModifier::Private => return None,
        };
        let overrides = if is_override { " OVERRIDE" } else { "" };
        let name = member.name.as_written();
        match member.kind {
            SymbolKind::Property => {
                let ty = self.type_text(&member.ty, wanted.declared_in)?;
                Some(format!(
                    "DEFINE {access}{overrides} PROPERTY {name} AS {ty} NO-UNDO GET. SET."
                ))
            }
            SymbolKind::Function => {
                let void = member.ty == MemberType::Untyped;
                let ty = if void {
                    "VOID".to_string()
                } else {
                    // `RETURN ?` does not fill an array.
                    self.type_text(&member.ty, wanted.declared_in)
                        .filter(|ty| !ty.contains("EXTENT"))?
                };
                let params = member
                    .params
                    .as_ref()?
                    .iter()
                    .enumerate()
                    .map(|(at, param)| self.param_text(at + 1, param, wanted.declared_in))
                    .collect::<Option<Vec<_>>>()?
                    .join(", ");
                let body = if void { "" } else { "    RETURN ?.\n" };
                Some(format!(
                    "METHOD {access}{overrides} {ty} {name}({params}):\n{body}END METHOD."
                ))
            }
            _ => None,
        }
    }

    fn param_text(&self, at: usize, param: &MemberParam, within: &Level) -> Option<String> {
        let mode = match param.mode {
            ParamMode::Input => "INPUT",
            ParamMode::Output => "OUTPUT",
            ParamMode::InputOutput => "INPUT-OUTPUT",
        };
        match &param.shape {
            MemberParamShape::Value(ty) => {
                let ty = self.type_text(ty, within)?;
                Some(format!("{mode} p{at} AS {ty}"))
            }
            MemberParamShape::TableHandle => Some(format!("{mode} TABLE-HANDLE p{at}")),
            MemberParamShape::DatasetHandle => Some(format!("{mode} DATASET-HANDLE p{at}")),
            // These name a table, a field or a dataset of the declaring class.
            MemberParamShape::Like { .. }
            | MemberParamShape::Buffer
            | MemberParamShape::Table
            | MemberParamShape::Dataset => None,
        }
    }

    /// A type as a declaration writes it, with a class by its full name.
    fn type_text(&self, ty: &MemberType, within: &Level) -> Option<String> {
        match ty {
            MemberType::Named(name) => {
                match within
                    .class
                    .imports
                    .resolve_class(name.as_written(), self.index)
                {
                    ClassResolution::Class(found) => Some(found.name.as_written().to_string()),
                    ClassResolution::Builtin(known) => {
                        Some(self.catalog.ty(known).name().to_string())
                    }
                    _ => None,
                }
            }
            MemberType::Portable(portable) => match portable.as_resolved() {
                ResolvedType::Primitive(primitive) => Some(primitive.abl_keyword().to_string()),
                ResolvedType::Array { element, extent } => {
                    let ResolvedType::Primitive(primitive) = element.as_ref() else {
                        return None;
                    };
                    let size = extent.map(|n| format!(" {n}")).unwrap_or_default();
                    Some(format!("{} EXTENT{size}", primitive.abl_keyword()))
                }
                _ => None,
            },
            MemberType::Untyped => None,
        }
    }
}

trait ConcreteClass {
    fn is_abstract_in_concrete(&self, level: &Level) -> bool;
}

impl ConcreteClass for MemberDescriptor {
    /// An `ABSTRACT` member of a concrete class is its own error, and
    /// implements nothing.
    fn is_abstract_in_concrete(&self, level: &Level) -> bool {
        self.is_abstract && !level.class.is_abstract
    }
}

/// The noun of a member that a contract can require.
fn noun_of(kind: SymbolKind) -> Option<&'static str> {
    match kind {
        SymbolKind::Function => Some("method"),
        SymbolKind::Property => Some("property"),
        SymbolKind::Event => Some("event"),
        _ => None,
    }
}

fn kind_of(kind: BuiltinMemberKind) -> Option<SymbolKind> {
    match kind {
        BuiltinMemberKind::Method => Some(SymbolKind::Function),
        BuiltinMemberKind::Property => Some(SymbolKind::Property),
        BuiltinMemberKind::Event => Some(SymbolKind::Event),
        _ => None,
    }
}

/// The package of a class: its name without the last part.
fn package(class: &ClassDescriptor) -> &str {
    class
        .name
        .as_str()
        .rsplit_once('.')
        .map_or("", |(package, _)| package)
}

fn same_package(a: &ClassDescriptor, b: &ClassDescriptor) -> bool {
    package(a) == package(b)
}

/// Whether the class `own` inherits the method `base` of the class `level`.
fn inherited(base: &MemberDescriptor, own: &Level, level: &Level) -> bool {
    match base.access {
        AccessModifier::Private => false,
        AccessModifier::PackagePrivate => same_package(&own.class, &level.class),
        _ => true,
    }
}

/// Whether a method of access `own` cannot override one of access `base`: the
/// compiler refuses that with its own message.
fn narrows(own: AccessModifier, base: AccessModifier) -> bool {
    let rank = |access| match access {
        AccessModifier::Private => 0,
        AccessModifier::PackagePrivate => 1,
        AccessModifier::PackageProtected | AccessModifier::Protected => 2,
        AccessModifier::Public => 3,
    };
    let package = matches!(
        own,
        AccessModifier::PackagePrivate | AccessModifier::PackageProtected
    );
    rank(own) < rank(base) || package && own != base
}

/// Whether two return types, `VOID` included, are one type as written.
fn same_value(a: &MemberType, b: &MemberType) -> bool {
    match (a, b) {
        (MemberType::Portable(a), MemberType::Portable(b)) => {
            a == b && !a.as_resolved().is_unknown()
        }
        (MemberType::Named(a), MemberType::Named(b)) => a == b,
        (MemberType::Untyped, MemberType::Untyped) => true,
        _ => false,
    }
}
