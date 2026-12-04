//! What the resolve pass knows about .NET types, and how a member is judged.
//!
//! A catalog of .NET types (`oxabl_dotnet`) is optional. With none attached,
//! nothing here runs and a .NET type name resolves as it always did: it is
//! never reported as undefined and its members are never judged.
//!
//! With a catalog, a declaration whose type the catalog holds is recorded, a
//! member access through it is looked up on the type and its base types, and a
//! member that no level declares is reported (`SEM0004`) only when the catalog
//! holds every level. A type that the catalog does not hold, a base type it
//! lacks, and a limit that the walk met all leave the member unjudged.

use oxabl_ast::NodeId;
use oxabl_dotnet::{DotnetCatalog, DotnetMember, DotnetMemberKind, DotnetTypeId};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::symbol::SymbolId;

/// How a receiver reaches its .NET type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DotnetRole {
    /// A value of the type: a variable, a `NEW`, a member or a call.
    Instance,
    /// The type's name: a static `System.String:Format(...)`.
    TypeName,
}

/// A .NET type that an expression evaluates to or names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DotnetExpr {
    pub type_id: DotnetTypeId,
    pub role: DotnetRole,
}

/// A member of a catalog type: the declaring type and the position of the
/// member in its member list.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DotnetMemberRef {
    pub owner: DotnetTypeId,
    pub index: u32,
}

impl DotnetMemberRef {
    /// The member, in the catalog that made this reference.
    pub fn member<'a>(&self, catalog: &'a DotnetCatalog) -> Option<&'a DotnetMember> {
        let owner = catalog.type_at(self.owner)?;
        owner.members.get(usize::try_from(self.index).ok()?)
    }
}

/// The facts the resolve pass records for one file, kept in the symbol table.
#[derive(Debug, Default)]
pub(crate) struct DotnetFacts {
    /// A declaration (variable, parameter, property, routine return) that names
    /// a type of the catalog.
    declared: FxHashMap<SymbolId, DotnetTypeId>,
    /// An expression that is, or names, a type of the catalog.
    exprs: FxHashMap<NodeId, DotnetExpr>,
    /// The first member each member access or call resolved to.
    members: FxHashMap<NodeId, DotnetMemberRef>,
    /// The member accesses reported as unknown.
    unknown: FxHashSet<NodeId>,
}

impl DotnetFacts {
    pub(crate) fn record_declared(&mut self, sym: SymbolId, type_id: DotnetTypeId) {
        self.declared.insert(sym, type_id);
    }

    pub(crate) fn declared(&self, sym: SymbolId) -> Option<DotnetTypeId> {
        self.declared.get(&sym).copied()
    }

    pub(crate) fn record_expr(&mut self, node: NodeId, expr: DotnetExpr) {
        self.exprs.insert(node, expr);
    }

    pub(crate) fn expr(&self, node: NodeId) -> Option<DotnetExpr> {
        self.exprs.get(&node).copied()
    }

    pub(crate) fn record_member(&mut self, node: NodeId, member: DotnetMemberRef) {
        self.members.insert(node, member);
    }

    pub(crate) fn member(&self, node: NodeId) -> Option<DotnetMemberRef> {
        self.members.get(&node).copied()
    }

    /// Record that `node` is reported as unknown. `false` when it already was,
    /// so a node that a pass visits twice is reported once.
    pub(crate) fn record_unknown(&mut self, node: NodeId) -> bool {
        self.unknown.insert(node)
    }
}

/// What looking a member up on a .NET type found.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum MemberJudgement {
    /// The name is a member. `chain` is the .NET type of the result, when every
    /// candidate of the name agrees on a result type that the catalog holds.
    Found {
        member: DotnetMemberRef,
        chain: Option<DotnetTypeId>,
    },
    /// No level of the type declares the name, and the catalog holds every
    /// level.
    Unknown,
    /// The catalog cannot say.
    Unjudged,
}

/// The names that every object answers in ABL, whatever its class
/// (`Progress.Lang.Object`). They are not judged.
const ABL_OBJECT_MEMBERS: [&str; 4] = ["clone", "equals", "getclass", "tostring"];

/// Look `name` up on the type of `receiver`.
///
/// Constructors are not members: a `NEW` names one, an access never does.
pub(crate) fn judge_member(
    catalog: &DotnetCatalog,
    receiver: DotnetExpr,
    name: &str,
) -> MemberJudgement {
    let search = catalog.find_members(receiver.type_id, name);
    let candidates: Vec<_> = search
        .members
        .iter()
        .filter(|found| found.member.kind != DotnetMemberKind::Constructor)
        .collect();
    let Some(first) = candidates.first() else {
        let abl_object = ABL_OBJECT_MEMBERS
            .iter()
            .any(|known| known.eq_ignore_ascii_case(name));
        return if search.complete && !abl_object {
            MemberJudgement::Unknown
        } else {
            MemberJudgement::Unjudged
        };
    };
    let Ok(index) = u32::try_from(first.index) else {
        return MemberJudgement::Unjudged;
    };
    let member = DotnetMemberRef {
        owner: first.owner_id,
        index,
    };
    let chain = search.result_type(catalog);
    MemberJudgement::Found { member, chain }
}
