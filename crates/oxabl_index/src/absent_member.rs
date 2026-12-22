//! A member name that no class of a chain has, for classes of the workspace
//! (`docs/design/class-members.md`, "Unknown members").
//!
//! The answer ends in a finding, so it is given only when every level of the
//! chain was read whole. Anything else gives `None`.

use oxabl_ast::{NodeId, StatementKind};
use oxabl_semantic::{
    ClassKind, IndexAnswer, IndexName,
    builtin::{BuiltinTypeId, Catalog, Tail},
};

use crate::contracts::{ContractInput, Level, Looked, MAX_SUPERTYPES, elided_in, look_up};

/// The class that a receiver is.
#[derive(Debug, Clone, Copy)]
pub enum Receiver<'a> {
    /// A class or interface that the analysed file declares, by the node of
    /// its statement.
    Local(NodeId),
    /// A class of the workspace, by qualified name.
    Named(&'a IndexName),
}

/// A member that no class of the chain has.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AbsentMember {
    /// The receiver's class, as its header writes it.
    pub class: String,
    /// The names of the members of the chain, for the hint.
    pub members: Vec<String>,
}

/// The answer when no class of the chain of `receiver`, in any namespace and
/// with any access, has `member`.
pub fn absent_member(
    input: &ContractInput<'_>,
    receiver: Receiver<'_>,
    member: &str,
) -> Option<AbsentMember> {
    if !input.index.searches_any_path() {
        return None;
    }
    let mut chain = Chain {
        levels: vec![first_level(input, receiver)?],
        builtins: Vec::new(),
        members: Vec::new(),
    };
    let folded = member.to_ascii_lowercase();
    let mut at = 0;
    while at < chain.levels.len() {
        chain.read(input, at, &folded)?;
        at += 1;
    }
    let catalog = Catalog::shipped();
    // Every chain ends at the root class, written or not.
    chain
        .builtins
        .push(catalog.type_named("Progress.Lang", "Object")?);
    for at in 0..chain.builtins.len() {
        chain.read_builtin(input, chain.builtins[at], &folded)?;
    }
    Some(AbsentMember {
        class: chain.levels[0].class.name.as_written().to_string(),
        members: chain.members,
    })
}

fn first_level(input: &ContractInput<'_>, receiver: Receiver<'_>) -> Option<Level> {
    match receiver {
        Receiver::Named(name) => match (input.index.class(name), input.index.class_members(name)) {
            (IndexAnswer::Found(class), IndexAnswer::Found(members)) => {
                Some(Level { class, members })
            }
            _ => None,
        },
        Receiver::Local(declaration) => {
            let stmt = input.pools.stmt_iter(input.statements).find(|stmt| {
                stmt.id == declaration
                    && matches!(
                        stmt.kind,
                        StatementKind::Class { .. } | StatementKind::Interface { .. }
                    )
            })?;
            // Removed text may declare the member, and an include ahead of the
            // class may give the header another meaning.
            let lost_import = input
                .elided_includes
                .first()
                .is_some_and(|&at| at < stmt.span.start);
            if lost_import || elided_in(input, stmt.span) {
                return None;
            }
            let (class, members) = crate::class_of(
                input.statements,
                stmt,
                input.pools,
                input.tokens,
                input.source,
            )?;
            Some(Level { class, members })
        }
    }
}

struct Chain {
    levels: Vec<Level>,
    builtins: Vec<BuiltinTypeId>,
    members: Vec<String>,
}

impl Chain {
    /// Reads the level at `at` and queues its supertypes. `None` when the
    /// level has `member`, or may have it.
    fn read(&mut self, input: &ContractInput<'_>, at: usize, member: &str) -> Option<()> {
        let class = self.levels[at].class.clone();
        let members = self.levels[at].members.clone();
        let other = class.other_names.iter().any(|n| n.as_str() == member);
        if !class.members_complete || other || members.named(member).next().is_some() {
            return None;
        }
        self.members
            .extend(members.iter().map(|m| m.name.as_written().to_string()));
        if class.kind == ClassKind::Enum {
            self.builtins
                .push(Catalog::shipped().type_named("Progress.Lang", "Enum")?);
        }
        let inherits = class.inherits.iter().map(|name| (name, true));
        let implements = class.implements.iter().map(|name| (name, false));
        for (parent, superclass) in inherits.chain(implements) {
            match look_up(input.index, &class.imports, parent) {
                Looked::Workspace(level) => {
                    let seen = self.levels.iter().any(|l| l.class.name == level.class.name);
                    // A superclass that comes back is a cycle.
                    if seen && superclass {
                        return None;
                    }
                    if !seen {
                        if self.levels.len() >= MAX_SUPERTYPES {
                            return None;
                        }
                        self.levels.push(level);
                    }
                }
                Looked::Builtin(known) => self.builtins.push(known),
                Looked::Unknown => return None,
            }
        }
        Some(())
    }

    /// `None` when the built-in type `ty` has `member`, or may have it.
    fn read_builtin(
        &mut self,
        input: &ContractInput<'_>,
        ty: BuiltinTypeId,
        member: &str,
    ) -> Option<()> {
        let catalog = Catalog::shipped();
        let view = catalog.ty(ty);
        // A newer OpenEdge may add members to any class but the root one.
        let root = view.parent().is_none() && view.kind() == ClassKind::Class;
        if !view.is_complete() || view.is_generic() || (!root && input.builtin_catalog_behind) {
            return None;
        }
        if let Some(name) = catalog.member_name(member) {
            let tails = [Tail::Object, Tail::Enum, Tail::FlagsEnum];
            let in_tail = tails.iter().any(|&tail| {
                let used = tail == Tail::Object || view.kind() == ClassKind::Enum;
                used && !catalog.tail_named(tail, name).is_empty()
            });
            if in_tail || !catalog.members_named(ty, name).is_empty() {
                return None;
            }
        }
        self.members.extend(
            catalog
                .surface(ty)
                .into_iter()
                .map(|id| catalog.member(id).name().to_string()),
        );
        Some(())
    }
}
