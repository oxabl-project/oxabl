//! The first record phrase of each `FOR` statement, with the index the model
//! expects it to walk. The query rules DB011, DB012 and DB016 read it.

use oxabl_ast::NodeId;
use oxabl_effects::{Access, Effect, FileEffects, IndexChoice, Op, SortKey};
use oxabl_flow::{BlockKind, FileFlow, ForQualifier};
use oxabl_scope::ReadKind;
use rustc_hash::FxHashMap;

/// A `FOR` statement whose first record phrase has a known index.
pub(super) struct ForRead<'a> {
    pub effect: &'a Effect,
    pub qualifier: ForQualifier,
    pub choice: &'a IndexChoice,
    /// The record phrases of the statement: `FOR EACH a, EACH b` has two.
    pub phrases: usize,
}

/// The `FOR` statements of the file, one entry each.
pub(super) fn for_reads<'a>(effects: &'a FileEffects, flow: &FileFlow) -> Vec<ForRead<'a>> {
    let is_for = |e: &Effect| e.op == Op::Read && e.read == Some(ReadKind::For);
    if !effects.effects().iter().any(is_for) {
        return Vec::new();
    }
    // The first effect of each statement is its first phrase, and the count of
    // them is the number of phrases.
    let mut seen: FxHashMap<NodeId, (usize, usize)> = FxHashMap::default();
    for (at, e) in effects
        .effects()
        .iter()
        .enumerate()
        .filter(|(_, e)| is_for(e))
    {
        let Some(stmt) = e.stmt else { continue };
        seen.entry(stmt).or_insert((at, 0)).1 += 1;
    }
    let mut out: Vec<ForRead<'a>> = seen
        .values()
        .filter_map(|&(at, phrases)| {
            let effect = &effects.effects()[at];
            let Some(Access::Index(choice)) = &effect.access else {
                return None;
            };
            let kind = flow.unit(effect.unit).block(effect.block).kind;
            let BlockKind::For(qualifier) = kind else {
                return None;
            };
            Some(ForRead {
                effect,
                qualifier,
                choice,
                phrases,
            })
        })
        .collect();
    out.sort_by_key(|r| r.effect.at.start);
    out
}

/// The first `BY` item that the index walk does not give, or `None` when the
/// walk gives them all: each item is the next component of the index that the
/// criteria do not fix, in the same direction. An item on a field that
/// the criteria fix by equality changes no order and is skipped.
pub(super) fn undelivered(choice: &IndexChoice) -> Option<&SortKey> {
    let fixed = |field: &str| choice.fixed.iter().any(|f| f == field);
    let mut walk = choice.parts.iter().filter(|part| !fixed(&part.field));
    choice
        .sort
        .iter()
        .filter(|key| key.field.as_deref().is_none_or(|f| !fixed(f)))
        .find(|key| {
            let delivered = walk.next().is_some_and(|part| {
                key.field.as_deref() == Some(part.field.as_str())
                    && key.descending == part.descending
            });
            !delivered
        })
}
