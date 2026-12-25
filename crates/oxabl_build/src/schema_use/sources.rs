//! Where the schema words of one unit come from
//! (`docs/design/build-tool/compile-key.md`, "Classes that the key holds by
//! their signature").

use std::collections::BTreeSet;

use rustc_hash::FxHashSet;

/// The files of the closure of a unit that [`super::schema_use`] reads. A file
/// of the closure that is in neither list gives no words.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Sources {
    /// The unit and each file whose whole text counts.
    pub texts: BTreeSet<u32>,
    /// The classes whose signature text counts in place of their files.
    pub signatures: BTreeSet<u32>,
}

/// The sources of `unit`. `by_signature` is the list of the classes that the
/// compile key of the unit holds by their signature, and no other list: a class
/// that the key holds by its bytes must give its whole text.
///
/// A signature is expanded text, so the walk goes from such a class only to the
/// classes that it reaches.
pub fn sources<'graph>(
    unit: u32,
    by_signature: &[u32],
    classes: &FxHashSet<u32>,
    edges: impl Fn(u32) -> &'graph [u32],
) -> Sources {
    let by_signature: FxHashSet<u32> = by_signature.iter().copied().collect();
    assert!(!by_signature.contains(&unit), "a unit is held by its bytes");
    let mut found = Sources::default();
    found.texts.insert(unit);
    let mut stack = vec![unit];
    while let Some(node) = stack.pop() {
        let signed = found.signatures.contains(&node);
        for &next in edges(node) {
            if signed && !classes.contains(&next) {
                continue;
            }
            let new = match by_signature.contains(&next) {
                true => found.signatures.insert(next),
                false => found.texts.insert(next),
            };
            if new {
                stack.push(next);
            }
        }
    }
    found
}
