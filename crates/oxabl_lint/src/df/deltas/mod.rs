//! Rules about the changes that a delta `.df` makes to objects that exist.

pub mod drops_used_object;

use crate::registry::FnRule;

/// The rules of this module, in registration order.
pub(crate) const RULES: &[FnRule] = &[drops_used_object::RULE];
