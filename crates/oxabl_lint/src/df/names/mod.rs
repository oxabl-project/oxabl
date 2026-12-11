//! Rules about the names in a `.df` file.

pub mod reserved_schema_name;

use crate::registry::FnRule;

/// The rules of this module, in registration order.
pub(crate) const RULES: &[FnRule] = &[reserved_schema_name::RULE];
