//! The ids of the catalog API. Each is a `u32` newtype with a niche (the index plus one), so an
//! `Option` of an id is 4 bytes. An id means something only for the catalog that gave it.

use std::num::NonZeroU32;

macro_rules! id_type {
    ($(#[$doc:meta])* $name:ident) => {
        $(#[$doc])*
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name(NonZeroU32);

        impl $name {
            /// The id of the row at `index`. A row count is below `0xFFFF`, so the index
            /// plus one never overflows.
            pub(crate) fn from_index(index: u32) -> Self {
                Self(NonZeroU32::MIN.saturating_add(index))
            }

            /// The position of the row in its column.
            pub fn index(self) -> u32 {
                self.0.get() - 1
            }
        }
    };
}

id_type!(
    /// A built-in type, in the order of the folded qualified names.
    BuiltinTypeId
);
id_type!(
    /// A member row.
    BuiltinMemberId
);
id_type!(
    /// A member name, in the order of the folded text.
    BuiltinNameId
);
id_type!(
    /// A type reference: a type, an extent and what the type means in a signature.
    BuiltinTypeRef
);
id_type!(
    /// A generic instance: a generic type and its arguments.
    BuiltinGenericId
);
id_type!(
    /// A string of the string pool: a type name, a parameter name or an external type.
    StrRef
);
