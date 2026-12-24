use std::hash::{Hash, Hasher};

/// A name compared without ASCII case, as ABL compares names: a key for a map
/// that needs no folded copy of it.
#[derive(Debug, Clone, Copy)]
pub struct CaselessName<'a>(pub &'a str);

impl PartialEq for CaselessName<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.0.eq_ignore_ascii_case(other.0)
    }
}

impl Eq for CaselessName<'_> {}

impl Hash for CaselessName<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        for b in self.0.bytes() {
            state.write_u8(b.to_ascii_lowercase());
        }
    }
}

#[cfg(test)]
mod tests {
    use std::hash::{BuildHasher, BuildHasherDefault, DefaultHasher};

    use super::CaselessName;

    #[test]
    fn names_are_equal_and_hash_equal_by_their_letters_and_not_their_case() {
        let hash = |name| BuildHasherDefault::<DefaultHasher>::default().hash_one(name);
        let name = CaselessName("cust-Num");
        assert_eq!(name, CaselessName("CUST-NUM"));
        assert_eq!(hash(name), hash(CaselessName("CUST-NUM")));
        for other in ["cust-nu", "cust-numb", "cust_num", ""] {
            assert_ne!(name, CaselessName(other));
            assert_ne!(hash(name), hash(CaselessName(other)));
        }
    }
}
