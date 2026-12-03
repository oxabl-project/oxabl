//! The catalog that ships with oxabl: `builtin_catalog.bin`, which `cargo run -p oxabl_codegen --
//! builtin-catalog-table` writes. The bytes are in the binary as static data.

use std::sync::OnceLock;

use super::view::Catalog;

static BYTES: &[u8] = include_bytes!("../builtin_catalog.bin");

static SHIPPED: OnceLock<Catalog<'static>> = OnceLock::new();

impl Catalog<'static> {
    /// The catalog that ships with oxabl. The first call decodes it with every check of
    /// [`Catalog::decode`], once; later calls read the same value. No call allocates after the
    /// first, and a call that finds the value ready takes no lock.
    ///
    /// A build whose bytes do not decode stops at the first call. The test
    /// `the_shipped_catalog_is_valid` decodes the same bytes, so such a build cannot pass CI.
    pub fn shipped() -> &'static Catalog<'static> {
        SHIPPED.get_or_init(|| match Catalog::decode(BYTES) {
            Some(catalog) => catalog,
            None => panic!("builtin_catalog.bin is not a valid catalog: run builtin-catalog-table"),
        })
    }
}

/// The bytes that ship, for a test that decodes them again.
#[doc(hidden)]
pub fn shipped_bytes() -> &'static [u8] {
    BYTES
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builtin::BlobSource;

    /// The size that the maintainer wants the shipped blob to have, in bytes. The blob is over
    /// it; the performance pass before the release (task B21) must bring it here. The one-column
    /// surfaces are the main lever (`docs/design/builtin-data-layout.md`, "Cost").
    const BUDGET_BYTES: usize = 650_000;
    /// The current ceiling: the measured size, rounded up to the next 10 KB. A change that makes
    /// the blob larger must raise it on purpose.
    const CURRENT_CEILING_BYTES: usize = 700_000;
    const _: () = assert!(BUDGET_BYTES < CURRENT_CEILING_BYTES);

    #[test]
    fn the_shipped_catalog_is_valid() {
        let catalog = Catalog::decode(shipped_bytes()).expect("the shipped bytes decode");
        assert_eq!(catalog.source(), BlobSource::Shipped);
        assert_eq!(catalog.version(), (12, 8));
        assert!(catalog.type_count() > 1000);
        assert!(catalog.member_count() > 10_000);
        assert!(shipped_bytes().len() <= CURRENT_CEILING_BYTES);
    }

    #[test]
    fn shipped_is_decoded_once() {
        let first = Catalog::shipped();
        let second = Catalog::shipped();
        assert!(std::ptr::eq(first, second));
        assert_eq!(
            first.type_count(),
            Catalog::decode(shipped_bytes())
                .expect("valid")
                .type_count()
        );
    }
}
