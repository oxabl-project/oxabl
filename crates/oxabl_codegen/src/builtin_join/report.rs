//! The join report, `resources/progress_builtin_join.txt`: how many times each case of the join
//! happened, the documentation-only rows, and the names of the crawl that the join dropped
//! because they are not ABL names. The report never names a member that the import of the
//! reflection dropped.

use std::collections::BTreeSet;
use std::fmt::Write as _;

/// A case of the join that the report counts.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Count {
    TypesReflected,
    TypesNotLoaded,
    TypesNotDocumented,
    TypesSpelledByDocs,
    TypesNotComplete,
    ConstructorsReflected,
    MembersReflected,
    EnumValuesReflected,
    ImplicitRowsOfEnums,
    ImplicitRowsShared,
    ImplicitParamNameDiffers,
    DocsOnlyNotLoaded,
    DocsOnlyNewerDocs,
    DocsParamWithoutName,
    CrawlNamesDropped,
    AccessorPrivateAsNone,
    AccessorPackageProtectedAsProtected,
    NestedArgumentReduced,
    CrawlSupertypeNotValid,
    CrawlSupertypeOutside,
    TypesOfAnotherSource,
}

impl Count {
    pub const ALL: [Count; 21] = [
        Count::TypesReflected,
        Count::TypesNotLoaded,
        Count::TypesNotDocumented,
        Count::TypesSpelledByDocs,
        Count::TypesNotComplete,
        Count::ConstructorsReflected,
        Count::MembersReflected,
        Count::EnumValuesReflected,
        Count::ImplicitRowsOfEnums,
        Count::ImplicitRowsShared,
        Count::ImplicitParamNameDiffers,
        Count::DocsOnlyNotLoaded,
        Count::DocsOnlyNewerDocs,
        Count::DocsParamWithoutName,
        Count::CrawlNamesDropped,
        Count::AccessorPrivateAsNone,
        Count::AccessorPackageProtectedAsProtected,
        Count::NestedArgumentReduced,
        Count::CrawlSupertypeNotValid,
        Count::CrawlSupertypeOutside,
        Count::TypesOfAnotherSource,
    ];

    pub fn label(self) -> &'static str {
        match self {
            Count::TypesReflected => "type.documented-reflected",
            Count::TypesNotLoaded => "type.documented-not-loaded",
            Count::TypesNotDocumented => "type.not-documented",
            Count::TypesSpelledByDocs => "type.spelled-as-documented",
            Count::TypesNotComplete => "type.not-complete",
            Count::ConstructorsReflected => "member.constructor-reflected",
            Count::MembersReflected => "member.reflected",
            Count::EnumValuesReflected => "member.enum-value-reflected",
            Count::ImplicitRowsOfEnums => "member.implicit-row-of-an-enum",
            Count::ImplicitRowsShared => "member.implicit-row-shared",
            Count::ImplicitParamNameDiffers => "member.implicit-parameter-name-differs",
            Count::DocsOnlyNotLoaded => "member.docs-only-type-not-loaded",
            Count::DocsOnlyNewerDocs => "member.docs-only-newer-docs",
            Count::DocsParamWithoutName => "member.docs-parameter-without-a-name",
            Count::CrawlNamesDropped => "crawl.name-dropped",
            Count::AccessorPrivateAsNone => "accessor.private-written-as-none",
            Count::AccessorPackageProtectedAsProtected => {
                "accessor.package-protected-written-as-protected"
            }
            Count::NestedArgumentReduced => "type-ref.nested-argument-reduced",
            Count::CrawlSupertypeNotValid => "crawl.supertype-not-valid-for-its-kind",
            Count::CrawlSupertypeOutside => "crawl.supertype-outside-the-catalog",
            Count::TypesOfAnotherSource => "type.reflected-on-another-installation",
        }
    }
}

/// The longest crawl name that the report writes in full.
const MAX_NAME_CHARS: usize = 60;

#[derive(Debug, Clone, Default)]
pub struct Report {
    counts: [usize; Count::ALL.len()],
    docs_only: BTreeSet<String>,
    dropped: BTreeSet<String>,
}

impl Report {
    pub fn add(&mut self, case: Count, number: usize) {
        self.counts[case as usize] += number;
    }

    pub fn count(&self, case: Count) -> usize {
        self.counts[case as usize]
    }

    pub fn set(&mut self, case: Count, number: usize) {
        self.counts[case as usize] = number;
    }

    /// A documentation-only row: `<outcome> <type> <member>`.
    pub fn docs_only(&mut self, outcome: Count, owner: &str, member: &str) {
        self.add(outcome, 1);
        self.docs_only
            .insert(format!("{} {owner} {member}", outcome.label()));
    }

    /// A name of the crawl that is not an ABL name, and so is not written.
    pub fn dropped(&mut self, owner: &str, section: &str, name: &str) {
        self.add(Count::CrawlNamesDropped, 1);
        let shown: String = name.chars().take(MAX_NAME_CHARS).collect();
        let more = if name.chars().count() > MAX_NAME_CHARS {
            "..."
        } else {
            ""
        };
        self.dropped
            .insert(format!("{owner} {section} {shown:?}{more}"));
    }

    pub fn docs_only_rows(&self) -> impl Iterator<Item = &str> {
        self.docs_only.iter().map(String::as_str)
    }

    pub fn dropped_names(&self) -> impl Iterator<Item = &str> {
        self.dropped.iter().map(String::as_str)
    }

    /// The text of the report file.
    pub fn text(&self) -> String {
        let mut out = String::from(
            "# The join of the built-in catalog. Written by `cargo run -p oxabl_codegen --\n\
             # builtin-catalog-table`: do not edit. It holds counts, documentation-only rows and\n\
             # the names of the crawl that are no ABL names, and no member that the import dropped.\n",
        );
        for case in Count::ALL {
            // A write into a `String` never fails.
            if writeln!(out, "count {} {}", case.label(), self.count(case)).is_err() {
                break;
            }
        }
        for row in &self.docs_only {
            out.push_str("docs-only ");
            out.push_str(row);
            out.push('\n');
        }
        for name in &self.dropped {
            out.push_str("dropped-crawl-name ");
            out.push_str(name);
            out.push('\n');
        }
        out
    }
}
