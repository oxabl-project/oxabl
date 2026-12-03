//! The page of a documented type and the version of the documentation that it comes from.

use oxabl_semantic::builtin::PageForm;

use super::input::CrawlFile;

/// The bundle of the ABL Reference: the pages of the `Progress.*` types, with a kind suffix.
pub const ABL_REFERENCE_BUNDLE_ID: &str = "abl-reference";
/// The bundle of the API reference: the pages of the `OpenEdge.*` and `Ccs.*` types.
pub const API_REFERENCE_BUNDLE_ID: &str = "openedge-abl-api-reference-128";

/// The form of a page. The page is the name of the type, the generic marker (`lt`, the names of
/// the type parameters, `gt`), a suffix and `.html`; the suffix is none, `-class`, `-interface`,
/// `-enumeration` or `-enumeration-class`. A page with another suffix is an error, because
/// `TypeView::write_page` could not write its name. A page of the ABL Reference has a suffix and
/// a page of the API reference has none, so the form also says which bundle the page is in.
pub fn page_form(name: &str, params: &[String], page: &str) -> Result<PageForm, String> {
    let mut expected = name.to_string();
    if !params.is_empty() {
        expected.push_str("lt");
        expected.push_str(&params.concat());
        expected.push_str("gt");
    }
    let suffix = page
        .strip_suffix(".html")
        .and_then(|stem| stem.strip_prefix(expected.as_str()))
        .ok_or_else(|| format!("{name}: the page `{page}` is not `{expected}` and a suffix"))?;
    let form = PageForm::ALL
        .into_iter()
        .find(|form| form.suffix() == suffix)
        .ok_or_else(|| format!("{name}: the page `{page}` has the suffix `{suffix}`"))?;
    Ok(form)
}

/// The version of the documentation of a bundle: major and minor.
pub fn docs_version(crawl: &CrawlFile, bundle: &str) -> Result<(u32, u32), String> {
    let record = crawl
        .crawls
        .iter()
        .find(|record| record.bundle_id == bundle)
        .ok_or_else(|| format!("the crawl has no record of the bundle `{bundle}`"))?;
    parse_version(&record.docs_version)
}

pub fn parse_version(text: &str) -> Result<(u32, u32), String> {
    let (major, minor) = text
        .split_once('.')
        .ok_or_else(|| format!("`{text}` is not a version"))?;
    let number = |part: &str| {
        part.parse::<u32>()
            .map_err(|_| format!("`{text}` is not a version"))
    };
    Ok((number(major)?, number(minor)?))
}
