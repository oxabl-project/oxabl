//! Crawl the handle pages of the ABL Reference and write
//! `resources/progress_handles.json`: every handle type (system handles,
//! object handles and widgets) with the attributes and methods it has, and
//! each attribute and method with its data type, access, syntax and summary.
//!
//! The list of pages comes from the checked-in `abl_keyword_index.json`
//! ("Handle Reference" and "Widget Reference"). Each handle page links its
//! attributes and methods; each linked page is fetched once. Pages are cached
//! like the built-in class crawl (`progress_docs::fetch_or_cache`), so a
//! re-run with a warm cache makes no request. The crawl is single-threaded
//! and stops after a run of failed requests.

use crate::progress_docs::{ABL_REFERENCE_BUNDLE_ID, cache_dir, fetch_or_cache, workspace_root};
use scraper::{ElementRef, Html, Selector};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::fs;
use std::path::PathBuf;

pub const HANDLES_JSON_PATH: &str = "resources/progress_handles.json";

/// The crawl stops after this many failed requests in a row: the host is
/// down or refuses the client, and more requests would not help.
const MAX_FAILURES_IN_A_ROW: usize = 5;

#[derive(Debug, Serialize, Deserialize)]
pub struct HandleIndex {
    pub bundle_id: String,
    /// The product version the pages name (`zoomin:product`).
    pub docs_version: String,
    /// The newest `zoomin:lastMod` of the fetched pages.
    pub docs_last_modified: String,
    /// The day of the crawl (UTC).
    pub fetched_on: String,
    pub handles: Vec<HandleType>,
    /// Keyed by page file name: two pages can share a name (an attribute
    /// with one meaning for widgets and another for buffers).
    pub attributes: BTreeMap<String, HandleMember>,
    pub methods: BTreeMap<String, HandleMember>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct HandleType {
    /// The title of the page, such as `SESSION system handle`.
    pub title: String,
    pub page: String,
    pub summary: String,
    /// The page of another handle type whose attributes and methods this one
    /// has (`THIS-PROCEDURE` has those of the procedure object handle).
    #[serde(skip_serializing_if = "Option::is_none")]
    pub same_as: Option<String>,
    /// The attributes depend on the type of the object the handle holds
    /// (`SELF`, `FOCUS`).
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub any_type: bool,
    /// Page file names, keys of `HandleIndex::attributes`.
    pub attributes: Vec<String>,
    /// Page file names, keys of `HandleIndex::methods`.
    pub methods: Vec<String>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct HandleMember {
    pub name: String,
    pub summary: String,
    /// `Data type:` of an attribute, `Return type:` of a method.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub data_type: Option<String>,
    /// `Access:` of an attribute (`Read-only`, `Readable/Writeable`).
    #[serde(skip_serializing_if = "Option::is_none")]
    pub access: Option<String>,
    /// The first syntax block of a method, whitespace collapsed.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub syntax: Option<String>,
}

/// Options: `--refresh` refetches cached pages, `--limit <n>` stops after
/// `n` handle pages, `--out <path>` writes elsewhere.
pub fn run_handles(args: &[String]) -> Result<(), String> {
    let mut refresh = false;
    let mut limit = usize::MAX;
    let mut out_path = PathBuf::from(HANDLES_JSON_PATH);
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--refresh" => refresh = true,
            "--limit" => {
                i += 1;
                let raw = args.get(i).ok_or("`--limit` needs a value")?;
                limit = raw.parse().map_err(|_| format!("bad `--limit` {raw}"))?;
            }
            "--out" => {
                i += 1;
                out_path = PathBuf::from(args.get(i).ok_or("`--out` needs a value")?);
            }
            other => return Err(format!("unknown option `{other}`")),
        }
        i += 1;
    }
    let pages = handle_pages_from_index()?;
    let mut fetcher = Fetcher::new(refresh);
    let index = crawl(&pages[..pages.len().min(limit)], &mut fetcher)?;
    let out = workspace_root().join(&out_path);
    let json = serde_json::to_string_pretty(&index).map_err(|e| e.to_string())? + "\n";
    fs::write(&out, &json).map_err(|e| e.to_string())?;
    eprintln!(
        "wrote {} ({} handles, {} attributes, {} methods, {} failed pages)",
        out.display(),
        index.handles.len(),
        index.attributes.len(),
        index.methods.len(),
        fetcher.failed.len()
    );
    for (page, e) in &fetcher.failed {
        eprintln!("  failed: {page}: {e}");
    }
    if fetcher.failed.is_empty() {
        Ok(())
    } else {
        Err("some pages failed; the resource is incomplete".to_string())
    }
}

struct Fetcher {
    refresh: bool,
    failures_in_a_row: usize,
    failed: Vec<(String, String)>,
    last_modified: String,
    docs_version: String,
}

impl Fetcher {
    fn new(refresh: bool) -> Fetcher {
        Fetcher {
            refresh,
            failures_in_a_row: 0,
            failed: Vec::new(),
            last_modified: String::new(),
            docs_version: String::new(),
        }
    }

    /// The page, or `Ok(None)` when it failed; `Err` stops the crawl.
    fn page(&mut self, page: &str) -> Result<Option<Html>, String> {
        let dir = cache_dir(ABL_REFERENCE_BUNDLE_ID);
        match fetch_or_cache(ABL_REFERENCE_BUNDLE_ID, "page", page, &dir, self.refresh) {
            Ok(html) => {
                self.failures_in_a_row = 0;
                let doc = Html::parse_document(&html);
                self.note_meta(&doc);
                Ok(Some(doc))
            }
            Err(e) => {
                self.failed.push((page.to_string(), e.clone()));
                self.failures_in_a_row += 1;
                if self.failures_in_a_row >= MAX_FAILURES_IN_A_ROW {
                    return Err(format!(
                        "{MAX_FAILURES_IN_A_ROW} failed requests in a row: {e}"
                    ));
                }
                Ok(None)
            }
        }
    }

    fn note_meta(&mut self, doc: &Html) {
        if let Some(m) = meta(doc, "zoomin:lastMod")
            && m > self.last_modified
        {
            self.last_modified = m;
        }
        if let Some(product) = meta(doc, "zoomin:product")
            && let Some(at) = product.find("version ")
        {
            let version = product[at + "version ".len()..].trim().to_string();
            if version > self.docs_version {
                self.docs_version = version;
            }
        }
    }
}

fn meta(doc: &Html, name: &str) -> Option<String> {
    let sel = Selector::parse(&format!("meta[name=\"{name}\"]")).ok()?;
    doc.select(&sel)
        .next()?
        .value()
        .attr("content")
        .map(str::to_string)
}

#[derive(Deserialize)]
struct IndexEntry {
    title: String,
    nav_path: String,
    #[serde(rename = "childEntries", default)]
    children: Vec<IndexEntry>,
}

/// The pages of the handle types, from the "Handle Reference" and "Widget
/// Reference" sections of the keyword index, as `(title, page)`.
fn handle_pages_from_index() -> Result<Vec<(String, String)>, String> {
    let path = workspace_root().join("resources/abl_keyword_index.json");
    let text = fs::read_to_string(&path).map_err(|e| format!("{}: {e}", path.display()))?;
    let entries: Vec<IndexEntry> = serde_json::from_str(&text).map_err(|e| e.to_string())?;
    let mut pages = Vec::new();
    for section in ["Handle Reference", "Widget Reference"] {
        let entry = entries
            .iter()
            .find(|e| e.title == section)
            .ok_or_else(|| format!("no `{section}` section in the keyword index"))?;
        for child in &entry.children {
            pages.push((child.title.clone(), child.nav_path.clone()));
        }
    }
    Ok(pages)
}

fn crawl(pages: &[(String, String)], fetcher: &mut Fetcher) -> Result<HandleIndex, String> {
    let mut index = HandleIndex {
        bundle_id: ABL_REFERENCE_BUNDLE_ID.to_string(),
        docs_version: String::new(),
        docs_last_modified: String::new(),
        fetched_on: crate::progress_docs::now_rfc3339()[..10].to_string(),
        handles: Vec::new(),
        attributes: BTreeMap::new(),
        methods: BTreeMap::new(),
    };
    for (title, page) in pages {
        eprintln!("handle: {title}");
        let Some(doc) = fetcher.page(page)? else {
            continue;
        };
        let mut handle = parse_handle_page(&doc, title, page, pages)
            .ok_or_else(|| format!("{page}: not a handle page"))?;
        for (pages, members) in [
            (&handle.attributes, &mut index.attributes),
            (&handle.methods, &mut index.methods),
        ] {
            for member_page in pages {
                if members.contains_key(member_page) {
                    continue;
                }
                if let Some(doc) = fetcher.page(member_page)? {
                    let member = parse_member_page(&doc)
                        .ok_or_else(|| format!("{member_page}: not a member page"))?;
                    members.insert(member_page.clone(), member);
                }
            }
        }
        settle_double_pages(&mut handle, &index);
        index.handles.push(handle);
    }
    index.docs_version = fetcher.docs_version.clone();
    index.docs_last_modified = fetcher.last_modified.clone();
    Ok(index)
}

/// The summary and the linked attribute and method pages of a handle page.
/// The links sit in the sections titled `Attributes` and `Methods`; a link is
/// an attribute or a method by its target page, because some pages list an
/// attribute under `Methods`. A section that names another handle type
/// ("supports all the attributes of the procedure object handle") gives
/// `same_as`, and one that says the attributes depend on the type of the
/// object gives `any_type`. `titles` are the `(title, page)` of every handle
/// type.
pub fn parse_handle_page(
    doc: &Html,
    title: &str,
    page: &str,
    titles: &[(String, String)],
) -> Option<HandleType> {
    let section_sel = Selector::parse("article.dita section.section").ok()?;
    let h2_sel = Selector::parse("h2").ok()?;
    let link_sel = Selector::parse("a.xref").ok()?;
    let mut handle = HandleType {
        title: title.to_string(),
        page: page.to_string(),
        summary: first_paragraph(doc)?,
        same_as: None,
        any_type: false,
        attributes: Vec::new(),
        methods: Vec::new(),
    };
    for section in doc.select(&section_sel) {
        let heading = section
            .select(&h2_sel)
            .next()
            .map(|h| collapse(&h.text().collect::<String>()))
            .unwrap_or_default();
        if heading != "Attributes" && heading != "Methods" {
            continue;
        }
        let mut linked = false;
        for link in section.select(&link_sel) {
            let Some(href) = link.value().attr("href") else {
                continue;
            };
            let target = href.split('#').next().unwrap_or("").to_string();
            let text = collapse(&link.text().collect::<String>());
            let list = match member_kind(&text, &target) {
                Some(MemberPage::Attribute) => &mut handle.attributes,
                Some(MemberPage::Method) => &mut handle.methods,
                None => {
                    if titles.iter().any(|(_, p)| *p == target) && target != page {
                        handle.same_as.get_or_insert(target);
                        linked = true;
                    }
                    continue;
                }
            };
            linked = true;
            if !list.contains(&target) {
                list.push(target);
            }
        }
        let text = collapse(&section.text().collect::<String>()).to_ascii_lowercase();
        if text.contains("depend on the type") {
            handle.any_type = true;
        } else if !linked && let Some(other) = named_handle(&text, page, titles) {
            handle.same_as.get_or_insert(other);
        }
    }
    Some(handle)
}

enum MemberPage {
    Attribute,
    Method,
}

/// Whether a link is to an attribute or a method page, by its text
/// (`GET-MESSAGE( ) method`) or else by its page (`NAME-attribute_2.html`).
fn member_kind(text: &str, page: &str) -> Option<MemberPage> {
    // `GET-MESSAGE( ) method (Handle)` names the handle form of a method.
    let text = match text.rsplit_once(" (") {
        Some((head, tail)) if tail.ends_with(')') => head,
        _ => text,
    };
    if text.ends_with(" attribute") {
        return Some(MemberPage::Attribute);
    }
    if text.ends_with(" method") {
        return Some(MemberPage::Method);
    }
    let stem = page.strip_suffix(".html")?;
    let stem = match stem.rsplit_once('_') {
        Some((head, tail)) if tail.bytes().all(|b| b.is_ascii_digit()) => head,
        _ => stem,
    };
    if stem.ends_with("-attribute") {
        Some(MemberPage::Attribute)
    } else if stem.ends_with("-method") {
        Some(MemberPage::Method)
    } else {
        None
    }
}

/// The page of the handle type whose title `text` names as a whole phrase,
/// the longest title first; never `page` itself.
fn named_handle(text: &str, page: &str, titles: &[(String, String)]) -> Option<String> {
    let mut sorted: Vec<&(String, String)> = titles.iter().collect();
    sorted.sort_by_key(|(title, _)| std::cmp::Reverse(title.len()));
    sorted.into_iter().find_map(|(title, other)| {
        if other == page {
            return None;
        }
        let wanted = title.to_ascii_lowercase();
        let found = text.match_indices(&wanted).any(|(at, _)| {
            let before = text[..at].bytes().next_back();
            !before.is_some_and(|b| b.is_ascii_alphanumeric() || b == b'-')
        });
        found.then(|| other.clone())
    })
}

/// Some handle pages list one page under both `Attributes` and `Methods`
/// (`BUFFER-VALUE`). The page of an attribute has an `Access:` line and the
/// page of a method has none, so the page stays in one list only.
fn settle_double_pages(handle: &mut HandleType, index: &HandleIndex) {
    let attributes = handle.attributes.clone();
    let methods = handle.methods.clone();
    handle.methods.retain(|page| {
        !attributes.contains(page) || index.methods.get(page).is_some_and(|m| m.access.is_none())
    });
    handle.attributes.retain(|page| {
        !methods.contains(page)
            || index
                .attributes
                .get(page)
                .is_some_and(|m| m.access.is_some())
    });
}

/// The name, summary, type, access and syntax of an attribute or method page.
pub fn parse_member_page(doc: &Html) -> Option<HandleMember> {
    let h1_sel = Selector::parse("article.dita h1").ok()?;
    let p_sel = Selector::parse("article.dita section.section p.p").ok()?;
    let pre_sel = Selector::parse("article.dita pre.codeblock").ok()?;
    let title = doc
        .select(&h1_sel)
        .next()
        .map(|h| collapse(&h.text().collect::<String>()))
        .unwrap_or_default();
    let mut member = HandleMember {
        name: member_name(&title),
        summary: first_paragraph(doc)?,
        data_type: None,
        access: None,
        syntax: None,
    };
    for p in doc.select(&p_sel) {
        let text = collapse(&p.text().collect::<String>());
        if let Some(v) = labelled(&text, "Data type:").or_else(|| labelled(&text, "Return type:")) {
            member.data_type.get_or_insert(v);
        } else if let Some(v) = labelled(&text, "Access:") {
            member.access.get_or_insert(v);
        }
    }
    if title.contains("method") {
        member.syntax = doc
            .select(&pre_sel)
            .next()
            .map(|pre| collapse(&pre.text().collect::<String>()));
    }
    Some(member)
}

/// `ADD-NEW-FIELD( ) method` gives `ADD-NEW-FIELD`; `BATCH-MODE attribute`
/// gives `BATCH-MODE`.
fn member_name(title: &str) -> String {
    let word = title.split_whitespace().next().unwrap_or("");
    word.trim_end_matches("( )")
        .trim_end_matches('(')
        .to_string()
}

fn labelled(text: &str, label: &str) -> Option<String> {
    let rest = text.strip_prefix(label)?.trim();
    (!rest.is_empty()).then(|| rest.to_string())
}

fn first_paragraph(doc: &Html) -> Option<String> {
    let p_sel = Selector::parse("article.dita div.body p.p").ok()?;
    Some(
        doc.select(&p_sel)
            .map(|p: ElementRef| collapse(&p.text().collect::<String>()))
            .find(|t| !t.is_empty())
            .unwrap_or_default(),
    )
}

/// The words of `text`, one space between each, without the zero-width
/// spaces some titles hold.
fn collapse(text: &str) -> String {
    text.replace('\u{200b}', "")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
}

#[cfg(test)]
mod tests {
    use super::*;

    const HANDLE_HTML: &str = r#"<html><body><article class="dita"><h1>SESSION system handle</h1><div class="body refbody">
<section class="section" id="S__section_1"><p class="p">A handle to the current
ABL session object.</p></section>
<section class="section" id="S__attributes_2"><h2 class="title">Attributes </h2><table><tr><td><a class="xref" href="BATCH-MODE-attribute.html#BATCH-MODE-attribute">BATCH-MODE attribute</a></td></tr></table></section>
<section class="section" id="S__methods_3"><h2 class="title">Methods</h2><table><tr><td><a class="xref" href="ADD-SUPER-PROCEDURE-method.html#x">ADD-SUPER-PROCEDURE( ) method</a></td><td><a class="xref" href="HANDLE-attribute_2.html">HANDLE attribute</a></td><td><a class="xref" href="GET-MESSAGE-method-Handle.html">GET-MESSAGE( ) method (Handle)</a></td></tr></table></section>
<section class="section" id="S__see-also_4"><h2 class="title">See also</h2><a class="xref" href="Other-attribute.html">Other</a></section>
</div></article></body></html>"#;

    const SAME_AS_HTML: &str = r#"<html><body><article class="dita"><h1>ACTIVE-WINDOW system handle</h1><div class="body refbody">
<section class="section"><h2 class="title">Attributes </h2><p class="p">The ACTIVE-WINDOW handle has all
the attributes of a window widget.</p></section>
</div></article></body></html>"#;

    fn titles() -> Vec<(String, String)> {
        [
            ("SESSION system handle", "SESSION-system-handle.html"),
            (
                "ACTIVE-WINDOW system handle",
                "ACTIVE-WINDOW-system-handle.html",
            ),
            ("SHADOW-WINDOW widget", "SHADOW-WINDOW-widget.html"),
            ("WINDOW widget", "WINDOW-widget.html"),
        ]
        .map(|(t, p)| (t.to_string(), p.to_string()))
        .to_vec()
    }

    const METHOD_HTML: &str = r#"<html><body><article class="dita"><h1>ADD-NEW-FIELD( ) method</h1><div class="body refbody">
<section class="section"><p class="p">Adds a field
to the temp-table.</p><p class="p"><strong>Return type:</strong> LOGICAL</p>
<p class="p"><strong>Applies to:</strong> <a class="xref" href="Temp-table-object-handle.html">Temp-table</a></p></section>
<section class="section"><pre class="pre codeblock"><code>ADD-NEW-FIELD ( <var>field-name-exp</var> ,
  <var>datatype-exp</var> )</code></pre></section></div></article></body></html>"#;

    const ATTRIBUTE_HTML: &str = r#"<html><body><article class="dita"><h1>BATCH-MODE attribute</h1><div class="body refbody">
<section class="section"><p class="p">Indicates batch mode.</p>
<p class="p"><strong class="ph b">Data type:</strong> LOGICAL</p>
<p class="p"><strong class="ph b">Access:</strong> Read-only</p></section></div></article></body></html>"#;

    #[test]
    fn handle_page_lists_attribute_and_method_pages() {
        let doc = Html::parse_document(HANDLE_HTML);
        let h = parse_handle_page(
            &doc,
            "SESSION system handle",
            "SESSION-system-handle.html",
            &titles(),
        )
        .unwrap();
        assert_eq!(h.summary, "A handle to the current ABL session object.");
        assert_eq!(
            h.attributes,
            ["BATCH-MODE-attribute.html", "HANDLE-attribute_2.html"]
        );
        assert_eq!(
            h.methods,
            [
                "ADD-SUPER-PROCEDURE-method.html",
                "GET-MESSAGE-method-Handle.html"
            ]
        );
        assert_eq!(h.same_as, None);
    }

    #[test]
    fn a_handle_that_names_another_type_has_its_members() {
        let doc = Html::parse_document(SAME_AS_HTML);
        let page = "ACTIVE-WINDOW-system-handle.html";
        let h = parse_handle_page(&doc, "ACTIVE-WINDOW system handle", page, &titles()).unwrap();
        assert_eq!(h.same_as.as_deref(), Some("WINDOW-widget.html"));
        assert!(h.attributes.is_empty());
    }

    #[test]
    fn method_page_gives_return_type_and_syntax() {
        let m = parse_member_page(&Html::parse_document(METHOD_HTML)).unwrap();
        assert_eq!(m.name, "ADD-NEW-FIELD");
        assert_eq!(m.summary, "Adds a field to the temp-table.");
        assert_eq!(m.data_type.as_deref(), Some("LOGICAL"));
        assert_eq!(m.access, None);
        assert_eq!(
            m.syntax.as_deref(),
            Some("ADD-NEW-FIELD ( field-name-exp , datatype-exp )")
        );
    }

    #[test]
    fn attribute_page_gives_type_and_access() {
        let m = parse_member_page(&Html::parse_document(ATTRIBUTE_HTML)).unwrap();
        assert_eq!(m.name, "BATCH-MODE");
        assert_eq!(m.data_type.as_deref(), Some("LOGICAL"));
        assert_eq!(m.access.as_deref(), Some("Read-only"));
        assert_eq!(m.syntax, None);
    }

    fn member(access: Option<&str>) -> HandleMember {
        HandleMember {
            name: "X".to_string(),
            summary: String::new(),
            data_type: None,
            access: access.map(str::to_string),
            syntax: None,
        }
    }

    #[test]
    fn a_page_listed_twice_stays_in_the_list_of_its_kind() {
        let pages = ["A-method.html", "B-method.html"].map(str::to_string);
        let mut handle = HandleType {
            title: "T".to_string(),
            page: "T.html".to_string(),
            summary: String::new(),
            same_as: None,
            any_type: false,
            attributes: pages.to_vec(),
            methods: pages.to_vec(),
        };
        let mut index = HandleIndex {
            bundle_id: String::new(),
            docs_version: String::new(),
            docs_last_modified: String::new(),
            fetched_on: String::new(),
            handles: Vec::new(),
            attributes: BTreeMap::new(),
            methods: BTreeMap::new(),
        };
        for (page, access) in [
            ("A-method.html", Some("Read-only")),
            ("B-method.html", None),
        ] {
            index.attributes.insert(page.to_string(), member(access));
            index.methods.insert(page.to_string(), member(access));
        }
        settle_double_pages(&mut handle, &index);
        assert_eq!(handle.attributes, ["A-method.html"]);
        assert_eq!(handle.methods, ["B-method.html"]);
    }
}
