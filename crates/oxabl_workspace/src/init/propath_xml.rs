//! Bounded XML reader and translator for PDSOE `.propath` files.
//!
//! Reads the two-level `<propath>` / `<propathentry>` subset in `std` with
//! strict progress assertions and explicit limits, requiring no XML crate.

use std::collections::BTreeSet;
use std::path::Path;

use super::host::{Host, Kind};
use super::paths::{
    BasePlacement, Dialect, PathClass, classify, exclude_globs, is_procedure_library,
    push_entry_unique, push_string_unique,
};
use super::runtime::is_proversion;
use super::{
    EXCLUDES_MAX, Entry, InitError, Line, LineKind, PROPATH_ENTRIES_MAX, Plan, TEXT_BYTES_MAX,
    XML_ATTRIBUTES_MAX, XML_TAGS_MAX,
};

/// Parsed `.propath` document.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Document {
    pub(crate) version: Option<String>,
    pub(crate) entries: Vec<RawEntry>,
}

/// One `<propathentry>` element with its 1-based line number.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct RawEntry {
    pub(crate) line: u32,
    pub(crate) attributes: Vec<(String, String)>,
}

/// XML parse error with 1-based line number.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct XmlError {
    pub(crate) line: u32,
    pub(crate) message: String,
}

impl std::fmt::Display for XmlError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "line {}: {}", self.line, self.message)
    }
}

/// Parse a `.propath` XML document.
pub(crate) fn parse(input: &str) -> Result<Document, XmlError> {
    let text = input.strip_prefix('\u{FEFF}').unwrap_or(input);
    let mut cursor = Cursor::new(text);
    cursor.skip_misc()?;
    if cursor.eof() {
        return Err(cursor.error("expected <propath> root element"));
    }
    let (version, self_closing) = cursor.parse_root_open()?;
    let mut entries = Vec::new();
    if !self_closing {
        parse_children(&mut cursor, &mut entries)?;
    }
    cursor.skip_misc()?;
    if !cursor.eof() {
        return Err(cursor.error("unexpected content after </propath>"));
    }
    assert!(u32::try_from(entries.len()).unwrap_or(u32::MAX) <= PROPATH_ENTRIES_MAX);
    Ok(Document { version, entries })
}

fn parse_children(cursor: &mut Cursor<'_>, entries: &mut Vec<RawEntry>) -> Result<(), XmlError> {
    loop {
        let before = cursor.pos;
        cursor.skip_misc()?;
        if cursor.eof() {
            return Err(cursor.error("unclosed <propath> element"));
        }
        if cursor.starts_with("</") {
            cursor.parse_close_tag("propath")?;
            return Ok(());
        }
        let entry = cursor.parse_entry()?;
        if u32::try_from(entries.len()).unwrap_or(u32::MAX) >= PROPATH_ENTRIES_MAX {
            return Err(cursor.error(&format!(
                "propathentry has more than {PROPATH_ENTRIES_MAX} entries"
            )));
        }
        entries.push(entry);
        assert!(cursor.pos > before);
    }
}

struct OpenTag {
    name: String,
    attributes: Vec<(String, String)>,
    self_closing: bool,
}

struct Cursor<'a> {
    text: &'a str,
    pos: usize,
    line: u32,
    tags_seen: u32,
}

impl<'a> Cursor<'a> {
    fn new(text: &'a str) -> Self {
        Self {
            text,
            pos: 0,
            line: 1,
            tags_seen: 0,
        }
    }

    fn eof(&self) -> bool {
        self.pos >= self.text.len()
    }

    fn rest(&self) -> &'a str {
        &self.text[self.pos..]
    }

    fn starts_with(&self, prefix: &str) -> bool {
        self.rest().starts_with(prefix)
    }

    fn advance(&mut self, bytes: usize) {
        let next = self.pos + bytes;
        let newlines = self.text[self.pos..next]
            .bytes()
            .filter(|&b| b == b'\n')
            .count();
        self.line = self
            .line
            .saturating_add(u32::try_from(newlines).unwrap_or(u32::MAX));
        self.pos = next;
    }

    fn line(&self) -> u32 {
        self.line
    }

    fn error(&self, message: &str) -> XmlError {
        XmlError {
            line: self.line,
            message: message.to_string(),
        }
    }

    fn bump_tag(&mut self) -> Result<(), XmlError> {
        self.tags_seen = self.tags_seen.saturating_add(1);
        if self.tags_seen > XML_TAGS_MAX {
            return Err(self.error(&format!("more than {XML_TAGS_MAX} XML tags")));
        }
        Ok(())
    }

    fn skip_ws(&mut self) {
        let rest = self.rest();
        let trimmed = rest.trim_start_matches([' ', '\t', '\n', '\r']);
        self.advance(rest.len() - trimmed.len());
    }

    fn skip_misc(&mut self) -> Result<(), XmlError> {
        loop {
            let before = self.pos;
            self.skip_ws();
            if self.starts_with("<?") {
                self.bump_tag()?;
                self.skip_until("?>", "unterminated processing instruction")?;
            } else if self.starts_with("<!--") {
                self.bump_tag()?;
                self.skip_until("-->", "unterminated comment")?;
            } else if self.starts_with("<!DOCTYPE") {
                return Err(self.error("<!DOCTYPE is not supported"));
            } else if self.starts_with("<![CDATA[") {
                return Err(self.error("<![CDATA[ is not supported"));
            } else {
                break;
            }
            assert!(self.pos > before);
        }
        Ok(())
    }

    fn skip_until(&mut self, end: &str, message: &str) -> Result<(), XmlError> {
        let start_line = self.line();
        if let Some(offset) = self.rest().find(end) {
            self.advance(offset + end.len());
            Ok(())
        } else {
            Err(XmlError {
                line: start_line,
                message: message.to_string(),
            })
        }
    }

    fn parse_root_open(&mut self) -> Result<(Option<String>, bool), XmlError> {
        let tag = self.parse_open_tag()?;
        if tag.name != "propath" {
            return Err(self.error(&format!("expected <propath>, found <{}>", tag.name)));
        }
        let version = tag
            .attributes
            .into_iter()
            .find(|(key, _)| key == "version")
            .map(|(_, val)| val);
        Ok((version, tag.self_closing))
    }

    fn parse_entry(&mut self) -> Result<RawEntry, XmlError> {
        let line = self.line();
        let tag = self.parse_open_tag()?;
        if tag.name != "propathentry" {
            return Err(XmlError {
                line,
                message: format!("expected <propathentry>, found <{}>", tag.name),
            });
        }
        if !tag.self_closing {
            self.skip_ws();
            if !self.starts_with("</") {
                return Err(self.error("unexpected content inside <propathentry>"));
            }
            self.parse_close_tag("propathentry")?;
        }
        Ok(RawEntry {
            line,
            attributes: tag.attributes,
        })
    }

    fn parse_open_tag(&mut self) -> Result<OpenTag, XmlError> {
        if !self.starts_with("<") || self.starts_with("</") {
            return Err(self.error("expected start tag"));
        }
        self.bump_tag()?;
        self.pos += 1;
        let name = self.read_name()?;
        let mut attributes = Vec::new();
        let mut seen = BTreeSet::new();
        loop {
            let before = self.pos;
            let had_ws = self.skip_ws_counted();
            if self.starts_with("/>") {
                self.pos += 2;
                return Ok(OpenTag {
                    name,
                    attributes,
                    self_closing: true,
                });
            }
            if self.starts_with(">") {
                self.pos += 1;
                return Ok(OpenTag {
                    name,
                    attributes,
                    self_closing: false,
                });
            }
            if self.eof() {
                return Err(self.error("unterminated start tag"));
            }
            if !had_ws {
                return Err(self.error("expected whitespace before attribute"));
            }
            let (key, val) = self.read_attribute()?;
            if !seen.insert(key.clone()) {
                return Err(self.error(&format!("duplicate attribute \"{key}\"")));
            }
            if u32::try_from(attributes.len()).unwrap_or(u32::MAX) >= XML_ATTRIBUTES_MAX {
                return Err(self.error(&format!(
                    "tag has more than {XML_ATTRIBUTES_MAX} attributes"
                )));
            }
            attributes.push((key, val));
            assert!(self.pos > before);
        }
    }

    fn parse_close_tag(&mut self, expected: &str) -> Result<(), XmlError> {
        if !self.starts_with("</") {
            return Err(self.error("expected closing tag"));
        }
        self.bump_tag()?;
        self.pos += 2;
        let name = self.read_name()?;
        if name != expected {
            return Err(self.error(&format!("expected </{expected}>, found </{name}>")));
        }
        self.skip_ws();
        if !self.starts_with(">") {
            return Err(self.error("expected '>' to close tag"));
        }
        self.pos += 1;
        Ok(())
    }

    fn skip_ws_counted(&mut self) -> bool {
        let before = self.pos;
        self.skip_ws();
        self.pos > before
    }

    fn read_name(&mut self) -> Result<String, XmlError> {
        let rest = self.rest();
        let mut bytes = rest.bytes();
        let Some(first) = bytes.next() else {
            return Err(self.error("expected XML name"));
        };
        if !(first.is_ascii_alphabetic() || first == b'_' || first == b':') {
            return Err(self.error("invalid XML name"));
        }
        let len = 1 + bytes
            .take_while(|&b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.' | b':' | b'-'))
            .count();
        if u64::try_from(len).unwrap_or(u64::MAX) > TEXT_BYTES_MAX {
            return Err(self.error(&format!("XML name exceeds {TEXT_BYTES_MAX} bytes")));
        }
        self.pos += len;
        Ok(rest[..len].to_string())
    }

    fn read_attribute(&mut self) -> Result<(String, String), XmlError> {
        let key = self.read_name()?;
        self.skip_ws();
        if !self.starts_with("=") {
            return Err(self.error("expected '=' after attribute name"));
        }
        self.pos += 1;
        self.skip_ws();
        let quote = match self.rest().as_bytes().first().copied() {
            Some(b'"') => '"',
            Some(b'\'') => '\'',
            _ => return Err(self.error("expected quoted attribute value")),
        };
        let start_line = self.line();
        self.pos += 1;
        let value = self.read_quoted_value(quote, start_line)?;
        Ok((key, value))
    }

    fn read_quoted_value(&mut self, quote: char, start_line: u32) -> Result<String, XmlError> {
        let rest = self.rest();
        let Some(end_offset) = rest.find(quote) else {
            return Err(XmlError {
                line: start_line,
                message: "unterminated attribute value".to_string(),
            });
        };
        let raw = &rest[..end_offset];
        if u64::try_from(raw.len()).unwrap_or(u64::MAX) > TEXT_BYTES_MAX {
            return Err(XmlError {
                line: start_line,
                message: format!("attribute value exceeds {TEXT_BYTES_MAX} bytes"),
            });
        }
        if raw.contains('<') {
            return Err(XmlError {
                line: start_line,
                message: "'<' is not allowed inside an attribute value".to_string(),
            });
        }
        self.advance(end_offset + quote.len_utf8());
        decode_entities(raw, start_line)
    }
}

fn decode_entities(raw: &str, line: u32) -> Result<String, XmlError> {
    let mut out = String::with_capacity(raw.len());
    let mut index = 0;
    while index < raw.len() {
        let rest = &raw[index..];
        let Some(amp) = rest.find('&') else {
            out.push_str(rest);
            break;
        };
        out.push_str(&rest[..amp]);
        let after_amp = &rest[amp + 1..];
        let Some(semi) = after_amp.find(';') else {
            return Err(XmlError {
                line,
                message: "unterminated XML entity".to_string(),
            });
        };
        let entity = &after_amp[..semi];
        out.push(resolve_entity(entity, line)?);
        let next = index + amp + 1 + semi + 1;
        assert!(next > index);
        index = next;
    }
    Ok(out)
}

fn resolve_entity(entity: &str, line: u32) -> Result<char, XmlError> {
    match entity {
        "amp" => Ok('&'),
        "lt" => Ok('<'),
        "gt" => Ok('>'),
        "quot" => Ok('"'),
        "apos" => Ok('\''),
        other => {
            if let Some(num) = other.strip_prefix('#') {
                let code =
                    if let Some(hex) = num.strip_prefix('x').or_else(|| num.strip_prefix('X')) {
                        if !hex.is_empty() && hex.bytes().all(|b| b.is_ascii_hexdigit()) {
                            u32::from_str_radix(hex, 16).ok()
                        } else {
                            None
                        }
                    } else if !num.is_empty() && num.bytes().all(|b| b.is_ascii_digit()) {
                        num.parse::<u32>().ok()
                    } else {
                        None
                    };
                if let Some(ch) = code.and_then(char::from_u32) {
                    return Ok(ch);
                }
            }
            Err(XmlError {
                line,
                message: format!("unknown XML entity \"&{entity};\""),
            })
        }
    }
}

/// Context shared while translating `.propath` entries.
pub(crate) struct TranslateContext<'a> {
    pub(crate) host: &'a dyn Host,
    pub(crate) dir: &'a Path,
    pub(crate) source_path: &'a Path,
    pub(crate) placement: &'a BasePlacement,
}

/// Translate a parsed `.propath` [`Document`] into `plan`.
pub(crate) fn translate(
    ctx: &TranslateContext<'_>,
    doc: &Document,
    plan: &mut Plan,
) -> Result<(), InitError> {
    if let Some(version) = &doc.version {
        let trimmed = version.trim();
        if is_proversion(trimmed) {
            plan.preprocessor.proversion_hint = Some(trimmed.to_string());
            plan.report.push(Line {
                kind: LineKind::Suggested,
                text: format!(
                    "workspace.preprocessor.proversion = \"{trimmed}\" \
                     (the version that wrote .propath; check it)"
                ),
            });
        }
    }

    let mut state = PropathState::default();
    for (idx, raw) in doc.entries.iter().enumerate() {
        let entry_num = u32::try_from(idx).unwrap_or(u32::MAX).saturating_add(1);
        translate_entry(ctx, entry_num, raw, plan, &mut state)?;
    }
    finish_propath_state(plan, &state);
    Ok(())
}

#[derive(Default)]
struct PropathState {
    whole_root: bool,
    active_sources: u32,
    build_outputs: Vec<Option<PathClass>>,
    unknown_attrs: BTreeSet<String>,
}

struct ParsedAttrs<'a> {
    kind: Option<&'a str>,
    path: Option<&'a str>,
    output: Option<&'a str>,
    excluding: Option<&'a str>,
    env: Option<&'a str>,
    platform: Option<&'a str>,
}

fn extract_attrs<'a>(raw: &'a RawEntry, unknown: &mut BTreeSet<String>) -> ParsedAttrs<'a> {
    let mut parsed = ParsedAttrs {
        kind: None,
        path: None,
        output: None,
        excluding: None,
        env: None,
        platform: None,
    };
    for (key, val) in &raw.attributes {
        match key.as_str() {
            "kind" => parsed.kind = Some(val.as_str()),
            "path" => parsed.path = Some(val.as_str()),
            "output" => parsed.output = Some(val.as_str()),
            "excluding" => parsed.excluding = Some(val.as_str()),
            "env" => parsed.env = Some(val.as_str()),
            "platform" => parsed.platform = Some(val.as_str()),
            "name" => {}
            other => {
                unknown.insert(other.to_string());
            }
        }
    }
    parsed
}

fn translate_entry(
    ctx: &TranslateContext<'_>,
    entry_num: u32,
    raw: &RawEntry,
    plan: &mut Plan,
    state: &mut PropathState,
) -> Result<(), InitError> {
    let attrs = extract_attrs(raw, &mut state.unknown_attrs);
    let (Some(_kind), Some(path)) = (attrs.kind, attrs.path) else {
        plan.report.push(Line {
            kind: LineKind::Skipped,
            text: format!(
                "propathentry {entry_num} (line {}): no kind or no path",
                raw.line
            ),
        });
        return Ok(());
    };
    if let Some(env_val) = attrs.env {
        if !env_val.eq_ignore_ascii_case("all") && !env_val.eq_ignore_ascii_case("tty") {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "propathentry {entry_num} \"{path}\": for the environment \"{env_val}\""
                ),
            });
            return Ok(());
        }
    }
    if let Some(plat_val) = attrs.platform {
        if !plat_val.eq_ignore_ascii_case("all") {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "propathentry {entry_num} \"{path}\": for the platform \"{plat_val}\""
                ),
            });
            return Ok(());
        }
    }
    dispatch_propath_kind(ctx, entry_num, &attrs, plan, state)
}

fn dispatch_propath_kind(
    ctx: &TranslateContext<'_>,
    entry_num: u32,
    attrs: &ParsedAttrs<'_>,
    plan: &mut Plan,
    state: &mut PropathState,
) -> Result<(), InitError> {
    let (Some(kind), Some(path)) = (attrs.kind, attrs.path) else {
        return Ok(());
    };
    let lower = kind.to_ascii_lowercase();
    if lower == "con" {
        plan.report.push(Line {
            kind: LineKind::Skipped,
            text: format!(
                "propathentry {entry_num} \"{path}\": a PDSOE container; \
                 the workers add the installation's own PROPATH"
            ),
        });
        return Ok(());
    }
    let classified = classify(path, Dialect::Propath, ctx.placement);
    match lower.as_str() {
        "src" => {
            let entry = SrcEntry {
                entry_num,
                raw_path: path,
                output: attrs.output,
                excluding: attrs.excluding,
                classified,
            };
            apply_src_entry(ctx, &entry, plan, state)
        }
        "dir" | "folder" => {
            handle_propath_dir(entry_num, path, classified, false, plan);
            Ok(())
        }
        "lib" => {
            handle_propath_dir(entry_num, path, classified, true, plan);
            Ok(())
        }
        "file" => {
            if is_procedure_library(path) {
                handle_propath_dir(entry_num, path, classified, true, plan);
            } else {
                plan.report.push(Line {
                    kind: LineKind::Skipped,
                    text: format!(
                        "propathentry {entry_num} \"{path}\": \
                         a file entry that is not a procedure library"
                    ),
                });
            }
            Ok(())
        }
        _ => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("propathentry {entry_num} \"{path}\": unknown kind \"{kind}\""),
            });
            Ok(())
        }
    }
}

struct SrcEntry<'a> {
    entry_num: u32,
    raw_path: &'a str,
    output: Option<&'a str>,
    excluding: Option<&'a str>,
    classified: PathClass,
}

fn apply_src_entry(
    ctx: &TranslateContext<'_>,
    entry: &SrcEntry<'_>,
    plan: &mut Plan,
    state: &mut PropathState,
) -> Result<(), InitError> {
    match &entry.classified {
        PathClass::Portable(portable) => {
            if super::paths::is_dlc_path(portable) {
                push_entry_unique(&mut plan.include_paths, Entry::active(portable.clone()));
                plan.report.push(Line {
                    kind: LineKind::Skipped,
                    text: format!(
                        "propathentry {}: a source entry below $DLC cannot hold compile units",
                        entry.entry_num
                    ),
                });
                return Ok(());
            }
            record_portable_src(ctx, entry, portable.clone(), plan, state)
        }
        PathClass::Outside(outside) => {
            push_entry_unique(
                &mut plan.include_paths,
                Entry::commented(outside.clone(), "a path outside the project"),
            );
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "propathentry {} \"{outside}\": a path outside the project; \
                     it is a comment in the file",
                    entry.entry_num
                ),
            });
            Ok(())
        }
        PathClass::Rejected(reason) => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!(
                    "propathentry {} \"{}\": {reason}",
                    entry.entry_num, entry.raw_path
                ),
            });
            Ok(())
        }
    }
}

fn record_portable_src(
    ctx: &TranslateContext<'_>,
    entry: &SrcEntry<'_>,
    portable: String,
    plan: &mut Plan,
    state: &mut PropathState,
) -> Result<(), InitError> {
    state.active_sources = state.active_sources.saturating_add(1);
    push_entry_unique(&mut plan.include_paths, Entry::active(portable.clone()));
    if portable == "." {
        state.whole_root = true;
        plan.directories.clear();
    } else if !state.whole_root {
        let exists = ctx.host.kind(&ctx.dir.join(&portable)) == Kind::Directory;
        if exists {
            push_entry_unique(&mut plan.directories, Entry::active(portable.clone()));
        } else {
            push_entry_unique(
                &mut plan.directories,
                Entry::commented(portable.clone(), "not a directory"),
            );
            plan.report.push(Line {
                kind: LineKind::Warning,
                text: format!(
                    "propathentry {} \"{portable}\" is not a directory",
                    entry.entry_num
                ),
            });
        }
    }
    let out_class = entry
        .output
        .map(|val| classify(val, Dialect::Propath, ctx.placement));
    state.build_outputs.push(out_class);
    if let Some(excl) = entry.excluding {
        apply_excludes(ctx.source_path, &portable, excl, '|', plan)?;
    }
    Ok(())
}

fn handle_propath_dir(
    entry_num: u32,
    raw_path: &str,
    classified: PathClass,
    force_library: bool,
    plan: &mut Plan,
) {
    match classified {
        PathClass::Portable(portable) => {
            let is_lib = force_library || is_procedure_library(&portable);
            push_entry_unique(&mut plan.include_paths, Entry::active(portable.clone()));
            if is_lib {
                plan.report.push(Line {
                    kind: LineKind::Note,
                    text: format!(
                        "propathentry {entry_num} \"{portable}\" is a procedure library; \
                         the analysis does not search r-code"
                    ),
                });
            }
        }
        PathClass::Outside(outside) => {
            if force_library || is_procedure_library(&outside) {
                let lib_name = super::register_external_library(plan, &outside);
                push_entry_unique(
                    &mut plan.include_paths,
                    Entry::commented(format!("$LIB:{lib_name}"), "a library outside the project"),
                );
                plan.report.push(Line {
                    kind: LineKind::Suggested,
                    text: format!("build.libraries.{lib_name}"),
                });
            } else {
                push_entry_unique(
                    &mut plan.include_paths,
                    Entry::commented(outside.clone(), "a path outside the project"),
                );
                plan.report.push(Line {
                    kind: LineKind::Skipped,
                    text: format!(
                        "propathentry {entry_num} \"{outside}\": a path outside the project; \
                         it is a comment in the file"
                    ),
                });
            }
        }
        PathClass::Rejected(reason) => {
            plan.report.push(Line {
                kind: LineKind::Skipped,
                text: format!("propathentry {entry_num} \"{raw_path}\": {reason}"),
            });
        }
    }
}

pub(crate) fn apply_excludes(
    source_path: &Path,
    base: &str,
    patterns: &str,
    separator: char,
    plan: &mut Plan,
) -> Result<(), InitError> {
    let (accepted, refused) =
        exclude_globs(base, patterns, separator).map_err(|count| InitError::Limit {
            path: source_path.to_path_buf(),
            what: "exclude patterns in one entry".to_string(),
            count,
            max: super::PATTERNS_PER_ENTRY_MAX,
        })?;
    for bad in refused {
        plan.report.push(Line {
            kind: LineKind::Skipped,
            text: format!("exclude pattern \"{bad}\": not a valid glob"),
        });
    }
    for glob in accepted {
        push_string_unique(&mut plan.exclude, glob);
        let count = u32::try_from(plan.exclude.len()).unwrap_or(u32::MAX);
        if count > EXCLUDES_MAX {
            return Err(InitError::Limit {
                path: source_path.to_path_buf(),
                what: "exclude".to_string(),
                count,
                max: EXCLUDES_MAX,
            });
        }
    }
    Ok(())
}

fn finish_propath_state(plan: &mut Plan, state: &PropathState) {
    if !state.unknown_attrs.is_empty() {
        let names: Vec<&str> = state.unknown_attrs.iter().map(String::as_str).collect();
        plan.report.push(Line {
            kind: LineKind::Note,
            text: format!(
                "propathentry attributes not read: {}",
                super::format_bounded_list(&names)
            ),
        });
    }
    if state.active_sources == 0 {
        plan.report.push(Line {
            kind: LineKind::Warning,
            text: "the project has no source entry below the project; \
                   directories is not set, so oxabl takes the whole directory"
                .to_string(),
        });
    } else {
        super::apply_build_output_suggestions(plan, &state.build_outputs);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::init::host::test_host::MemoryHost;
    use crate::init::{BuildSuggestion, Environment, Origin, render, verify};

    #[test]
    fn parse_valid_propath_and_entities() {
        let xml = "\u{FEFF}<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"no\"?>\n\
            <!-- header comment -->\n\
            <propath version=\"11.7\" xmlns:xsi=\"http://example.invalid\">\n\
                <propathentry env=\"all\" kind=\"src\" path=\"@{ROOT}\\src\" \
                    output=\"@{ROOT}\\rcode\" excluding=\"gen/**|tmp/\"/>\n\
                <propathentry env=\"all\" kind=\"dir\" path='@{ROOT}\\a&amp;b' \
                    name=\"a &gt; b\"></propathentry>\n\
                <propathentry env=\"gui\" kind=\"con\" path=\"com.openedge.pdt.text.GUI_LIBRARIES\"/>\n\
            </propath>\n";
        let doc = parse(xml).unwrap();
        assert_eq!(doc.version.as_deref(), Some("11.7"));
        assert_eq!(doc.entries.len(), 3);
        assert_eq!(doc.entries[1].attributes[2].1, "@{ROOT}\\a&b");
        assert_eq!(doc.entries[1].attributes[3].1, "a > b");
    }

    #[test]
    fn parse_rejects_malformed_xml_with_line_numbers() {
        let cases = [
            ("", 1),
            ("<other/>", 1),
            ("<!DOCTYPE propath><propath/>", 1),
            ("<propath><![CDATA[x]]></propath>", 1),
            ("<propath>\n  text\n</propath>", 2),
            (
                "<propath>\n  <propathentry a=\"1\" a=\"2\"/>\n</propath>",
                2,
            ),
            ("<propath>\n  <propathentry a=\"unclosed/>\n</propath>", 2),
            ("<propath>\n  <unknown/>\n</propath>", 2),
            ("<propath><propathentry a=\"&bogus;\"/></propath>", 1),
            ("<propath/><propath/>", 1),
            ("<!-- unclosed", 1),
        ];
        for (input, expected_line) in cases {
            let err = parse(input).unwrap_err();
            assert_eq!(err.line, expected_line, "input {input:?}: {err}");
        }
    }

    #[test]
    fn parse_enforces_entry_attribute_and_value_limits() {
        let ok_entries: String = (0..PROPATH_ENTRIES_MAX)
            .map(|i| format!("<propathentry kind=\"dir\" path=\"d{i}\"/>"))
            .collect();
        assert!(parse(&format!("<propath>{ok_entries}</propath>")).is_ok());

        let too_many_entries: String = (0..=PROPATH_ENTRIES_MAX)
            .map(|i| format!("<propathentry kind=\"dir\" path=\"d{i}\"/>"))
            .collect();
        assert!(parse(&format!("<propath>{too_many_entries}</propath>")).is_err());

        let ok_attrs: String = (0..XML_ATTRIBUTES_MAX)
            .map(|i| format!(" a{i}=\"v\""))
            .collect();
        assert!(parse(&format!("<propath><propathentry{ok_attrs}/></propath>")).is_ok());

        let too_many_attrs: String = (0..=XML_ATTRIBUTES_MAX)
            .map(|i| format!(" a{i}=\"v\""))
            .collect();
        assert!(
            parse(&format!(
                "<propath><propathentry{too_many_attrs}/></propath>"
            ))
            .is_err()
        );

        let ok_val = "a".repeat(usize::try_from(TEXT_BYTES_MAX).unwrap());
        assert!(
            parse(&format!(
                "<propath><propathentry path=\"{ok_val}\"/></propath>"
            ))
            .is_ok()
        );
        let bad_val = "a".repeat(usize::try_from(TEXT_BYTES_MAX + 1).unwrap());
        assert!(
            parse(&format!(
                "<propath><propathentry path=\"{bad_val}\"/></propath>"
            ))
            .is_err()
        );
        assert!(
            parse(&format!(
                "<propath><propathentry {bad_val}=\"x\"/></propath>"
            ))
            .is_err()
        );

        let many_comments = "<!---->\n".repeat(usize::try_from(XML_TAGS_MAX + 5).unwrap());
        assert!(parse(&format!("<propath>{many_comments}</propath>")).is_err());

        assert!(parse("<propath><propathentry path=\"&#+65;\"/></propath>").is_err());
    }

    #[test]
    fn translate_propath_round_trips_through_render_and_verify() {
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<propath version="11.7">
    <propathentry env="all" kind="src" path="@{ROOT}\src" output="@{ROOT}\rcode" platform="All"/>
    <propathentry env="all" kind="dir" path="@{ROOT}\inc" platform="All"/>
    <propathentry env="gui" kind="con" path="com.openedge.pdt.text.GUI_LIBRARIES" platform="All"/>
    <propathentry env="all" kind="dir" path="@{WORK}" platform="All"/>
</propath>"#;
        let doc = parse(xml).unwrap();
        let mut host = MemoryHost::new();
        host.add_dir("/p/src");
        let mut plan = Plan {
            origin: Origin::PropathXml {
                file: ".propath".to_string(),
            },
            name: "p".to_string(),
            directories: Vec::new(),
            include_paths: Vec::new(),
            exclude: Vec::new(),
            root_extensions: None,
            encoding: None,
            schema_files: Vec::new(),
            schema_databases: Vec::new(),
            preprocessor: Environment::default(),
            build: BuildSuggestion::default(),
            report: Vec::new(),
        };
        let ctx = TranslateContext {
            host: &host,
            dir: Path::new("/p"),
            source_path: Path::new("/p/.propath"),
            placement: &BasePlacement::Prefix(String::new()),
        };
        translate(&ctx, &doc, &mut plan).unwrap();
        assert_eq!(plan.preprocessor.proversion, None);
        assert_eq!(plan.preprocessor.proversion_hint.as_deref(), Some("11.7"));
        assert_eq!(plan.build.output.as_deref(), Some("rcode"));
        let rendered = render(&plan);
        verify(&rendered, &plan).unwrap();
    }
}
