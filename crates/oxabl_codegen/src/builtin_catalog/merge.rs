//! The merge of a catalog with the types that another installation loads
//! (`docs/design/builtin-catalog.md`, "Another installation").
//!
//! A catalog has one base installation. Another one only adds the types that the base does not
//! load, so neither run replaces the facts of the other.

use super::dump::fold;
use super::write;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Release {
    pub openedge: String,
    pub proversion: String,
}

/// What the merge reads of one type.
#[derive(Debug, Clone, Deserialize)]
struct Facts {
    name: String,
    not_loaded: Option<u32>,
    source: Option<String>,
    #[serde(default)]
    tried: Vec<String>,
}

/// One type with the text that the file holds for it.
#[derive(Debug, Clone)]
pub struct Chunk {
    facts: Facts,
    text: String,
}

impl Chunk {
    pub fn new(text: String) -> Result<Chunk, String> {
        let facts = serde_json::from_str(&text).map_err(|e| format!("a type: {e}"))?;
        Ok(Chunk { facts, text })
    }

    pub fn is_loaded(&self) -> bool {
        self.facts.not_loaded.is_none()
    }

    /// The same type that does not load, tried on `tried` too.
    fn tried_on(mut self, tried: &[String]) -> Result<Chunk, String> {
        let Some(number) = self.facts.not_loaded else {
            return Ok(self);
        };
        let all: BTreeSet<&String> = self.facts.tried.iter().chain(tried).collect();
        let all: Vec<String> = all.into_iter().cloned().collect();
        self.text = write::not_loaded_text(&self.facts.name, number, &all)?;
        self.facts.tried = all;
        Ok(self)
    }
}

pub struct Document {
    pub openedge: String,
    pub proversion: String,
    pub sources: BTreeMap<String, Release>,
    pub types: Vec<Chunk>,
}

#[derive(Deserialize)]
struct FileJson {
    openedge: String,
    proversion: String,
    #[serde(default)]
    sources: BTreeMap<String, Release>,
    types: Vec<serde::de::IgnoredAny>,
}

const TYPES_START: &str = "\"types\": [\n";
const TYPES_END: &str = "\n  ]\n}\n";
const TYPE_BREAK: &str = ",\n    {\"name\":";

/// Read a catalog that `builtin-catalog` wrote. The text of each type is kept as it is.
pub fn read(text: &str) -> Result<Document, String> {
    let file: FileJson = serde_json::from_str(text).map_err(|e| format!("not a catalog: {e}"))?;
    let body = text
        .split_once(TYPES_START)
        .and_then(|(_, rest)| rest.strip_suffix(TYPES_END));
    let mut types = Vec::with_capacity(file.types.len());
    if let Some(body) = body {
        for (index, part) in body.split(TYPE_BREAK).enumerate() {
            let text = match index {
                0 => part.to_string(),
                _ => format!("    {{\"name\":{part}"),
            };
            types.push(Chunk::new(text)?);
        }
    }
    if types.len() != file.types.len() {
        return Err("not a catalog that `builtin-catalog` wrote".to_string());
    }
    Ok(Document {
        openedge: file.openedge,
        proversion: file.proversion,
        sources: file.sources,
        types,
    })
}

impl Document {
    /// This catalog with the types that `run`, on the installation `name`, adds.
    pub fn add_source(self, run: Document, name: &str) -> Result<Document, String> {
        if run.proversion != self.proversion {
            return Err(format!(
                "the dump is of version {}, the catalog of {}",
                run.proversion, self.proversion
            ));
        }
        let tried = [name.to_string()];
        let mut found = by_name(run.types);
        let mut types = Vec::with_capacity(self.types.len());
        for old in self.types {
            let new = found.remove(&fold(&old.facts.name));
            let own = old.facts.source.as_deref() == Some(name);
            if old.is_loaded() && !own {
                types.push(old);
                continue;
            }
            match new {
                Some(new) if new.is_loaded() || own => types.push(new),
                Some(_) => types.push(old.tried_on(&tried)?),
                None if own => {}
                None => types.push(old),
            }
        }
        types.extend(found.into_values());
        let mut sources = self.sources;
        sources.extend(run.sources);
        Ok(Document {
            openedge: self.openedge,
            proversion: self.proversion,
            sources,
            types,
        })
    }

    /// This run of the base installation, with what `old` holds from the other installations.
    pub fn keep_sources(self, old: Document) -> Result<Document, String> {
        if old.sources.is_empty() {
            return Ok(self);
        }
        let mut found = by_name(self.types);
        for chunk in old.types {
            let key = fold(&chunk.facts.name);
            let loads = found.get(&key).is_some_and(Chunk::is_loaded);
            if loads {
                continue;
            }
            if chunk.facts.source.is_some() {
                found.insert(key, chunk);
            } else if let Some(new) = found.remove(&key) {
                found.insert(key, new.tried_on(&chunk.facts.tried)?);
            }
        }
        Ok(Document {
            openedge: self.openedge,
            proversion: self.proversion,
            sources: old.sources,
            types: found.into_values().collect(),
        })
    }

    /// The text of the file: the types by folded name, and the sources that a type names.
    pub fn text(mut self) -> Result<String, String> {
        self.types
            .sort_by_cached_key(|chunk| fold(&chunk.facts.name));
        let named: BTreeSet<&String> = self
            .types
            .iter()
            .flat_map(|chunk| chunk.facts.source.iter().chain(&chunk.facts.tried))
            .collect();
        self.sources.retain(|name, _| named.contains(name));
        let texts: Vec<String> = self.types.into_iter().map(|chunk| chunk.text).collect();
        write::file_text(&self.openedge, &self.proversion, &self.sources, &texts)
    }
}

fn by_name(types: Vec<Chunk>) -> BTreeMap<String, Chunk> {
    types
        .into_iter()
        .map(|chunk| (fold(&chunk.facts.name), chunk))
        .collect()
}
