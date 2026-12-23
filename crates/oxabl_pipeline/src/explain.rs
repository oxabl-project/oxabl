//! Version 1 of the independent `explain` document. Analyze is unchanged.

use std::fmt::Write;

use oxabl_effects::{Access, FieldSet, Join, LoopKey, Op, Shape, summary::SummaryLock};
use oxabl_scope::{Lock, Table};
use rustc_hash::FxHashMap;
use serde::Serialize;

use crate::EffectFile;
use crate::relations::{Relation, RelationOverrides, Relations, relation_json};
use crate::usage::FileUsage;

#[derive(Serialize)]
struct Document<'a> {
    version: u32,
    file: &'a str,
    coordinates: &'static str,
    units: Vec<Unit>,
    /// The relations this file's joins and the schema show; absent when the
    /// caller made none.
    #[serde(skip_serializing_if = "Option::is_none")]
    relations: Option<RelationsDoc>,
}

#[derive(Serialize)]
struct RelationsDoc {
    /// The relations come from this file's joins only.
    scope: &'static str,
    /// The objects of `oxabl effects --relations --json`.
    relations: Vec<serde_json::Value>,
    warnings: Vec<String>,
    /// The text line of each relation.
    #[serde(skip)]
    lines: Vec<String>,
}

impl RelationsDoc {
    fn of(relations: &Relations) -> RelationsDoc {
        RelationsDoc {
            scope: "file",
            relations: relations.all().iter().map(relation_json).collect(),
            warnings: relations.warnings().to_vec(),
            lines: relations.all().iter().map(relation_line).collect(),
        }
    }
}

/// One relation as a line of the text output.
fn relation_line(relation: &Relation) -> String {
    let pairs: Vec<String> = relation
        .pairs
        .iter()
        .map(|(from, to)| format!("{from} = {to}"))
        .collect();
    let kinds: Vec<&str> = relation.evidence.iter().map(|e| e.as_str()).collect();
    format!(
        "  {} -> {} {}% {} ({}; key {}): {}\n",
        relation.from,
        relation.to,
        relation.confidence / 10,
        relation.state.as_str(),
        pairs.join(", "),
        relation.key,
        kinds.join(", ")
    )
}

#[derive(Serialize)]
struct Unit {
    kind: String,
    name: Option<String>,
    line: usize,
    effects: Vec<Effect>,
    summary: Transitive,
}

#[derive(Serialize)]
struct Effect {
    table: String,
    operation: String,
    lock: String,
    shape: String,
    line: Option<usize>,
    index: Option<String>,
    reason: Option<String>,
    via: Option<String>,
    /// What the statement shows about its own buffer; direct effects only.
    #[serde(skip_serializing_if = "Option::is_none")]
    fields: Option<Fields>,
    /// The comparisons with a field of another buffer; direct effects only.
    #[serde(skip_serializing_if = "Option::is_none")]
    joins: Option<Vec<JoinRow>>,
    /// What the key of a search in a loop depends on; direct effects only.
    #[serde(skip_serializing_if = "Option::is_none")]
    loop_key: Option<LoopKeyRow>,
}

#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
enum LoopKeyRow {
    Invariant,
    Row { on: Vec<String> },
}

impl LoopKeyRow {
    fn of(key: &LoopKey) -> LoopKeyRow {
        match key {
            LoopKey::Invariant => LoopKeyRow::Invariant,
            LoopKey::Row(names) => LoopKeyRow::Row { on: names.clone() },
        }
    }
}

#[derive(Serialize)]
struct Fields {
    read: Vec<String>,
    written: Vec<String>,
    all_read: bool,
    all_written: bool,
    /// The fields an `EXCEPT` list leaves out of `all_written`.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    except: Vec<String>,
}

#[derive(Serialize)]
struct JoinRow {
    field: String,
    other_buffer: String,
    other_table: String,
    other_field: String,
    op: &'static str,
    kind: &'static str,
    line: usize,
    conjunct: bool,
}

impl Fields {
    fn of(set: &FieldSet) -> Fields {
        Fields {
            read: set.read.clone(),
            written: set.written.clone(),
            all_read: set.all_read,
            all_written: set.all_written,
            except: set.except.clone(),
        }
    }

    /// Add the fields of another part of the same statement.
    fn add(&mut self, set: &FieldSet) {
        for (into, from) in [
            (&mut self.read, &set.read),
            (&mut self.written, &set.written),
            (&mut self.except, &set.except),
        ] {
            for field in from {
                if !into.contains(field) {
                    into.push(field.clone());
                }
            }
        }
        self.all_read |= set.all_read;
        self.all_written |= set.all_written;
    }

    fn is_empty(&self) -> bool {
        self.read.is_empty() && self.written.is_empty() && !self.all_read && !self.all_written
    }
}

#[derive(Serialize)]
struct Transitive {
    complete: bool,
    partial: Vec<String>,
    recursive: bool,
    effects: Vec<Effect>,
}

fn table(t: &Table) -> String {
    match t {
        Table::Database {
            name,
            database: None,
            ..
        } => name.clone(),
        Table::Database {
            name,
            database: Some(database),
            ..
        } => format!("{database}.{name}"),
        Table::TempTable { name, .. } => format!("tt:{name}"),
        Table::Unknown(n) | Table::Ambiguous { name: n, .. } | Table::NotKnown { name: n, .. } => {
            format!("?:{n}")
        }
    }
}

fn lock(l: Option<&Lock>) -> String {
    match l {
        None => "n/a".into(),
        Some(Lock::Explicit(m)) => m.as_str().into(),
        Some(Lock::Default) => "share-lock(default)".into(),
        Some(Lock::TempTable) => "n/a".into(),
        Some(Lock::Unknown(u)) => format!("unknown({})", u.as_str()),
    }
}

impl EffectFile {
    /// The relations that the joins of this file and the schema show, for the
    /// tables that the file touches. The expansion is the one these effects were made from; without it (a fatal
    /// preprocessing failure) there are none.
    pub fn relations(
        &self,
        root: &std::path::Path,
        expansion: &crate::Expansion,
        schema: &oxabl_schema::Schema,
        overrides: &RelationOverrides,
    ) -> Relations {
        let Some(expanded) = expansion.expanded() else {
            return Relations::default();
        };
        let usage = FileUsage::of(root, expanded, &self.effects, schema, None);
        Relations::infer_touching(
            schema,
            usage.join_evidence(0),
            overrides,
            usage.touched_tables(),
        )
    }

    /// Render each unit, or the innermost unit containing a root byte offset.
    /// Lines in the result refer to expanded text. `json` uses document version 1.
    pub fn explain(
        &self,
        file: &str,
        root_offset: Option<u32>,
        json: bool,
    ) -> Result<String, serde_json::Error> {
        self.explain_with_relations(file, root_offset, json, None)
    }

    /// [`explain`](Self::explain) with the relations of this file, which the
    /// JSON carries under `relations` (`scope` is `file`) and the text lists
    /// after the units.
    pub fn explain_with_relations(
        &self,
        file: &str,
        root_offset: Option<u32>,
        json: bool,
        relations: Option<&Relations>,
    ) -> Result<String, serde_json::Error> {
        let selected = root_offset.and_then(|at| {
            self.root_units
                .iter()
                .enumerate()
                .filter_map(|(i, span)| {
                    span.filter(|s| s.start <= at && at < s.end)
                        .map(|s| (i, s.end - s.start))
                })
                .min_by_key(|(_, len)| *len)
                .map(|(i, _)| i)
        });
        let line = |at| self.lines.partition_point(|&start| start <= at);
        let units = self
            .effects
            .units()
            .iter()
            .enumerate()
            .filter(|(i, _)| root_offset.is_none() || Some(*i) == selected)
            .map(|(i, u)| {
                let mut effects: Vec<Effect> = Vec::new();
                // The row of each statement that assigns into a buffer: an
                // `ASSIGN` of ten fields is one update.
                let mut assigned = FxHashMap::default();
                for e in self.effects.unit_effects(u.unit) {
                    let key = (e.op == Op::Update).then(|| e.stmt.zip(e.buffer)).flatten();
                    if let Some(key) = key {
                        let row = *assigned.entry(key).or_insert(effects.len());
                        if let Some(fields) = effects.get_mut(row).and_then(|r| r.fields.as_mut()) {
                            fields.add(&e.fields);
                            continue;
                        }
                    }
                    effects.push({
                        let (index, reason) = match &e.access {
                            Some(Access::Index(c)) => (
                                Some(c.name.clone()),
                                Some(format!(
                                    "{}; tie={}; whole={}; equality={}; range={}",
                                    c.reason.as_str(),
                                    c.tie.as_str(),
                                    c.whole,
                                    c.equality,
                                    c.range
                                )),
                            ),
                            Some(Access::Unknown(u)) => {
                                (None, Some(format!("unknown:{}", u.as_str())))
                            }
                            Some(Access::Rowid(_)) => (None, Some("rowid".into())),
                            Some(Access::TableScan) => (None, Some("table-scan".into())),
                            None => (None, None),
                        };
                        Effect {
                            table: table(&e.table),
                            operation: e.op.as_str().into(),
                            lock: lock(e.lock.as_ref()),
                            shape: e.shape.render(),
                            line: Some(line(e.at.start)),
                            index,
                            reason,
                            via: None,
                            fields: Some(Fields::of(&e.fields)),
                            joins: Some(e.joins.iter().map(|j| join_row(j, &line)).collect()),
                            loop_key: e.loop_key.as_ref().map(LoopKeyRow::of),
                        }
                    });
                }
                let summary = &self.summaries()[i];
                let inherited = summary
                    .effects
                    .iter()
                    .map(|e| Effect {
                        table: e.table.clone(),
                        operation: e.op.as_str().into(),
                        lock: match e.lock {
                            SummaryLock::None => "n/a".into(),
                            SummaryLock::Mode(m) => m.as_str().into(),
                            SummaryLock::Default => "share-lock(default)".into(),
                            SummaryLock::Unknown => "unknown".into(),
                        },
                        shape: Shape::from_depth(e.depth).render(),
                        line: None,
                        index: None,
                        reason: None,
                        via: e.via.and_then(|n| self.callee_name(n)).map(str::to_owned),
                        fields: None,
                        joins: None,
                        loop_key: None,
                    })
                    .collect();
                Unit {
                    kind: u.kind.as_str().into(),
                    name: u.name.clone(),
                    line: line(u.span.start),
                    effects,
                    summary: Transitive {
                        complete: summary.partial.is_empty(),
                        partial: summary.partial.iter().map(|p| p.as_str()).collect(),
                        recursive: summary.recursive,
                        effects: inherited,
                    },
                }
            })
            .collect();
        let doc = Document {
            version: 1,
            file,
            coordinates: "expanded-lines",
            units,
            relations: relations.map(RelationsDoc::of),
        };
        if json {
            return serde_json::to_string_pretty(&doc).map(|mut s| {
                s.push('\n');
                s
            });
        }
        let mut out = format!("{} (expanded lines)\n", doc.file);
        let relations = doc.relations;
        for u in doc.units {
            let _ = writeln!(
                out,
                "unit {} {} @{}",
                u.kind,
                u.name.as_deref().unwrap_or("<main>"),
                u.line
            );
            if u.effects.is_empty() {
                out.push_str("  direct: none\n");
            }
            for e in u.effects {
                render_effect(&mut out, "direct", &e);
            }
            let _ = writeln!(
                out,
                "  summary: {}{}",
                if u.summary.complete {
                    "complete"
                } else {
                    "partial"
                },
                if u.summary.recursive {
                    ", recursive"
                } else {
                    ""
                }
            );
            for p in u.summary.partial {
                let _ = writeln!(out, "    unknown: {p}");
            }
            for e in u.summary.effects {
                render_effect(&mut out, "transitive", &e);
            }
        }
        if let Some(relations) = relations.filter(|doc| !doc.relations.is_empty()) {
            render_relations(&mut out, &relations);
        }
        Ok(out)
    }
}

fn join_row(j: &Join, line: &impl Fn(u32) -> usize) -> JoinRow {
    JoinRow {
        field: j.field.clone(),
        other_buffer: j.other_buffer.clone(),
        other_table: table(&j.other_table),
        other_field: j.other_field.clone(),
        op: j.op.as_str(),
        kind: j.kind.as_str(),
        line: line(j.at.start),
        conjunct: j.conjunct,
    }
}

/// The `fields:` line under an effect: `read a, b; written c`.
fn fields_line(f: &Fields) -> String {
    let mut parts = Vec::new();
    if !f.read.is_empty() {
        parts.push(format!("read {}", f.read.join(", ")));
    }
    if f.all_read {
        parts.push("read all".to_string());
    }
    if !f.written.is_empty() {
        parts.push(format!("written {}", f.written.join(", ")));
    }
    if f.all_written && f.except.is_empty() {
        parts.push("written all".to_string());
    }
    if f.all_written && !f.except.is_empty() {
        parts.push(format!("written all except {}", f.except.join(", ")));
    }
    parts.join("; ")
}

fn render_effect(out: &mut String, scope: &str, e: &Effect) {
    let _ = write!(
        out,
        "  {scope}: {} {} {} {}",
        e.operation, e.table, e.lock, e.shape
    );
    if let Some(line) = e.line {
        let _ = write!(out, " @{line}");
    }
    if let Some(index) = &e.index {
        let _ = write!(out, " index={index}");
    }
    if let Some(reason) = &e.reason {
        let _ = write!(out, " ({reason})");
    }
    if let Some(via) = &e.via {
        let _ = write!(out, " via {via}");
    }
    out.push('\n');
    if let Some(f) = e.fields.as_ref().filter(|f| !f.is_empty()) {
        out.push_str(&format!("    fields: {}\n", fields_line(f)));
    }
    for j in e.joins.iter().flatten() {
        out.push_str(&format!(
            "    join: {} {} {}.{} ({}{})\n",
            j.field,
            j.op,
            j.other_buffer,
            j.other_field,
            j.kind,
            if j.conjunct { "" } else { ", or" }
        ));
    }
}

/// The `relations:` block of the text output: one line for each relation.
fn render_relations(out: &mut String, doc: &RelationsDoc) {
    out.push_str("relations:\n");
    for line in &doc.lines {
        out.push_str(line);
    }
    for warning in &doc.warnings {
        out.push_str(&format!("  warning: {warning}\n"));
    }
}
