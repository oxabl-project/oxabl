//! [`index_report`]: the unused, redundant and whole-index searched indexes of
//! a schema, from the searches of a workspace.

use oxabl_schema::Schema;
use serde_json::{Value, json};

use super::index::{IndexUsage, PlaceUsage, SearchUsage, UsageGap, UsageIndex};
use super::{PlaceLines, resolve_table_name};

/// A search that reads a whole index.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WholeSearch {
    pub index: String,
    pub search: SearchUsage,
}

/// The index findings of one table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TableIndexReport {
    pub table: String,
    pub indexes: usize,
    /// Searches whose index the model names.
    pub searches: usize,
    /// Indexes no search chose, with every search of the pass known.
    pub unused: Vec<String>,
    /// Of those, the unique and primary ones, with why they are no
    /// candidate to drop: the database uses them whatever the searches choose.
    pub unused_keys: Vec<(String, &'static str)>,
    /// Indexes no known search chose, while an unknown search or a gap can
    /// have: they are not known to be unused.
    pub use_unknown: Vec<String>,
    /// `(index, the index that makes it redundant)`, as DF008 decides.
    pub redundant: Vec<(String, String)>,
    pub whole_index: Vec<WholeSearch>,
    /// Searches of this table whose index the model cannot name.
    pub unknown: Vec<SearchUsage>,
    /// A list of the table was cut.
    pub truncated: bool,
}

/// The index findings of a workspace.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexReport {
    /// The tables that have a finding, in the order of their names.
    pub tables: Vec<TableIndexReport>,
    /// Tables with a search or other use, whose indexes are all in use and
    /// none redundant: nothing to report.
    pub clean_tables: usize,
    /// Tables of the report's scope that no statement touches.
    pub untouched_tables: usize,
    /// What the rows cannot show: a dynamic query can use any index, so an
    /// index that no known search chose is not known to be unused. A gap that
    /// is no search (a field named at run time) is not listed.
    pub gaps: Vec<UsageGap>,
    pub total_gaps: usize,
    /// Files the report read: the files of the pass, and the files that gave
    /// no rows.
    pub files_read: usize,
    /// The files read are a part of the workspace (a folder or a file was
    /// asked for): an index no search of them chose may be chosen elsewhere.
    /// The caller sets it; [`index_report`] leaves it false.
    pub partial: bool,
}

/// The index report for the tables of `schema` that statements touch, or for
/// `table` (its name as [`resolve_table_name`] reads it). `None` when `table`
/// is not in the schema.
pub fn index_report(
    index: &UsageIndex,
    schema: &Schema,
    table: Option<&str>,
) -> Option<IndexReport> {
    let wanted = match table {
        Some(name) => Some(resolve_table_name(schema, None, name)?),
        None => None,
    };
    let mut tables = Vec::new();
    let mut clean = 0usize;
    let touched = index.tables_with_effects();
    for id in touched.iter().filter(|id| wanted.is_none_or(|w| w == **id)) {
        let Some(usage) = index.index_usage_whole(schema, *id) else {
            continue;
        };
        let report = table_report(usage);
        if report.unused.is_empty()
            && report.use_unknown.is_empty()
            && report.redundant.is_empty()
            && report.whole_index.is_empty()
            && report.unknown.is_empty()
        {
            clean += 1;
        } else {
            tables.push(report);
        }
    }
    tables.sort_by(|a, b| {
        a.table
            .to_ascii_lowercase()
            .cmp(&b.table.to_ascii_lowercase())
    });
    let scope = match wanted {
        Some(_) => 1,
        None => schema.tables().count(),
    };
    let reported = tables.len() + clean;
    let gaps = index.search_gaps(super::index::MAX_GAPS);
    Some(IndexReport {
        tables,
        clean_tables: clean,
        untouched_tables: scope.saturating_sub(reported),
        gaps: gaps.rows,
        total_gaps: gaps.total,
        files_read: index.parts().len() + index.unanalysed_count(),
        partial: false,
    })
}

/// The index findings of one table, from what its indexes and searches say.
fn table_report(usage: IndexUsage) -> TableIndexReport {
    TableIndexReport {
        table: usage.table.clone(),
        indexes: usage.indexes.len(),
        searches: usage.known_searches,
        unused: usage
            .indexes
            .iter()
            .filter(|row| row.unused)
            .map(|row| row.name.clone())
            .collect(),
        unused_keys: usage
            .indexes
            .iter()
            .filter(|row| row.unused)
            .filter_map(|row| Some((row.name.clone(), key_note(row.unique, row.primary)?)))
            .collect(),
        use_unknown: usage
            .indexes
            .iter()
            .filter(|row| row.use_unknown)
            .map(|row| row.name.clone())
            .collect(),
        redundant: usage
            .indexes
            .iter()
            .filter_map(|row| Some((row.name.clone(), row.redundant_to.clone()?)))
            .collect(),
        whole_index: usage
            .searches
            .iter()
            .filter(|search| search.access.whole)
            .map(|search| WholeSearch {
                index: search.access.index.clone().unwrap_or_default(),
                search: search.clone(),
            })
            .collect(),
        unknown: usage.unknown,
        truncated: usage.truncated,
    }
}

/// Why an index that no search chose is still needed: a unique index enforces
/// the key, and the primary index is the default order of the table.
fn key_note(unique: bool, primary: bool) -> Option<&'static str> {
    match (unique, primary) {
        (true, true) => Some("unique primary index: it enforces the key and is the default order"),
        (true, false) => Some("unique index: it enforces the key"),
        (false, true) => Some("primary index: it is the default order"),
        (false, false) => None,
    }
}

fn push_line(out: &mut String, line: String) {
    out.push_str(&line);
    out.push('\n');
}

fn place_text(place: &PlaceUsage, lines: &PlaceLines<'_>) -> String {
    lines.text(&place.path, &place.path, place.start)
}

fn render_table(out: &mut String, table: &TableIndexReport, lines: &PlaceLines<'_>, partial: bool) {
    push_line(
        out,
        format!(
            "{}: {} index(es), {} known search(es)",
            table.table, table.indexes, table.searches
        ),
    );
    let searched = if partial {
        "no search in the files read"
    } else {
        "no search"
    };
    for name in &table.unused {
        let key = table
            .unused_keys
            .iter()
            .find(|(key, _)| key == name)
            .map_or_else(String::new, |(_, note)| format!("; it is a {note}"));
        push_line(
            out,
            format!("  unused: {name} ({searched} chose it, and every search is known{key})"),
        );
    }
    for name in &table.use_unknown {
        push_line(
            out,
            format!(
                "  use not known: {name} (no known search chose it, and an unknown search or a gap can have)"
            ),
        );
    }
    for (name, other) in &table.redundant {
        push_line(out, format!("  redundant: {name} (as {other})"));
    }
    for whole in &table.whole_index {
        push_line(
            out,
            format!(
                "  whole index: {} at {} ({})",
                whole.index,
                place_text(&whole.search.place, lines),
                whole.search.unit
            ),
        );
    }
    for search in &table.unknown {
        push_line(
            out,
            format!(
                "  unknown search: {} at {} ({})",
                search.access.unknown.unwrap_or("unknown"),
                place_text(&search.place, lines),
                search.unit
            ),
        );
    }
    if table.truncated {
        push_line(out, "  (the lists of this table are cut)".to_string());
    }
}

impl IndexReport {
    /// The report as text for a person, each place as `path:line`.
    pub fn render_text(&self, lines: &PlaceLines<'_>) -> String {
        let mut out = String::new();
        if self.partial {
            push_line(
                &mut out,
                format!(
                    "partial report: {} file(s) read under the path asked for, not the whole workspace",
                    self.files_read
                ),
            );
        }
        for table in &self.tables {
            render_table(&mut out, table, lines, self.partial);
        }
        if self.tables.is_empty() {
            out.push_str("no index finding\n");
        }
        push_line(
            &mut out,
            format!(
                "{} table(s) with nothing to report, {} table(s) no statement touches",
                self.clean_tables, self.untouched_tables
            ),
        );
        if self.total_gaps > 0 {
            push_line(
                &mut out,
                format!(
                    "{} place(s) can search any index, so an index that no known search chose is not known to be unused:",
                    self.total_gaps
                ),
            );
            for gap in &self.gaps {
                push_line(
                    &mut out,
                    format!("  {}: {}", gap.root.display(), gap.reason),
                );
            }
        }
        out
    }

    /// The report as JSON.
    pub fn to_json(&self) -> Value {
        let search = |search: &SearchUsage| {
            json!({
                "root": search.root,
                "unit": search.unit,
                "path": search.place.path,
                "start": search.place.start,
                "end": search.place.end,
                "include": search.place.include,
                "index": search.access.index,
                "reason": search.access.unknown,
            })
        };
        json!({
            "version": 1,
            "tables": self.tables.iter().map(|table| json!({
                "table": table.table,
                "indexes": table.indexes,
                "searches": table.searches,
                "unused": table.unused,
                "unusedKeys": table.unused_keys.iter()
                    .map(|(name, note)| json!({"index": name, "note": note}))
                    .collect::<Vec<_>>(),
                "useUnknown": table.use_unknown,
                "redundant": table.redundant.iter()
                    .map(|(name, other)| json!({"index": name, "redundantTo": other}))
                    .collect::<Vec<_>>(),
                "wholeIndex": table.whole_index.iter()
                    .map(|whole| {
                        let mut row = search(&whole.search);
                        row["index"] = json!(whole.index);
                        row
                    })
                    .collect::<Vec<_>>(),
                "unknown": table.unknown.iter().map(search).collect::<Vec<_>>(),
                "truncated": table.truncated,
            })).collect::<Vec<_>>(),
            "cleanTables": self.clean_tables,
            "untouchedTables": self.untouched_tables,
            "gaps": self.gaps.iter().map(|gap| json!({
                "root": gap.root,
                "unit": gap.unit,
                "reason": gap.reason,
            })).collect::<Vec<_>>(),
            "totalGaps": self.total_gaps,
            "filesRead": self.files_read,
            "partial": self.partial,
        })
    }
}
