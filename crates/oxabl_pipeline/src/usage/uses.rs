//! What a client shows beside a table, a field or an index of the schema: the
//! counts of a hover ([`usage_line`]) and the answers that the `.df` rules ask
//! for ([`UsageUses`], an adapter for [`SchemaUses`]).
//!
//! Both read the last workspace pass and never start one.

use std::path::Path;
use std::sync::Arc;

use oxabl_lint::SchemaUses;
use oxabl_schema::{Schema, fold_atom};

use super::{ConflictKind, NewName, PlaceLines, UsageCounts, UsageIndex};

/// The line a hover adds about the table `table`, or about its field `field`
/// when it is given, from the last workspace pass `index` made with `schema`:
/// `Used in 2 units: 1 read, 1 write (last workspace pass)`. A name that is
/// not in the schema, exactly as written, gives no line. A name that no unit
/// uses says so, and says why that is no proof: a file the pass could not
/// read, or code that it cannot analyse (a dynamic query).
#[must_use]
pub fn usage_line(
    index: &UsageIndex,
    schema: &Schema,
    table: &str,
    field: Option<&str>,
) -> Option<String> {
    // The names are exact: the title of a hover holds the full name, and a
    // `.df` document can add a name that is the start of one of the pass.
    let id = schema.table_id(&fold_atom(table))?;
    let def = schema.get_by_id(id)?;
    let counts = match field {
        None => index.table_counts(id),
        Some(name) => {
            let found = def.field(name)?;
            let at = def.fields.iter().position(|f| std::ptr::eq(f, found))?;
            index.field_counts(id, at)
        }
    };
    Some(describe(counts, gap_of(index)))
}

/// Add the line of [`usage_line`] to `markdown`, the hover text of a table or a
/// field of the schema ([`crate::schema_hover::subject`] says which). Any other
/// text is left as it is.
pub fn add_usage_line(markdown: &mut String, index: &UsageIndex, schema: &Schema) {
    let Some((table, field)) = crate::schema_hover::subject(markdown) else {
        return;
    };
    if let Some(line) = usage_line(index, schema, &table, field.as_deref()) {
        markdown.push_str("\n\n");
        markdown.push_str(&line);
    }
}

/// What keeps a pass from proving that a name is unused.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Doubt {
    None,
    /// Code that the rows cannot show: a dynamic query, a skipped statement,
    /// a name with no place.
    Code,
    /// A file that the pass could not analyse.
    Files,
}

fn gap_of(index: &UsageIndex) -> Doubt {
    if index.has_unanalysed() {
        Doubt::Files
    } else if index.has_gaps() {
        Doubt::Code
    } else {
        Doubt::None
    }
}

fn describe(counts: UsageCounts, doubt: Doubt) -> String {
    if counts.units == 0 {
        let more = match doubt {
            Doubt::None => "",
            Doubt::Code => ", and some code cannot be analysed",
            Doubt::Files => ", and some files could not be read",
        };
        return format!("No use found in the last workspace pass{more}");
    }
    let units = if counts.units == 1 { "unit" } else { "units" };
    format!(
        "Used in {} {units}: {} read, {} write (last workspace pass)",
        counts.units, counts.read, counts.write
    )
}

/// Reads the text of a file, for the line of a use.
pub type ReadFile<'a> = &'a dyn Fn(&Path) -> Option<Arc<str>>;

/// The answers of the usage index to a `.df` rule: [`SchemaUses`] over one
/// pass. `root` is the directory that a place is shown relative to.
pub struct UsageUses<'a> {
    index: &'a UsageIndex,
    schema: &'a Schema,
    root: &'a Path,
    /// The lines of the files a place was shown for.
    lines: PlaceLines<'a>,
}

impl<'a> UsageUses<'a> {
    pub fn new(
        index: &'a UsageIndex,
        schema: &'a Schema,
        root: &'a Path,
        read: ReadFile<'a>,
    ) -> Self {
        UsageUses {
            index,
            schema,
            root,
            lines: PlaceLines::new(read),
        }
    }

    /// `path:line`, the path relative to the root when it is under it, or
    /// the path alone when the file cannot be read.
    fn place(&self, path: &Path, start: u32) -> String {
        let shown = path.strip_prefix(self.root).unwrap_or(path);
        self.lines.text(shown, path, start)
    }
}

impl SchemaUses for UsageUses<'_> {
    fn breaking_uses(
        &self,
        table: &str,
        name: &str,
        field: bool,
        limit: usize,
    ) -> (Vec<String>, usize) {
        let new = if field {
            NewName {
                table: table.to_string(),
                field: Some(name.to_string()),
            }
        } else {
            NewName {
                table: name.to_string(),
                field: None,
            }
        };
        // `Unsure` is a use the compiler's answer is not known for: it is no
        // use that would break.
        let known: Vec<_> = self
            .index
            .abbreviation_conflicts(self.schema, &[new])
            .into_iter()
            .filter(|conflict| conflict.kind != ConflictKind::Unsure)
            .collect();
        let shown = known
            .iter()
            .take(limit)
            .map(|conflict| self.place(&conflict.place.path, conflict.place.start))
            .collect();
        (shown, known.len())
    }

    fn index_chosen(&self, table: &str, index: &str) -> Option<bool> {
        let id = self.schema.table_id(&fold_atom(table))?;
        let choice = self.index.index_choice(self.schema, id, index)?;
        if choice.searches > 0 {
            return Some(true);
        }
        // A search that oxabl cannot place can choose any index: only a pass
        // with nothing of the kind can say that no search does.
        (!choice.undecided).then_some(false)
    }
}
