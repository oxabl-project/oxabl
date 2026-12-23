//! What `oxabl db check` reports, and how it writes it as text and as JSON
//! (`docs/design/schema-check.md`).

use serde_json::{Value, json};

/// A finding of a `schema` rule on a changed object, in a `.df` file.
pub struct Finding {
    pub file: String,
    pub line: usize,
    pub column: usize,
    pub code: String,
    pub severity: String,
    pub message: String,
}

/// What the code does with one object that the change drops or renames.
pub struct UseRow {
    /// `field customer.Region`.
    pub object: String,
    /// `dropped`, or `renamed to NewName`.
    pub change: String,
    /// The first places, as `path:line`.
    pub places: Vec<String>,
    /// The places that name the field through a temp-table that copies it.
    pub copies: Vec<String>,
    /// How many places use the object (files, for a sequence). A gap of the pass
    /// can hide a use, so the count can be too low.
    pub count: usize,
    /// Whether a gap of the pass can hide a use that the rows do not show.
    pub doubt: bool,
}

impl UseRow {
    /// `used`, `not used` or `not known`: "not used" needs a pass with no gap.
    pub fn state(&self) -> &'static str {
        match (self.count, self.doubt) {
            (0, false) => "not used",
            (0, true) => "not known",
            _ => "used",
        }
    }
}

/// A use that a new name makes ambiguous or silently rebinds.
pub struct ConflictRow {
    /// `customer.CustNameAlt`, or the new table.
    pub name: String,
    /// `ambiguous`, `rebinds`, `breaks` or `unsure`.
    pub kind: &'static str,
    pub place: String,
    pub written: String,
    pub resolved: String,
}

impl ConflictRow {
    /// Whether the conflict fails the check: `unsure` is the compiler's answer
    /// that oxabl does not know, so it is shown and does not fail.
    pub fn fails(&self) -> bool {
        self.kind != "unsure"
    }
}

/// A program that is not known to compile: the check does not fail for it (as
/// for an `unsure` conflict).
pub struct NotKnownRow {
    /// The program, relative to the workspace root when below it.
    pub path: String,
    pub what: NotKnown,
    pub reason: &'static str,
}

/// What of a program is not known.
pub enum NotKnown {
    /// It reads this field, whose data type changes: `customer.CustNum`, as the
    /// base schema spells it.
    Field(String),
    /// This many of its names can mean another object under the new layout of
    /// the databases.
    Names(usize),
}

/// A diagnostic that the code gets under the new schema and did not have.
pub struct DiagnosticRow {
    pub place: String,
    pub code: String,
    pub severity: String,
    pub message: String,
}

/// What one affected root gives under the new schema.
pub struct FileRow {
    pub path: String,
    pub added: Vec<DiagnosticRow>,
    /// Why the root could not be compared. It is never counted as unchanged.
    pub failed: Option<String>,
}

/// The comparison of the affected roots under the two schemas.
#[derive(Default)]
pub struct Compared {
    /// How many roots the change can affect.
    pub affected: usize,
    pub files: Vec<FileRow>,
    /// Files that can hide a use and were not analysed: never safe.
    pub unanalysed: Vec<(String, String)>,
}

#[derive(Default)]
pub struct Report {
    /// What the base is, as the user named it.
    pub base: String,
    /// The objects that differ.
    pub changes: usize,
    pub findings: Vec<Finding>,
    pub uses: Vec<UseRow>,
    pub conflicts: Vec<ConflictRow>,
    /// Programs that are not known to compile.
    pub not_known: Vec<NotKnownRow>,
    /// How the base was read and what differs in the layout of the databases.
    pub notes: Vec<String>,
    pub compared: Compared,
    /// The gaps of the pass, in words: each can hide a use.
    pub gaps: Vec<String>,
    pub hint_problems: Vec<String>,
}

impl Report {
    /// Whether the check fails: a finding of a rule on a changed object, a use
    /// of a dropped or renamed object, an ambiguous or rebinding name, a new
    /// diagnostic, or a root that could not be compared.
    pub fn fails(&self) -> bool {
        !self.findings.is_empty()
            || self.uses.iter().any(|row| row.count > 0)
            || self.conflicts.iter().any(ConflictRow::fails)
            || self
                .compared
                .files
                .iter()
                .any(|file| !file.added.is_empty() || file.failed.is_some())
    }

    pub fn json(&self) -> Value {
        let mut json = json!({
            "base": self.base,
            "changes": self.changes,
            "failed": self.fails(),
            "findings": self.findings.iter().map(|f| json!({
                "file": f.file,
                "line": f.line,
                "column": f.column,
                "code": f.code,
                "severity": f.severity,
                "message": f.message,
            })).collect::<Vec<_>>(),
            "uses": self.uses.iter().map(|u| json!({
                "object": u.object,
                "change": u.change,
                "state": u.state(),
                "count": u.count,
                "places": u.places,
                "copies": u.copies,
            })).collect::<Vec<_>>(),
            "conflicts": self.conflicts.iter().map(|c| json!({
                "name": c.name,
                "kind": c.kind,
                "place": c.place,
                "written": c.written,
                "resolved": c.resolved,
            })).collect::<Vec<_>>(),
            "notKnown": self.not_known.iter().map(|row| match &row.what {
                NotKnown::Field(field) => json!({
                    "path": row.path,
                    "field": field,
                    "reason": row.reason,
                }),
                NotKnown::Names(names) => json!({
                    "path": row.path,
                    "names": names,
                    "reason": row.reason,
                }),
            }).collect::<Vec<_>>(),
            "diagnostics": {
                "affected": self.compared.affected,
                "files": self.compared.files.iter().map(|file| json!({
                    "path": file.path,
                    "failed": file.failed,
                    "added": file.added.iter().map(|d| json!({
                        "place": d.place,
                        "code": d.code,
                        "severity": d.severity,
                        "message": d.message,
                    })).collect::<Vec<_>>(),
                })).collect::<Vec<_>>(),
                "unanalysed": self.compared.unanalysed.iter().map(|(path, reason)| json!({
                    "path": path,
                    "reason": reason,
                })).collect::<Vec<_>>(),
            },
            "gaps": self.gaps,
            "hintProblems": self.hint_problems,
        });
        if !self.notes.is_empty() {
            json["notes"] = json!(self.notes);
        }
        json
    }

    pub fn text(&self) -> String {
        let mut out = format!(
            "oxabl db check: the schema against {} ({} changed object{})\n",
            self.base,
            self.changes,
            plural(self.changes)
        );
        for note in &self.notes {
            out.push_str(&format!("note: {note}\n"));
        }
        self.findings_text(&mut out);
        self.uses_text(&mut out);
        self.conflicts_text(&mut out);
        self.not_known_text(&mut out);
        self.compared_text(&mut out);
        if !self.gaps.is_empty() {
            out.push_str("\nWhat the pass cannot see (a use can hide in it):\n");
            for gap in &self.gaps {
                out.push_str(&format!("  {gap}\n"));
            }
        }
        out.push_str(&format!("\n{}\n", self.summary()));
        out
    }

    fn findings_text(&self, out: &mut String) {
        if self.findings.is_empty() {
            return;
        }
        out.push_str(&format!(
            "\nFindings on the changed objects ({}):\n",
            self.findings.len()
        ));
        for f in &self.findings {
            out.push_str(&format!(
                "  {}:{}:{}: {}[{}]: {}\n",
                f.file, f.line, f.column, f.severity, f.code, f.message
            ));
        }
    }

    fn uses_text(&self, out: &mut String) {
        if self.uses.is_empty() {
            return;
        }
        out.push_str("\nUses of dropped or renamed objects:\n");
        for row in &self.uses {
            let state = match row.state() {
                // A sequence is counted by file, the others by place.
                "used" if row.object.starts_with("sequence ") => {
                    format!("used in {} file{}", row.count, plural(row.count))
                }
                "used" => format!("used in {} place{}", row.count, plural(row.count)),
                "not used" => "no use found".to_string(),
                _ => {
                    "no use found, and some code cannot be analysed, so it is not known".to_string()
                }
            };
            out.push_str(&format!("  {} ({}): {state}\n", row.object, row.change));
            for place in &row.places {
                out.push_str(&format!("    {place}\n"));
            }
            for place in &row.copies {
                out.push_str(&format!(
                    "    {place} (a field that the temp-table copies)\n"
                ));
            }
            let shown = row.places.len() + row.copies.len();
            if row.count > shown {
                out.push_str(&format!("    and {} more\n", row.count - shown));
            }
        }
    }

    fn conflicts_text(&self, out: &mut String) {
        if self.conflicts.is_empty() {
            return;
        }
        out.push_str("\nUses that an added name makes ambiguous or changes:\n");
        for c in &self.conflicts {
            let what = match c.kind {
                "ambiguous" => format!(
                    "`{}` is a prefix of `{}` and of the new name: the compiler refuses it",
                    c.written, c.resolved
                ),
                "rebinds" => format!(
                    "`{}` meant `{}` and now means the new name",
                    c.written, c.resolved
                ),
                "breaks" => format!("`{}` names nothing after the change", c.written),
                _ => format!(
                    "`{}` can mean `{}` or the new name: not known which",
                    c.written, c.resolved
                ),
            };
            out.push_str(&format!(
                "  {} {}: {} ({})\n",
                c.place, c.name, what, c.kind
            ));
        }
    }

    fn not_known_text(&self, out: &mut String) {
        if self.not_known.is_empty() {
            return;
        }
        let subject = if self.only_fields_are_not_known() {
            "Programs that read a field whose data type changes, not known to compile"
        } else {
            "Programs not known to compile"
        };
        out.push_str(&format!("\n{subject} ({}):\n", self.not_known.len()));
        for row in &self.not_known {
            let what = match &row.what {
                NotKnown::Field(field) => field.clone(),
                NotKnown::Names(names) => format!("{names} name{}", plural(*names)),
            };
            out.push_str(&format!("  {}: {what}: {}\n", row.path, row.reason));
        }
    }

    fn only_fields_are_not_known(&self) -> bool {
        self.not_known
            .iter()
            .all(|row| matches!(row.what, NotKnown::Field(_)))
    }

    fn compared_text(&self, out: &mut String) {
        let compared = &self.compared;
        if compared.affected == 0 && compared.unanalysed.is_empty() {
            return;
        }
        let added: usize = compared.files.iter().map(|f| f.added.len()).sum();
        out.push_str(&format!(
            "\nNew diagnostics under the new schema ({added}), {} of {} affected files compared:\n",
            compared.files.len(),
            compared.affected
        ));
        for file in &compared.files {
            if file.added.is_empty() && file.failed.is_none() {
                continue;
            }
            out.push_str(&format!("  {}\n", file.path));
            if let Some(why) = &file.failed {
                out.push_str(&format!("    not compared: {why}\n"));
            }
            for d in &file.added {
                out.push_str(&format!(
                    "    {}: {}[{}]: {}\n",
                    d.place, d.severity, d.code, d.message
                ));
            }
        }
        if !compared.unanalysed.is_empty() {
            out.push_str(&format!(
                "  {} file(s) could not be analysed and can hide a use:\n",
                compared.unanalysed.len()
            ));
            for (path, reason) in &compared.unanalysed {
                out.push_str(&format!("    {path}: {reason}\n"));
            }
        }
    }

    fn summary(&self) -> String {
        let used = self.uses.iter().filter(|row| row.count > 0).count();
        let added: usize = self.compared.files.iter().map(|f| f.added.len()).sum();
        let failed = self
            .compared
            .files
            .iter()
            .filter(|f| f.failed.is_some())
            .count();
        let conflicts = self.conflicts.iter().filter(|c| c.fails()).count();
        if !self.fails() && !self.only_fields_are_not_known() {
            return format!(
                "no break found, but {} program{} not known to compile",
                self.not_known.len(),
                if self.not_known.len() == 1 {
                    " is"
                } else {
                    "s are"
                }
            );
        }
        if !self.fails() && !self.not_known.is_empty() {
            return format!(
                "no break found, but {} program{} read a field whose data type changes and are \
                 not known to compile",
                self.not_known.len(),
                plural(self.not_known.len())
            );
        }
        if !self.fails() {
            return "nothing in the code breaks under the change, as far as oxabl can see"
                .to_string();
        }
        format!(
            "{} finding{}, {used} used dropped or renamed object{}, {conflicts} conflicting name{}, \
             {added} new diagnostic{}, {failed} file{} not compared",
            self.findings.len(),
            plural(self.findings.len()),
            plural(used),
            plural(conflicts),
            plural(added),
            plural(failed),
        )
    }
}

fn plural(count: usize) -> &'static str {
    if count == 1 { "" } else { "s" }
}
