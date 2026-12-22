//! `oxabl/whatIf`: the findings of the code under a proposed schema
//! (`docs/design/what-if.md`).
//!
//! The request proposes new texts for configured `.df` files and a delta. The
//! answer lists the differences of the two schemas, and for each root that the
//! change can affect, the findings that the proposed schema adds and removes.
//! The roots come from the dependency graph of the stored workspace pass and
//! the abbreviation conflicts of its usage index; each is analysed twice by
//! `oxabl_pipeline::what_if::compare`, outside the session's database.

use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_daemon_protocol::{
    ByteSpan, DiagnosticRow, ProposedSchema, SchemaChangeRow, Sourced, UsageUnknown, WhatIfFile,
    WhatIfRequest, WhatIfResponse, method,
};
use oxabl_pipeline::schema_impact::{
    Affected, ChangedNames, RETYPED_REASON, affected, changed_names, changed_names_of_databases,
    removed_names_of_databases,
};
use oxabl_pipeline::usage::resolve_table_name;
use oxabl_pipeline::usage::{MAX_GAPS, Window};
use oxabl_pipeline::what_if::{
    Found, MAX_PROPOSED_BYTES, ProposedError, ProposedSchema as Proposed, WhatIfInput, compare,
    proposed_schema,
};
use oxabl_pipeline::{PipelineConfig, Subject};
use oxabl_schema::{
    AttrChange, ObjectChange, RenameHints, Schema, SchemaDiff, diff, diff_databases,
};

use crate::dispatch::{Dispatch, MethodError};
use crate::pass::pass_file_system;
use crate::session::SessionHost;
use crate::usage::{Prepared, Ready, clamp_u32, prepare, unknown};

/// Roots analysed when the request names no limit.
const DEFAULT_LIMIT: u32 = 500;
/// The most roots a request may ask to analyse.
const MAX_LIMIT: u32 = 5000;
/// Programs that read a retyped field that an answer lists at most.
const MAX_RETYPED: usize = 5000;
/// Differences of the schemas an answer lists at most.
const MAX_CHANGES: usize = 1000;

/// Register `oxabl/whatIf` on `dispatch`.
pub fn register_what_if(dispatch: &mut Dispatch) {
    dispatch.register(method::WHAT_IF, |host, context, params| {
        let request: WhatIfRequest =
            serde_json::from_value(params).map_err(MethodError::invalid_params)?;
        let root = context.workspace_root()?.to_path_buf();
        match answer_what_if(host, &root, &request, &AtomicBool::new(false))? {
            Some(answer) => serde_json::to_value(answer).map_err(MethodError::internal),
            // A socket client cannot cancel, so this does not happen.
            None => Ok(serde_json::Value::Null),
        }
    });
}

/// Test builds only: a request whose text, or whose workspace path, carries
/// `OXABL-TEST-HOLD:daemon.what-if@<ms>` waits here, before it asks for the
/// pass.
fn hold_for_tests(root: &Path, request: &WhatIfRequest) {
    if !oxabl_common::INJECTION_ENABLED {
        return;
    }
    let site = oxabl_common::panic_sites::DAEMON_WHAT_IF;
    let text = serde_json::to_string(request).unwrap_or_default();
    oxabl_common::hold_if_injected(site, &text);
    oxabl_common::hold_if_injected(site, &root.to_string_lossy());
}

/// The answer to `oxabl/whatIf`. `None` when `cancel` stopped it.
pub fn answer_what_if(
    host: &SessionHost,
    root: &Path,
    request: &WhatIfRequest,
    cancel: &AtomicBool,
) -> Result<Option<Sourced<WhatIfResponse>>, MethodError> {
    hold_for_tests(root, request);
    check_size(request)?;
    let ready = match prepare(host, root, cancel)? {
        Prepared::Stopped => return Ok(None),
        Prepared::Unavailable(reason) => return Ok(Some(Sourced::unavailable(reason))),
        Prepared::Ready(ready) => *ready,
    };
    answer_what_if_ready(host, root, request, &ready, cancel)
}

/// The texts of a request together are at most [`MAX_PROPOSED_BYTES`].
fn check_size(request: &WhatIfRequest) -> Result<(), MethodError> {
    let bytes: usize = request
        .files
        .iter()
        .map(|file| file.text.len())
        .sum::<usize>()
        + request.delta.as_ref().map_or(0, String::len);
    if bytes > MAX_PROPOSED_BYTES {
        return Err(MethodError::invalid_params(ProposedError::TooLarge));
    }
    Ok(())
}

/// [`answer_what_if`] for a caller that has waited for the pass already, within
/// a budget of its own: it does not wait again, so an edit after the first wait
/// cannot start a second one with no budget.
pub(crate) fn answer_what_if_ready(
    host: &SessionHost,
    root: &Path,
    request: &WhatIfRequest,
    ready: &Ready,
    cancel: &AtomicBool,
) -> Result<Option<Sourced<WhatIfResponse>>, MethodError> {
    check_size(request)?;
    let config = &ready.workspace.config;
    let overlay = host.with(|sessions| sessions.for_root(root).buffer_overlay());
    // A what-if reads every file fresh: no stamp of an earlier pass applies to a
    // proposed schema.
    let fs = pass_file_system(overlay, config.file_system(), None);
    let files: Vec<_> = request
        .files
        .iter()
        .map(|file| (file.path.clone(), file.text.clone()))
        .collect();
    let proposed = proposed_schema(
        config,
        &fs,
        &files,
        request.delta.as_deref(),
        &request.delta_databases,
    )
    .map_err(MethodError::invalid_params)?;
    if !proposed.problems.is_empty() {
        return Ok(Some(Sourced::unavailable(format!(
            "the proposed schema does not load: {}",
            proposed.problems.join("; ")
        ))));
    }
    let limit = request.limit.unwrap_or(DEFAULT_LIMIT).clamp(1, MAX_LIMIT) as usize;
    let plan = Plan::of(ready, &proposed, limit);
    let Some(outcomes) = compare(&WhatIfInput {
        config,
        proposed: Arc::clone(&proposed.schema),
        roots: plan.compared(),
        fs: &fs,
        cancel,
        jobs: jobs(),
    }) else {
        return Ok(None);
    };
    let value = plan.response(ready, &proposed.schema, outcomes);
    Ok(Some(Sourced::Available { value }))
}

/// The difference of the schemas, or with two or more databases of one
/// database, which the first field names.
type Part = (Option<String>, SchemaDiff);

/// The difference from the current schema to the proposed one, database by
/// database: a diff of two joined schemas pairs the tables by name alone.
fn parts(config: &PipelineConfig, proposed: &Proposed) -> (Vec<Part>, ChangedNames) {
    if proposed.databases.is_empty() {
        let result = diff(&config.schema, &proposed.schema, &RenameHints::default());
        let changed = changed_names(&result);
        return (vec![(None, result)], changed);
    }
    let current = config.schema_layout.database_schemas(&config.file_system());
    let diffs = diff_databases(&current, &proposed.databases);
    let changed = changed_names_of_databases(&diffs);
    let parts = diffs
        .into_iter()
        .map(|database| (Some(database.name), database.diff))
        .collect();
    (parts, changed)
}

/// What the change affects, before any root is analysed.
struct Plan {
    parts: Vec<Part>,
    changed: ChangedNames,
    affected: Affected,
    /// How many of `affected.roots`, from the first, are analysed.
    analysed: usize,
}

impl Plan {
    fn of(ready: &Ready, proposed: &Proposed, limit: usize) -> Plan {
        let config = &ready.workspace.config;
        let (parts, changed) = parts(config, proposed);
        let removed = removed_names_of_databases(
            parts
                .iter()
                .filter_map(|(database, diff)| Some((database.as_deref()?, diff))),
        );
        let conflicts = ready.index.change_conflicts(
            &config.schema,
            &proposed.schema,
            &changed.new_names(),
            &removed,
        );
        let affected = affected(&ready.workspace.graph, &changed, Some(&conflicts));
        let analysed = affected.roots.len().min(limit);
        Plan {
            parts,
            changed,
            affected,
            analysed,
        }
    }

    fn compared(&self) -> &[PathBuf] {
        &self.affected.roots[..self.analysed]
    }

    fn response(
        self,
        ready: &Ready,
        proposed: &Schema,
        outcomes: Vec<oxabl_pipeline::what_if::FileOutcome>,
    ) -> WhatIfResponse {
        let (changes, changes_truncated) = change_rows(&self.parts);
        let dynamic = dynamic_gaps(ready, &self.changed);
        let total = self.affected.roots.len();
        let not_analysed = self.affected.roots[self.analysed..].to_vec();
        WhatIfResponse {
            schema: ready.schema.clone(),
            proposed: ProposedSchema {
                tables: clamp_u32(proposed.len()),
                sequences: clamp_u32(proposed.sequences().count()),
            },
            freshness: ready.freshness.clone(),
            provenance: ready.provenance.clone(),
            changes,
            changes_truncated,
            files: outcomes
                .into_iter()
                .map(|outcome| WhatIfFile {
                    path: outcome.path,
                    added: outcome.added.iter().map(diagnostic_row).collect(),
                    removed: outcome.removed.iter().map(diagnostic_row).collect(),
                    failed: outcome.failed,
                })
                .collect(),
            unanalysed: self
                .affected
                .unanalysed
                .into_iter()
                .map(|(root, reason)| UsageUnknown {
                    root,
                    unit: None,
                    reason,
                    place: None,
                })
                .collect(),
            dynamic,
            not_analysed,
            affected: clamp_u32(total),
            analysed: clamp_u32(self.analysed),
        }
    }
}

/// Threads for the comparison: half of the cores, at least one. The other half
/// stays with the editor.
fn jobs() -> usize {
    std::thread::available_parallelism()
        .map_or(1, |cores| cores.get() / 2)
        .max(1)
}

/// What can use a changed name and that no finding shows: the gaps of the usage
/// rows for the changed tables, and the callers of `DYNAMIC-NEXT-VALUE` and
/// `DYNAMIC-CURRENT-VALUE` for the changed sequences.
fn dynamic_gaps(ready: &Ready, changed: &ChangedNames) -> Vec<UsageUnknown> {
    let mut gaps = table_gaps(ready, changed);
    if !changed.sequences.is_empty() {
        gaps.extend(dynamic_sequence_callers(ready));
    }
    gaps.extend(retyped_readers(ready, changed));
    gaps
}

/// The programs that read a field whose data type changes. The type check does
/// not judge every expression, so none of them is known to compile.
fn retyped_readers(ready: &Ready, changed: &ChangedNames) -> Vec<UsageUnknown> {
    let schema = &ready.workspace.config.schema;
    let mut out = Vec::new();
    for (table, field) in &changed.retyped_fields {
        let roots = ready.index.field_roots(schema, table, field);
        for root in roots.into_iter().flatten() {
            out.push(UsageUnknown {
                root,
                unit: None,
                reason: format!("{table}.{field}: {RETYPED_REASON}"),
                place: None,
            });
        }
    }
    out.truncate(MAX_RETYPED);
    out
}

/// The files whose computed sequence name can read any sequence. A runtime read
/// is no compile-time finding, so these files are a gap for each changed
/// sequence, never a "safe".
fn dynamic_sequence_callers(ready: &Ready) -> impl Iterator<Item = UsageUnknown> {
    let callers = ready.workspace.graph.dependents(&Subject::any_sequence());
    let files: Vec<PathBuf> = callers
        .files()
        .into_iter()
        .take(MAX_GAPS)
        .map(Path::to_path_buf)
        .collect();
    files.into_iter().map(|file| UsageUnknown {
        root: file,
        unit: None,
        reason: "DYNAMIC-NEXT-VALUE or DYNAMIC-CURRENT-VALUE can read any sequence".to_string(),
        place: None,
    })
}

/// The gaps of the usage rows, for the changed tables: each can hide a use of
/// any table. They are the same for every table, so one table gives them all.
fn table_gaps(ready: &Ready, changed: &ChangedNames) -> Vec<UsageUnknown> {
    let schema = &ready.workspace.config.schema;
    let Some(table) = changed
        .tables
        .iter()
        .find_map(|name| resolve_table_name(schema, None, name))
    else {
        return Vec::new();
    };
    let window = Window {
        offset: 0,
        limit: 1,
    };
    ready
        .index
        .table_usage(schema, table, window)
        .map(|usage| {
            usage
                .gaps
                .rows
                .into_iter()
                .take(MAX_GAPS)
                .map(unknown)
                .collect()
        })
        .unwrap_or_default()
}

fn diagnostic_row(found: &Found) -> DiagnosticRow {
    let diagnostic = &found.diagnostic;
    DiagnosticRow {
        code: diagnostic.code.0.to_string(),
        severity: diagnostic.severity.as_str().to_string(),
        message: diagnostic.message.clone(),
        span: ByteSpan {
            start: diagnostic.span.span.start,
            end: diagnostic.span.span.end,
        },
        path: found.include.clone(),
    }
}

fn change_text(change: &ObjectChange) -> Option<String> {
    match change {
        ObjectChange::Added => Some("added".to_string()),
        ObjectChange::Removed => Some("removed".to_string()),
        ObjectChange::Renamed { from } => Some(format!("renamed from {from}")),
        ObjectChange::Changed => Some("changed".to_string()),
        ObjectChange::Same => None,
    }
}

fn attribute_texts(attributes: &[AttrChange]) -> Vec<String> {
    let shown = |value: &Option<String>| value.clone().unwrap_or_else(|| "(none)".to_string());
    attributes
        .iter()
        .map(|attribute| {
            format!(
                "{} {} -> {}",
                attribute.keyword,
                shown(&attribute.old),
                shown(&attribute.new)
            )
        })
        .collect()
}

/// The differences of the diffs as rows, at most [`MAX_CHANGES`], and whether
/// there were more. Removed objects come first, then renamed, changed and added
/// ones, so that the cut of a long list drops the least important rows: an
/// object that the change adds breaks no code. With two or more databases a
/// name starts with its database.
fn change_rows(parts: &[Part]) -> (Vec<SchemaChangeRow>, bool) {
    let mut rows: Vec<(u8, SchemaChangeRow)> = Vec::new();
    for (database, schema_diff) in parts {
        let mut push =
            |object: &str, name: String, change: &ObjectChange, attributes: &[AttrChange]| {
                let Some(text) = change_text(change) else {
                    return;
                };
                let name = match database {
                    Some(database) => format!("{database}.{name}"),
                    None => name,
                };
                rows.push((
                    change_rank(change),
                    SchemaChangeRow {
                        object: object.to_string(),
                        name,
                        change: text,
                        attributes: attribute_texts(attributes),
                    },
                ));
            };
        for table in &schema_diff.tables {
            push(
                "table",
                table.name.clone(),
                &table.change,
                &table.attributes,
            );
            for field in &table.fields {
                let name = format!("{}.{}", table.name, field.name);
                push("field", name, &field.change, &field.attributes);
            }
            for index in &table.indexes {
                let name = format!("{}.{}", table.name, index.name);
                push("index", name, &index.change, &index.attributes);
            }
        }
        for sequence in &schema_diff.sequences {
            push(
                "sequence",
                sequence.name.clone(),
                &sequence.change,
                &sequence.attributes,
            );
        }
    }
    // The sort is stable: the order of the diffs holds inside a rank.
    rows.sort_by_key(|(rank, _)| *rank);
    let truncated = rows.len() > MAX_CHANGES;
    rows.truncate(MAX_CHANGES);
    (rows.into_iter().map(|(_, row)| row).collect(), truncated)
}

/// How early a change is listed: what removes a name breaks code, what adds one
/// rarely does.
fn change_rank(change: &ObjectChange) -> u8 {
    match change {
        ObjectChange::Removed => 0,
        ObjectChange::Renamed { .. } => 1,
        ObjectChange::Changed => 2,
        ObjectChange::Added | ObjectChange::Same => 3,
    }
}
