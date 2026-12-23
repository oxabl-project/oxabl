//! The usage tools: `table_usage`, `field_usage` and `index_usage`. They answer
//! from the usage index of the workspace pass, the one that `oxabl/tableUsage`,
//! `oxabl/fieldUsage` and `oxabl/indexUsage` read, so an agent and an editor never
//! disagree (`docs/design/schema-usage.md`).
//!
//! An answer has three states and keeps them apart: *used* (the rows), *not used*
//! (no row, and no gap that can hide one), and *not known* (the gaps: a dynamic
//! query, a statement the model skips, a file that was not analysed). A gap is
//! never shown as "no use". The first call of a session asks for the rows and
//! waits for a full pass with usage, within the workspace budget of the tools;
//! past the budget the answer says that the pass has not ended, and is cut.

use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

use oxabl_daemon_protocol::ToolResult;
use oxabl_pipeline::usage::{
    AccessUsage, EffectUsage, FieldSetUsage, FieldUseRow, IndexRow, IndexUsage, PlaceUsage,
    SearchUsage, TableUsage, UnitUsage, UsageGap, Window, resolve_table_name,
};
use oxabl_schema::{DatabaseScope, FieldResolution, Lookup, Schema, TableId, fold_atom};

use super::text::{Lines, Report};
use super::unit::Unit;
use super::{CANCELLED, workspace_budget};
use crate::usage::{Prepared, Ready, field_position};

/// The most units or rows a usage call lists, and its default.
pub(super) const MAX_LISTED: u32 = 200;
pub(super) const DEFAULT_LISTED: u32 = 50;

/// The most statements of one unit a `table_usage` answer lists.
const MAX_STATEMENTS_PER_UNIT: usize = 20;

/// The most lines of gaps, or of searches that name no index, an answer lists.
const MAX_GAP_LINES: usize = 20;

/// How often the thread that watches the budget looks at its clock.
const WATCH_POLL: Duration = Duration::from_millis(10);

/// What waiting for the usage index came to.
pub(super) enum Wait {
    /// The index of a full pass with usage.
    Ready(Box<Ready>),
    /// The answer of the call: the pass cannot give usage, or has not ended.
    Done(ToolResult),
}

/// Ask for the usage rows and wait for the pass that has them, for at most the
/// budget of the workspace tools. `subject` names what the caller asks about,
/// for the text of a late answer. A cancelled call is `Err`.
pub(super) fn ready(unit: &Unit<'_>, subject: &str) -> Result<Wait, String> {
    let budget = workspace_budget(&unit.root);
    match prepare_within(unit, budget)? {
        Prepared::Ready(ready) => Ok(Wait::Ready(ready)),
        Prepared::Unavailable(reason) => Ok(Wait::Done(ToolResult {
            text: format!("The usage of the workspace is not available: {reason}.\n"),
            truncated: false,
            is_error: true,
        })),
        Prepared::Stopped if unit.cancelled() => Err(CANCELLED.to_string()),
        Prepared::Stopped => Ok(Wait::Done(ToolResult {
            text: format!(
                "The usage pass has not ended after {} s, so nothing is known yet about \
                 {subject}: this is not an answer of \"no use\". The pass goes on; ask again.\n",
                budget.as_secs()
            ),
            truncated: true,
            is_error: false,
        })),
    }
}

/// [`crate::usage::prepare`] with a deadline. A thread watches the clock and the
/// cancel flag of the call and sets the flag that `prepare` reads, so the wait
/// ends at the budget; the pass itself goes on in the background and a later call
/// finds it. A zero budget, or a call that is cancelled already, stops before
/// the first look.
fn prepare_within(unit: &Unit<'_>, budget: Duration) -> Result<Prepared, String> {
    let stop = AtomicBool::new(budget.is_zero() || unit.cancelled());
    let done = AtomicBool::new(false);
    let deadline = Instant::now() + budget;
    std::thread::scope(|scope| {
        let watcher = oxabl_common::stack::builder()
            .name("oxabl-usage-wait".to_string())
            .spawn_scoped(scope, || watch(&stop, &done, unit.cancel, deadline));
        if let Err(error) = watcher {
            return Err(format!("cannot start the wait for the usage pass: {error}"));
        }
        let prepared = crate::usage::prepare(unit.host, &unit.root, &stop);
        done.store(true, Ordering::Relaxed);
        prepared.map_err(|error| error.message)
    })
}

/// Set `stop` when `cancel` is set or `deadline` has come, until `done`.
fn watch(stop: &AtomicBool, done: &AtomicBool, cancel: &AtomicBool, deadline: Instant) {
    while !done.load(Ordering::Relaxed) {
        if cancel.load(Ordering::Relaxed) || Instant::now() >= deadline {
            stop.store(true, Ordering::Relaxed);
            return;
        }
        std::thread::sleep(WATCH_POLL);
    }
}

/// A table name as an agent writes it, for [`find_table`] and the texts of an
/// answer. With one database a `db.` qualifier is not part of it.
pub(super) fn table_name<'t>(schema: &Schema, table: &'t str) -> Result<&'t str, String> {
    let name = if schema.is_multi() {
        table.trim()
    } else {
        table.rsplit('.').next().unwrap_or(table).trim()
    };
    if name.is_empty() {
        return Err("the table name is empty".to_string());
    }
    Ok(name)
}

/// The table that `name` means, or the answer that says why it names none. With
/// two or more databases, `db.table` is split at the first dot when `db` names a
/// database.
pub(super) fn find_table(schema: &Schema, name: &str) -> Result<TableId, ToolResult> {
    let unknown = || no_such(&format!("table `{name}`"), schema);
    if !schema.is_multi() {
        return resolve_table_name(schema, None, name).ok_or_else(unknown);
    }
    let qualified = name.split_once('.').and_then(|(database, table)| {
        let id = schema.database_named(&fold_atom(database))?;
        Some((id, database, table))
    });
    let (scope, table) = match qualified {
        Some((id, _, table)) => (DatabaseScope::In(id), table),
        None => (DatabaseScope::Any, name),
    };
    let answer = schema.lookup_table(&fold_atom(table), scope);
    match answer.lookup {
        Lookup::One(id) => Ok(id),
        Lookup::Ambiguous {
            candidates,
            truncated,
        }
        | Lookup::NotKnown {
            candidates,
            truncated,
            ..
        } if !candidates.is_empty() => Err(which_of(schema, name, &candidates, truncated)),
        Lookup::None if !answer.no_file => Err(match qualified {
            Some((_, database, table)) => {
                no_such(&format!("table `{table}` in `{database}`"), schema)
            }
            None => unknown(),
        }),
        Lookup::None | Lookup::Ambiguous { .. } | Lookup::NotKnown { .. } => Err(ToolResult {
            text: format!(
                "oxabl cannot say which table `{name}` means: a database with no schema file \
                 could hold it, so the usage index knows nothing about it.\n"
            ),
            truncated: false,
            is_error: false,
        }),
    }
}

/// The answer for a name that can mean more than one table.
fn which_of(schema: &Schema, name: &str, candidates: &[TableId], truncated: bool) -> ToolResult {
    let names: Vec<String> = candidates
        .iter()
        .map(|&id| format!("`{}`", schema.qualified_name(id)))
        .collect();
    let more = if truncated { " and more" } else { "" };
    ToolResult {
        text: format!(
            "`{name}` does not name one table. Ask with one of: {}{more}.\n",
            names.join(", ")
        ),
        truncated,
        is_error: false,
    }
}

/// The most items a `limit` asks for.
pub(super) fn listed(limit: Option<u32>) -> usize {
    limit.unwrap_or(DEFAULT_LISTED).clamp(1, MAX_LISTED) as usize
}

/// The answer for a name the schema does not have. It is no use and no gap: the
/// schema cannot say anything about a table it lacks.
pub(super) fn no_such(what: &str, schema: &Schema) -> ToolResult {
    ToolResult {
        text: format!(
            "The schema has no {what} ({} tables are loaded), so the usage index knows nothing \
             about it. Check the spelling and `[workspace.schema]` in `oxabl.toml`.\n",
            schema.tables().count()
        ),
        truncated: false,
        is_error: false,
    }
}

/// The file and line of a place, as an answer writes it. The text of a file is
/// read once for the call, and only for a place that the answer shows, so the
/// bound of the answer bounds the files read.
pub(super) struct Places<'a, 'h> {
    unit: &'a Unit<'h>,
    lines: HashMap<PathBuf, Option<Lines>>,
}

impl<'a, 'h> Places<'a, 'h> {
    pub(super) fn new(unit: &'a Unit<'h>) -> Self {
        Places {
            unit,
            lines: HashMap::new(),
        }
    }

    /// `path:line`, or the path alone when its text cannot be read.
    pub(super) fn at(&mut self, place: &PlaceUsage) -> String {
        let shown = self.unit.display(&place.path);
        let unit = self.unit;
        let lines = self
            .lines
            .entry(place.path.clone())
            .or_insert_with(|| unit.read(&place.path).ok().map(Lines::new));
        match lines {
            Some(lines) => format!("{shown}:{}", lines.position(place.start).0),
            None => shown,
        }
    }

    /// [`at`](Self::at), and the root that includes the file when the place is
    /// in an include.
    fn at_in(&mut self, place: &PlaceUsage, root: &std::path::Path) -> String {
        let text = self.at(place);
        if place.include {
            format!("{text} (include of {})", self.unit.display(root))
        } else {
            text
        }
    }
}

/// The `table_usage` tool: each unit that touches the table, one line for each
/// statement.
pub(super) fn table_usage(
    unit: &Unit<'_>,
    table: &str,
    limit: Option<u32>,
) -> Result<ToolResult, String> {
    let name = table_name(&unit.config.pipeline.schema, table)?;
    let limit = listed(limit);
    let ready = match ready(unit, &format!("`{name}`"))? {
        Wait::Done(result) => return Ok(result),
        Wait::Ready(ready) => *ready,
    };
    let schema = &ready.workspace.config.schema;
    let id = match find_table(schema, name) {
        Ok(id) => id,
        Err(answer) => return Ok(answer),
    };
    let window = Window { offset: 0, limit };
    let Some(usage) = ready.index.table_usage(schema, id, window) else {
        return Ok(no_such(&format!("table `{name}`"), schema));
    };
    let mut report = Report::new();
    configuration_warnings(unit, &mut report);
    let mut places = Places::new(unit);
    describe_table(&mut report, &mut places, &ready, &usage, limit);
    Ok(report.finish("Ask for fewer units with `limit`."))
}

pub(super) fn configuration_warnings(unit: &Unit<'_>, report: &mut Report) {
    for warning in unit.warnings.iter() {
        report.push(&format!("configuration warning: {warning}"));
    }
}

/// How many files the pass analysed, and how many it could not.
pub(super) fn pass_files(ready: &Ready) -> String {
    let analysed = ready.index.parts().len();
    match ready.index.unanalysed_count() {
        0 => format!("the pass analysed {analysed} files"),
        missed => format!("the pass analysed {analysed} files and could not analyse {missed}"),
    }
}

fn describe_table(
    report: &mut Report,
    places: &mut Places<'_, '_>,
    ready: &Ready,
    usage: &TableUsage,
    limit: usize,
) {
    let (total, name) = (usage.units.total, &usage.table);
    if total == 0 {
        report.push(&format!(
            "No statement is known to touch `{name}` ({}).",
            pass_files(ready)
        ));
    } else {
        report.push(&format!(
            "{total} unit{} {} `{name}` ({}):",
            plural(total),
            if total == 1 { "touches" } else { "touch" },
            pass_files(ready)
        ));
    }
    if total > limit {
        report.push(&format!(
            "Showing {limit} of {total} units (raise `limit`, at most {MAX_LISTED})."
        ));
        report.mark_limited();
    }
    for unit in &usage.units.rows {
        if report.is_full() {
            break;
        }
        describe_unit(report, places, unit);
    }
    push_gaps(report, places, &usage.gaps.rows, usage.gaps.total, name);
    if total == 0 && usage.gaps.total == 0 {
        report.push("No gap hides a use: the table is not used by the analysed code.");
    }
}

fn describe_unit(report: &mut Report, places: &mut Places<'_, '_>, unit: &UnitUsage) {
    for effect in unit.effects.iter().take(MAX_STATEMENTS_PER_UNIT) {
        let place = places.at_in(&effect.place, &unit.root);
        report.push(&format!(
            "{place}  {}: {}",
            unit.unit,
            effect_text(effect, true)
        ));
    }
    let more = unit.effects.len().saturating_sub(MAX_STATEMENTS_PER_UNIT);
    if more > 0 {
        report.push(&format!(
            "  and {more} more statement{} in {}",
            plural(more),
            unit.unit
        ));
        report.mark_limited();
    }
}

/// The operation of an effect as the `effects` tool shows it: `read NO-LOCK`, or
/// `update`. Only a read shows its lock.
pub(super) fn operation(effect: &EffectUsage) -> String {
    effect_text(effect, false)
}

/// The operation of an effect: `read NO-LOCK`, `update EXCLUSIVE-LOCK`. With
/// `detail`, also the lock of a write, how the search chose its index and the
/// fields.
fn effect_text(effect: &EffectUsage, detail: bool) -> String {
    let mut text = effect.operation.to_string();
    if let Some(lock) = effect.lock
        && (detail || effect.operation == "read")
    {
        text.push(' ');
        text.push_str(&lock_text(lock));
    }
    if !detail {
        return text;
    }
    if let Some(access) = &effect.access {
        text.push_str(&format!(", {}", access_text(access)));
    }
    if let Some(fields) = &effect.fields {
        text.push_str(&fields_text(fields));
    }
    text
}

/// `no-lock` as `NO-LOCK`, and the two labels that are not a lock phrase.
fn lock_text(lock: &str) -> String {
    match lock {
        "share-lock(default)" => "SHARE-LOCK (default)".to_string(),
        "unknown" => "(lock unknown)".to_string(),
        other => other.to_ascii_uppercase(),
    }
}

fn access_text(access: &AccessUsage) -> String {
    let whole = if access.whole { ", whole index" } else { "" };
    match (access.kind, &access.index) {
        ("index", Some(index)) => match access.reason {
            Some(reason) => format!("index {index} ({reason}){whole}"),
            None => format!("index {index}{whole}"),
        },
        ("unknown", _) => format!(
            "index not known ({})",
            access.unknown.unwrap_or("no reason given")
        ),
        (kind, _) => format!("{}{whole}", kind.replace('-', " ")),
    }
}

fn fields_text(fields: &FieldSetUsage) -> String {
    let mut text = String::new();
    for (word, all, names) in [
        ("reads", fields.all_read, &fields.read),
        ("writes", fields.all_written, &fields.written),
    ] {
        if all {
            text.push_str(&format!(", {word} all fields"));
        } else if !names.is_empty() {
            text.push_str(&format!(", {word} {}", names.join(" ")));
        }
    }
    text
}

/// The gaps: places that can touch any table, so that a list without them can be
/// short. `total` can be more than `rows`.
pub(super) fn push_gaps(
    report: &mut Report,
    places: &mut Places<'_, '_>,
    rows: &[UsageGap],
    total: usize,
    subject: &str,
) {
    if total == 0 {
        return;
    }
    report.push(&format!(
        "Not known: {total} place{} can touch any table, so the list above can miss uses of \
         `{subject}`:",
        plural(total)
    ));
    for gap in rows.iter().take(MAX_GAP_LINES) {
        report.push(&format!("  {}", gap_text(places, gap)));
    }
    let hidden = total.saturating_sub(rows.len().min(MAX_GAP_LINES));
    if hidden > 0 {
        report.push(&format!("  and {hidden} more"));
        report.mark_limited();
    }
}

fn gap_text(places: &mut Places<'_, '_>, gap: &UsageGap) -> String {
    let at = match &gap.place {
        Some(place) => places.at_in(place, &gap.root),
        None => places.unit.display(&gap.root),
    };
    match &gap.unit {
        Some(unit) => format!("{at}  {unit}: {}", gap.reason),
        None => format!("{at}  {}", gap.reason),
    }
}

/// The `field_usage` tool: each reference to the field, and each statement that
/// covers it as part of a record.
pub(super) fn field_usage(
    unit: &Unit<'_>,
    table: &str,
    field: &str,
    limit: Option<u32>,
) -> Result<ToolResult, String> {
    let name = table_name(&unit.config.pipeline.schema, table)?;
    let field = field.trim();
    if field.is_empty() {
        return Err("the field name is empty".to_string());
    }
    let limit = listed(limit);
    let subject = format!("`{name}.{field}`");
    let ready = match ready(unit, &subject)? {
        Wait::Done(result) => return Ok(result),
        Wait::Ready(ready) => *ready,
    };
    let schema = &ready.workspace.config.schema;
    let id = match find_table(schema, name) {
        Ok(id) => id,
        Err(answer) => return Ok(answer),
    };
    let Some(position) = field_position(schema, id, field) else {
        return Ok(field_refused(schema, id, field));
    };
    let window = Window { offset: 0, limit };
    let Some(usage) = ready.index.field_usage(schema, (id, position), window) else {
        return Ok(field_refused(schema, id, field));
    };
    let mut report = Report::new();
    configuration_warnings(unit, &mut report);
    let mut places = Places::new(unit);
    let shown = (&usage.table, &usage.field);
    let total = usage.rows.total;
    let heading = format!("`{}.{}`", shown.0, shown.1);
    if total == 0 {
        report.push(&format!(
            "No statement is known to name {heading} ({}).",
            pass_files(&ready)
        ));
    } else {
        report.push(&format!(
            "{total} reference{} to {heading} ({}):",
            plural(total),
            pass_files(&ready)
        ));
    }
    if total > limit {
        report.push(&format!(
            "Showing {limit} of {total} references (raise `limit`, at most {MAX_LISTED})."
        ));
        report.mark_limited();
    }
    for row in &usage.rows.rows {
        if report.is_full() {
            break;
        }
        report.push(&field_row_text(&mut places, row));
    }
    push_field_gaps(&mut report, &usage.gaps, total, &heading);
    Ok(report.finish("Ask for fewer references with `limit`."))
}

/// Why a field name gives no answer: the table has no such field, or two.
fn field_refused(schema: &Schema, table: TableId, field: &str) -> ToolResult {
    let text = match schema
        .get_by_id(table)
        .map(|def| (def.display_name.clone(), def.resolve_field_by_name(field)))
    {
        Some((name, FieldResolution::Ambiguous)) => format!(
            "`{field}` is the start of more than one field of `{name}`: write the whole name.\n"
        ),
        Some((name, _)) => {
            format!("`{name}` has no field `{field}`, so the usage index knows nothing about it.\n")
        }
        None => format!("The schema has no table for `{field}`.\n"),
    };
    ToolResult {
        text,
        truncated: false,
        is_error: false,
    }
}

fn field_row_text(places: &mut Places<'_, '_>, row: &FieldUseRow) -> String {
    let place = places.at_in(&row.place, &row.root);
    let access = if row.write { "write" } else { "read" };
    let how = if row.whole_record {
        "as part of a whole-record statement".to_string()
    } else if row.abbreviated {
        format!("`{}` (an abbreviation)", row.written)
    } else {
        format!("`{}`", row.written)
    };
    format!("{place}  {}: {access} {how}", row.unit)
}

fn push_field_gaps(report: &mut Report, gaps: &[String], total: usize, heading: &str) {
    if gaps.is_empty() {
        if total == 0 {
            report.push("No gap hides a use: the field is not used by the analysed code.");
        }
        return;
    }
    report.push(&format!(
        "Not known: the list above can miss uses of {heading}:"
    ));
    for gap in gaps.iter().take(MAX_GAP_LINES) {
        report.push(&format!("  {gap}"));
    }
    if gaps.len() > MAX_GAP_LINES {
        report.push(&format!("  and {} more", gaps.len() - MAX_GAP_LINES));
        report.mark_limited();
    }
}

/// The `index_usage` tool: what the known searches do to each index of the table.
pub(super) fn index_usage(unit: &Unit<'_>, table: &str) -> Result<ToolResult, String> {
    let name = table_name(&unit.config.pipeline.schema, table)?;
    let ready = match ready(unit, &format!("the indexes of `{name}`"))? {
        Wait::Done(result) => return Ok(result),
        Wait::Ready(ready) => *ready,
    };
    let schema = &ready.workspace.config.schema;
    let id = match find_table(schema, name) {
        Ok(id) => id,
        Err(answer) => return Ok(answer),
    };
    let Some(usage) = ready.index.index_usage(schema, id) else {
        return Ok(no_such(&format!("table `{name}`"), schema));
    };
    let mut report = Report::new();
    configuration_warnings(unit, &mut report);
    let mut places = Places::new(unit);
    describe_indexes(&mut report, &mut places, &ready, &usage);
    Ok(report.finish("Ask about one table at a time."))
}

fn describe_indexes(
    report: &mut Report,
    places: &mut Places<'_, '_>,
    ready: &Ready,
    usage: &IndexUsage,
) {
    report.push(&format!(
        "Indexes of `{}`: {} known search{} ({}):",
        usage.table,
        usage.known_searches,
        if usage.known_searches == 1 { "" } else { "es" },
        pass_files(ready)
    ));
    for index in &usage.indexes {
        report.push(&format!("  {}", index_text(index)));
    }
    push_searches(
        report,
        places,
        &usage.unknown,
        "Searches of the table whose index is not known",
    );
    push_searches(
        report,
        places,
        &usage.gaps,
        "Places that can hold a search of any index",
    );
    if usage.truncated {
        report.push("The lists of searches were cut at their bound.");
        report.mark_limited();
    }
}

fn index_text(index: &IndexRow) -> String {
    let mut flags = Vec::new();
    for (set, word) in [
        (index.primary, "primary"),
        (index.unique, "unique"),
        (index.word, "word index"),
        (!index.active, "inactive"),
    ] {
        if set {
            flags.push(word);
        }
    }
    let flags = if flags.is_empty() {
        String::new()
    } else {
        format!(" ({})", flags.join(", "))
    };
    let state = if index.unused {
        "no search uses it, and every search of the workspace is known".to_string()
    } else if index.use_unknown {
        "no known search uses it, but a search that is not known can have".to_string()
    } else if !index.active || index.word {
        "no search chooses it".to_string()
    } else {
        format!(
            "{} search{}, {} read the whole index",
            index.searches,
            if index.searches == 1 { "" } else { "es" },
            index.whole
        )
    };
    match &index.redundant_to {
        Some(other) => format!("{}{flags}: {state}; redundant to {other}", index.name),
        None => format!("{}{flags}: {state}", index.name),
    }
}

fn push_searches(
    report: &mut Report,
    places: &mut Places<'_, '_>,
    searches: &[SearchUsage],
    heading: &str,
) {
    if searches.is_empty() {
        return;
    }
    report.push(&format!("{heading} ({}):", searches.len()));
    for search in searches.iter().take(MAX_GAP_LINES) {
        let place = places.at_in(&search.place, &search.root);
        let why = search.access.unknown.unwrap_or("not known");
        report.push(&format!("  {place}  {}: {why}", search.unit));
    }
    let hidden = searches.len().saturating_sub(MAX_GAP_LINES);
    if hidden > 0 {
        report.push(&format!("  and {hidden} more"));
        report.mark_limited();
    }
}

pub(super) fn plural(count: usize) -> &'static str {
    if count == 1 { "" } else { "s" }
}
