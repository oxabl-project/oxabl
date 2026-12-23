//! The call map of one file, for `oxabl explain --calls`: what each routine
//! calls, who calls it, and which record buffers of the file it touches. The
//! calls are those of the effect model and the buffers those of the scope
//! analysis; nothing here searches other files.

use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::{self, Write};
use std::path::Path;

use oxabl_analyze::ExpandedFile;
use oxabl_ast::{ExpressionKind, Span, StatementKind};
use oxabl_effects::{UnitCall, UnitEffects};
use oxabl_flow::{UnitId, UnitKind};
use oxabl_index::calls::{CallKind, CallTarget, UnknownCall};
use oxabl_lexer::{Kind, Token};
use oxabl_parser::Program;
use oxabl_scope::{BufferId, FileScopes, ReadKind, Table, UpdateKind};
use oxabl_semantic::AnalysisContext;
use oxabl_workspace::FileSystem;
use serde::Serialize;

use crate::effects::{ParsedFile, with_file_context};
use crate::{Expansion, LintPipeline};

/// The routines of one file and what connects them.
#[derive(Debug)]
pub struct CallMap {
    routines: Vec<Routine>,
    /// Why calls or buffer uses of the whole file may be missing.
    incomplete: BTreeSet<&'static str>,
}

#[derive(Debug, Serialize)]
struct Document<'a> {
    version: u32,
    file: &'a str,
    coordinates: &'static str,
    incomplete: &'a BTreeSet<&'static str>,
    routines: Vec<&'a Routine>,
}

#[derive(Debug, Serialize)]
struct Routine {
    /// The kind and the name, with `#n` for the n-th declaration of both.
    id: String,
    kind: &'static str,
    name: Option<String>,
    line: usize,
    /// Where an include declares the routine.
    #[serde(skip_serializing_if = "Option::is_none")]
    include: Option<IncludePlace>,
    calls: Vec<Edge>,
    called_by: Vec<Edge>,
    programs: Vec<RunTarget>,
    classes: Vec<Class>,
    unresolved: Vec<Unresolved>,
    buffers: Vec<Buffer>,
    /// The reasons the effect model gives for this routine.
    incomplete: Vec<&'static str>,
    /// The routine in the bytes of the root file.
    #[serde(skip)]
    span: Option<Span>,
}

#[derive(Debug, Serialize)]
struct IncludePlace {
    file: String,
    line: usize,
}

#[derive(Debug, Serialize)]
struct Edge {
    id: String,
    /// The name has more than one declaration, and the call reaches one.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    one_of: bool,
    lines: BTreeSet<usize>,
}

#[derive(Debug, Serialize)]
struct RunTarget {
    name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    procedure: Option<String>,
    kind: &'static str,
    lines: BTreeSet<usize>,
}

#[derive(Debug, Serialize)]
struct Class {
    name: String,
    lines: BTreeSet<usize>,
}

#[derive(Debug, Serialize)]
struct Unresolved {
    name: Option<String>,
    reason: &'static str,
    lines: BTreeSet<usize>,
}

/// What a routine does with a record buffer.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize)]
#[serde(rename_all = "kebab-case")]
enum Access {
    /// It changes which record the buffer holds.
    Position,
    Read,
    Write,
    /// `BUFFER b` goes to a call, which may change the record.
    Passed,
    /// A statement the model does not know names it.
    Unmodelled,
}

impl Access {
    fn as_str(self) -> &'static str {
        match self {
            Access::Position => "position",
            Access::Read => "read",
            Access::Write => "write",
            Access::Passed => "passed",
            Access::Unmodelled => "unmodelled",
        }
    }
}

/// A buffer of the file level: every routine of the file shares it.
#[derive(Debug, Serialize)]
struct Buffer {
    name: String,
    /// `buffer`, or `temp-table` for a buffer of one.
    kind: &'static str,
    table: String,
    access: BTreeSet<Access>,
    lines: BTreeSet<usize>,
}

/// The buffers of one unit, by folded name.
type Buffers = BTreeMap<String, Buffer>;

/// The buffer `name` of one unit, with `line` added.
fn note<'a>(buffers: &'a mut Buffers, name: &str, table: &Table, line: usize) -> &'a mut Buffer {
    let buffer = buffers
        .entry(name.to_ascii_lowercase())
        .or_insert_with(|| Buffer {
            name: name.to_string(),
            kind: if table.is_temp_table() {
                "temp-table"
            } else {
                "buffer"
            },
            table: table
                .qualified_name()
                .map_or_else(|| table.name().to_string(), Cow::into_owned),
            access: BTreeSet::new(),
            lines: BTreeSet::new(),
        });
    buffer.lines.insert(line);
    buffer
}

/// The innermost unit whose text holds the byte `at`.
fn innermost(units: &[UnitEffects], at: u32) -> Option<usize> {
    units
        .iter()
        .enumerate()
        .filter(|(_, u)| u.span.start <= at && at < u.span.end)
        .min_by_key(|(_, u)| u.span.end - u.span.start)
        .map(|(i, _)| i)
}

/// Each `EMPTY TEMP-TABLE name` of the file, as the byte of the statement and
/// the name. The scope analysis skips the statement.
fn emptied<'a>(text: &'a str, tokens: &'a [Token]) -> impl Iterator<Item = (u32, &'a str)> {
    let mut words = tokens.iter().filter(|token| token.kind != Kind::Comment);
    std::iter::from_fn(move || {
        loop {
            let empty = words.find(|token| token.kind == Kind::Empty)?;
            if words.clone().next().map(|token| token.kind) == Some(Kind::TempTable) {
                words.next();
                let name = words.next()?;
                return Some((empty.start, text.get(name.range())?));
            }
        }
    })
}

/// The file level of the scope analysis, whose buffers every routine shares.
struct FileLevel<'a> {
    scopes: &'a FileScopes,
    main: Option<UnitId>,
}

impl FileLevel<'_> {
    fn shares(&self, buffer: BufferId) -> bool {
        Some(self.scopes.buffer(buffer).owner) == self.main
    }
}

/// Per unit, the buffers of the file level that it touches. A buffer that a
/// routine declares is that routine's own, and is left out.
fn shared_buffers(
    scopes: &FileScopes,
    units: &[UnitEffects],
    places: &Places<'_>,
    tokens: &[Token],
) -> Vec<Buffers> {
    let mut found: Vec<Buffers> = units.iter().map(|_| Buffers::new()).collect();
    let file = FileLevel {
        scopes,
        main: scopes.units().first().map(|unit| unit.unit),
    };
    note_reads(&file, &mut found, places);
    note_references(&file, &mut found, places, tokens);
    note_emptied(&file, &mut found, places, units, tokens);
    found
}

fn note_reads(file: &FileLevel<'_>, found: &mut [Buffers], places: &Places<'_>) {
    for read in file.scopes.reads() {
        let line = places.line(read.at.start);
        let buffers = &mut found[read.unit.index()];
        if read.kind == ReadKind::CanFind {
            // `CAN-FIND` reads with a buffer of its own, so it leaves the
            // shared one alone. A temp-table is still state of the file.
            if let Table::TempTable { name, .. } = &read.table {
                let buffer = note(buffers, name, &read.table, line);
                buffer.access.insert(Access::Read);
            }
        } else if let Some(id) = read.buffer.filter(|id| file.shares(*id)) {
            let shared = file.scopes.buffer(id);
            let buffer = note(buffers, &shared.label(), &shared.table, line);
            buffer.access.extend([Access::Position, Access::Read]);
        }
    }
}

fn note_references(
    file: &FileLevel<'_>,
    found: &mut [Buffers],
    places: &Places<'_>,
    tokens: &[Token],
) {
    for reference in file.scopes.references() {
        if !file.shares(reference.buffer) {
            continue;
        }
        let access: &[Access] = match reference.write {
            Some(UpdateKind::Create | UpdateKind::Delete) => &[Access::Position, Access::Write],
            // A lock is no write; the read that takes it is in `reads`.
            Some(UpdateKind::ExclusiveRead) => &[],
            Some(UpdateKind::Assign | UpdateKind::BufferCopy | UpdateKind::Input) => {
                &[Access::Write]
            }
            None if reference.passed => &[Access::Passed],
            None if reference.opaque => &[Access::Unmodelled],
            None if is_release(tokens, reference.at) => &[Access::Position],
            None if is_strong_scope(tokens, reference.at) => &[],
            None => &[Access::Read],
        };
        if access.is_empty() {
            continue;
        }
        let shared = file.scopes.buffer(reference.buffer);
        let line = places.line(reference.at.start);
        let buffers = &mut found[reference.unit.index()];
        let buffer = note(buffers, &shared.label(), &shared.table, line);
        buffer.access.extend(access);
    }
}

fn note_emptied(
    file: &FileLevel<'_>,
    found: &mut [Buffers],
    places: &Places<'_>,
    units: &[UnitEffects],
    tokens: &[Token],
) {
    // A temp-table is declared at the file level only, so each is shared.
    for (at, name) in emptied(&places.expanded.text, tokens) {
        let Some(unit) = innermost(units, at) else {
            continue;
        };
        // The spelling of the definition, when the file names it elsewhere.
        let name = file
            .scopes
            .buffers()
            .iter()
            .find(|buffer| file.shares(buffer.id) && buffer.name.eq_ignore_ascii_case(name))
            .map_or(name, |buffer| buffer.name.as_str());
        let table = Table::TempTable {
            name: name.to_string(),
            no_undo: false,
        };
        let buffer = note(&mut found[unit], name, &table, places.line(at));
        buffer.access.insert(Access::Write);
    }
}

/// The kinds of the words before `at`, the nearest first.
fn words_before(tokens: &[Token], at: Span) -> impl Iterator<Item = Kind> + '_ {
    let before = tokens.partition_point(|token| token.start < at.start);
    tokens[..before]
        .iter()
        .rev()
        .filter(|token| token.kind != Kind::Comment)
        .map(|token| token.kind)
}

fn is_release(tokens: &[Token], at: Span) -> bool {
    words_before(tokens, at).next() == Some(Kind::Release)
}

/// Whether the name at `at` is one of the list of a `DO FOR` or `REPEAT FOR`:
/// it sets the scope of the buffer and reads no record.
fn is_strong_scope(tokens: &[Token], at: Span) -> bool {
    let mut words = words_before(tokens, at);
    loop {
        match words.next() {
            Some(Kind::Comma) if words.next().is_some() => {}
            Some(Kind::KwFor) => return matches!(words.next(), Some(Kind::Do | Kind::Repeat)),
            _ => return false,
        }
    }
}

fn call_word(kind: CallKind) -> &'static str {
    match kind {
        CallKind::Run => "run",
        CallKind::Persistent => "persistent",
        CallKind::Remote => "remote",
        CallKind::Call => "call",
        CallKind::Publish => "publish",
    }
}

/// One routine id for each unit, in source order.
fn ids<'a>(units: impl Iterator<Item = (UnitKind, Option<&'a str>)>) -> Vec<String> {
    let mut seen: BTreeMap<String, usize> = BTreeMap::new();
    units
        .map(|(kind, name)| {
            let base = match name {
                Some(name) => format!("{}:{name}", kind.as_str()),
                None => kind.as_str().to_string(),
            };
            let count = seen.entry(base.to_ascii_lowercase()).or_insert(0);
            *count += 1;
            if *count == 1 {
                base
            } else {
                format!("{base}#{count}")
            }
        })
        .collect()
}

/// Where a byte of the expanded text is in the files.
struct Places<'a> {
    expanded: &'a ExpandedFile,
    files: &'a dyn FileSystem,
    /// The first byte of each line of the root file.
    line_starts: Vec<u32>,
}

impl<'a> Places<'a> {
    fn new(source: &str, expanded: &'a ExpandedFile, files: &'a dyn FileSystem) -> Self {
        let line_starts = std::iter::once(0)
            .chain(source.match_indices('\n').map(|(i, _)| i + 1))
            .map(|start| u32::try_from(start).unwrap_or(u32::MAX))
            .collect();
        Places {
            expanded,
            files,
            line_starts,
        }
    }

    /// The place in the root file: of the text itself, or of the include
    /// reference that brought it.
    fn root(&self, at: u32) -> Option<Span> {
        self.expanded
            .resolve_root_span(first_byte(at))
            .or_else(|| self.expanded.resolve_include_site(first_byte(at)))
    }

    fn line(&self, at: u32) -> usize {
        self.root(at).map_or(0, |span| {
            self.line_starts
                .partition_point(|&start| start <= span.start)
        })
    }

    fn include(&self, at: u32) -> Option<IncludePlace> {
        let (file, span, _) = self.expanded.resolve_include_span(first_byte(at))?;
        let written = self.files.read(file).ok()?;
        let before = written.get(..span.start as usize)?;
        Some(IncludePlace {
            file: file.display().to_string(),
            line: before.matches('\n').count() + 1,
        })
    }
}

fn first_byte(at: u32) -> Span {
    Span {
        start: at,
        end: at.saturating_add(1),
    }
}

impl LintPipeline<'_> {
    /// The call map of the file of this handle. `source` is the text the
    /// expansion was made from. `None` without a file or an expansion.
    pub fn call_map(&self, source: &str, expansion: &Expansion) -> Option<CallMap> {
        let path = self.file()?;
        let expanded = expansion.expanded()?;
        let text = expanded.text.as_str();
        let tokens = oxabl_lexer::tokenize(text);
        let program = oxabl_parser::Parser::new(&tokens, text)
            .without_comments()
            .parse_program();
        let index = self.batch_index();
        let index = self.effect_index(&index);
        let places = Places::new(source, expanded, self.file_system());
        let file = ParsedFile {
            path,
            expanded,
            tokens: &tokens,
            program: &program,
        };
        let map = with_file_context(self.config(), &file, index, |ctx| {
            build(ctx, &program, &tokens, &places)
        });
        Some(map)
    }
}

fn build(
    ctx: &AnalysisContext<'_>,
    program: &Program,
    tokens: &[Token],
    places: &Places<'_>,
) -> CallMap {
    let mut incomplete = BTreeSet::new();
    if !program.errors.is_empty() {
        incomplete.insert("recovered-parse");
    }
    if places.expanded.lost_include_text() {
        incomplete.insert("unexpanded-include");
    }
    let shared = oxabl_lint::RunShared::default();
    shared.fields_read(false);
    let effects = shared.effects(program.statements, ctx);
    if shared.calls(program.statements, ctx).truncated {
        incomplete.insert("too-many-calls");
    }
    let units = effects.units();
    let scopes = shared.scopes(program.statements, ctx);
    let buffers = shared_buffers(scopes, units, places, tokens);
    let mut routines = routines_of(units, buffers, places);
    let class = program
        .pools
        .stmt_iter(program.statements)
        .find_map(|s| match s.kind {
            StatementKind::Class { name, .. } => Some(program.pools.ident(name)),
            _ => None,
        });
    connect(&mut routines, units, places, class);
    for expression in program.pools.exprs.iter() {
        let ExpressionKind::New { class_name, .. } = expression.kind else {
            continue;
        };
        let at = expression.span.start;
        if let Some(i) = innermost(units, at) {
            routines[i].class(program.pools.name(class_name), places.line(at));
        }
    }
    // The file level of a class runs nothing.
    routines.retain(|routine| routine.kind != "main" || !routine.is_empty());
    CallMap {
        routines,
        incomplete,
    }
}

/// One routine for each unit, with its buffers and no calls yet.
fn routines_of(units: &[UnitEffects], buffers: Vec<Buffers>, places: &Places<'_>) -> Vec<Routine> {
    let ids = ids(units.iter().map(|u| (u.kind, u.name.as_deref())));
    units
        .iter()
        .zip(ids)
        .zip(buffers)
        .map(|((unit, id), buffers)| {
            let last = unit.span.end.saturating_sub(1);
            let mut buffers: Vec<Buffer> = buffers.into_values().collect();
            buffers.sort_by(|a, b| a.lines.first().cmp(&b.lines.first()));
            Routine {
                id,
                kind: unit.kind.as_str(),
                name: unit.name.clone(),
                line: places.line(unit.span.start),
                include: places.include(unit.span.start),
                calls: Vec::new(),
                called_by: Vec::new(),
                programs: Vec::new(),
                classes: Vec::new(),
                unresolved: Vec::new(),
                buffers,
                incomplete: unit.unknown.iter().map(|(r, _)| r.as_str()).collect(),
                span: places
                    .root(unit.span.start)
                    .zip(places.root(last))
                    .map(|(from, to)| Span {
                        start: from.start,
                        end: to.end,
                    }),
            }
        })
        .collect()
}

/// Fill in who calls whom, and what each routine calls outside the file.
fn connect(
    routines: &mut [Routine],
    units: &[UnitEffects],
    places: &Places<'_>,
    class: Option<&str>,
) {
    // The units that each call target can name.
    let mut declared: BTreeMap<(&str, String), Vec<usize>> = BTreeMap::new();
    for (i, unit) in units.iter().enumerate() {
        if let Some(name) = &unit.name {
            declared
                .entry((unit.kind.as_str(), name.to_ascii_lowercase()))
                .or_default()
                .push(i);
        }
    }
    for (caller, unit) in units.iter().enumerate() {
        for call in &unit.calls {
            let at = places.line(call.at.start);
            let own = class
                .and_then(|class| named_by_class(call, &places.expanded.text, class))
                .filter(|name| {
                    let key = (UnitKind::Method.as_str(), name.to_ascii_lowercase());
                    declared.contains_key(&key)
                });
            let inside = own
                .map(|name| (UnitKind::Method, name))
                .or_else(|| routines[caller].outside(call, at));
            let Some((kind, name)) = inside else {
                continue;
            };
            let key = (kind.as_str(), name.to_ascii_lowercase());
            let Some(callees) = declared.get(&key) else {
                // An abstract method has no body.
                routines[caller].unresolved(Some(name), "no-routine", at);
                continue;
            };
            let one_of = callees.len() > 1;
            for &callee in callees {
                let to = routines[callee].id.clone();
                let from = routines[caller].id.clone();
                edge(&mut routines[caller].calls, &to, one_of, at);
                edge(&mut routines[callee].called_by, &from, one_of, at);
            }
        }
    }
}

/// The method of `Class:name()` when `Class` is the class of the file. The
/// call graph does not know the receiver.
fn named_by_class<'a>(call: &'a UnitCall, text: &str, class: &str) -> Option<&'a str> {
    let CallTarget::Unknown {
        name: Some(name),
        reason: UnknownCall::Method,
    } = &call.target
    else {
        return None;
    };
    let before = text.get(..call.at.start as usize)?.strip_suffix(':')?;
    let receiver = before
        .rsplit(|c: char| !(c.is_alphanumeric() || "._-".contains(c)))
        .next()?;
    let short = class.rsplit('.').next()?;
    (receiver.eq_ignore_ascii_case(class) || receiver.eq_ignore_ascii_case(short))
        .then_some(name.as_str())
}

fn edge(edges: &mut Vec<Edge>, id: &str, one_of: bool, line: usize) {
    match edges.iter_mut().find(|edge| edge.id == id) {
        Some(edge) => {
            edge.lines.insert(line);
        }
        None => edges.push(Edge {
            id: id.to_string(),
            one_of,
            lines: BTreeSet::from([line]),
        }),
    }
}

impl Routine {
    /// Note a call that leaves the file. Returns the kind and name of a call
    /// that stays in it.
    fn outside<'c>(&mut self, call: &'c UnitCall, line: usize) -> Option<(UnitKind, &'c str)> {
        match &call.target {
            CallTarget::Procedure(name) => return Some((UnitKind::Procedure, name)),
            CallTarget::Function(name) => return Some((UnitKind::Function, name)),
            CallTarget::Method(name) => return Some((UnitKind::Method, name)),
            CallTarget::Program(name) => self.program(name, None, call_word(call.kind), line),
            CallTarget::InProgram { program, procedure } => {
                self.program(program, Some(procedure), call_word(call.kind), line);
            }
            CallTarget::Library(name) => self.program(name, None, "library", line),
            CallTarget::Unknown { name, reason } => {
                self.unresolved(name.as_deref(), reason.as_str(), line);
            }
        }
        None
    }

    fn program(&mut self, name: &str, procedure: Option<&str>, kind: &'static str, line: usize) {
        let found = self.programs.iter_mut().find(|program| {
            program.kind == kind
                && program.name.eq_ignore_ascii_case(name)
                && program.procedure.as_deref() == procedure
        });
        match found {
            Some(program) => {
                program.lines.insert(line);
            }
            None => self.programs.push(RunTarget {
                name: name.to_string(),
                procedure: procedure.map(str::to_string),
                kind,
                lines: BTreeSet::from([line]),
            }),
        }
    }

    fn class(&mut self, name: &str, line: usize) {
        match self
            .classes
            .iter_mut()
            .find(|class| class.name.eq_ignore_ascii_case(name))
        {
            Some(class) => {
                class.lines.insert(line);
            }
            None => self.classes.push(Class {
                name: name.to_string(),
                lines: BTreeSet::from([line]),
            }),
        }
    }

    fn unresolved(&mut self, name: Option<&str>, reason: &'static str, line: usize) {
        let found = self
            .unresolved
            .iter_mut()
            .find(|call| call.reason == reason && call.name.as_deref() == name);
        match found {
            Some(call) => {
                call.lines.insert(line);
            }
            None => self.unresolved.push(Unresolved {
                name: name.map(str::to_string),
                reason,
                lines: BTreeSet::from([line]),
            }),
        }
    }

    fn is_empty(&self) -> bool {
        self.calls.is_empty()
            && self.called_by.is_empty()
            && self.programs.is_empty()
            && self.classes.is_empty()
            && self.unresolved.is_empty()
            && self.buffers.is_empty()
    }
}

fn lines(lines: &BTreeSet<usize>) -> String {
    let parts: Vec<String> = lines.iter().map(usize::to_string).collect();
    parts.join(",")
}

impl Routine {
    fn head(&self, out: &mut impl Write) -> fmt::Result {
        match &self.name {
            Some(name) => write!(out, "{} {name}", self.kind)?,
            None => out.write_str(self.kind)?,
        }
        write!(out, " @{}", self.line)?;
        if let Some(include) = &self.include {
            write!(out, " (in {}:{})", include.file, include.line)?;
        }
        writeln!(out)
    }

    fn text(&self, out: &mut impl Write, names: &BTreeMap<&str, &str>) -> fmt::Result {
        self.head(out)?;
        if !self.calls.is_empty() {
            writeln!(out, "  calls: {}", edges(&self.calls, names))?;
        }
        if !self.called_by.is_empty() {
            writeln!(out, "  called by: {}", edges(&self.called_by, names))?;
        }
        self.text_outside(out)?;
        for buffer in &self.buffers {
            buffer.text(out)?;
        }
        if !self.incomplete.is_empty() {
            writeln!(out, "  incomplete: {}", self.incomplete.join(", "))?;
        }
        Ok(())
    }

    fn text_outside(&self, out: &mut impl Write) -> fmt::Result {
        for program in &self.programs {
            write!(out, "  {}: {}", program.kind, program.name)?;
            if let Some(procedure) = &program.procedure {
                write!(out, " ({procedure})")?;
            }
            writeln!(out, " @{}", lines(&program.lines))?;
        }
        for class in &self.classes {
            writeln!(out, "  new: {} @{}", class.name, lines(&class.lines))?;
        }
        for call in &self.unresolved {
            out.write_str("  unresolved: ")?;
            if let Some(name) = &call.name {
                write!(out, "{name} ")?;
            }
            writeln!(out, "({}) @{}", call.reason, lines(&call.lines))?;
        }
        Ok(())
    }
}

impl Buffer {
    fn text(&self, out: &mut impl Write) -> fmt::Result {
        write!(out, "  {} {}", self.kind, self.name)?;
        // A temp-table's own buffer has its name.
        if self.kind != "temp-table" || self.name != self.table {
            write!(out, " ({})", self.table)?;
        }
        let access: Vec<&str> = self.access.iter().map(|a| a.as_str()).collect();
        writeln!(out, ": {} @{}", access.join(", "), lines(&self.lines))
    }
}

fn edges(edges: &[Edge], names: &BTreeMap<&str, &str>) -> String {
    let parts: Vec<String> = edges
        .iter()
        .map(|edge| {
            let name = names.get(edge.id.as_str()).copied().unwrap_or(&edge.id);
            let mark = if edge.one_of { " (one of)" } else { "" };
            format!("{name} @{}{mark}", lines(&edge.lines))
        })
        .collect();
    parts.join("; ")
}

/// The text form of the routines of a map that `Shown` selects.
struct Text<'a> {
    map: &'a CallMap,
    file: &'a str,
    routines: &'a [&'a Routine],
}

impl fmt::Display for Text<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        // An edge is shown by name, and by its id when the name is not one
        // declaration.
        let names: BTreeMap<&str, &str> = self
            .map
            .routines
            .iter()
            .filter(|routine| !routine.id.contains('#'))
            .filter_map(|routine| Some((routine.id.as_str(), routine.name.as_deref()?)))
            .collect();
        writeln!(out, "{} (file lines)", self.file)?;
        if !self.map.incomplete.is_empty() {
            let reasons: Vec<&str> = self.map.incomplete.iter().copied().collect();
            writeln!(out, "incomplete: {}", reasons.join(", "))?;
        }
        for routine in self.routines {
            routine.text(out, &names)?;
        }
        Ok(())
    }
}

impl CallMap {
    /// The index of the innermost routine that holds the root byte `at`.
    fn routine_at(&self, at: u32) -> Option<usize> {
        self.routines
            .iter()
            .enumerate()
            .filter_map(|(i, routine)| {
                routine
                    .span
                    .filter(|s| s.start <= at && at < s.end)
                    .map(|s| (i, s.end - s.start))
            })
            .min_by_key(|(_, len)| *len)
            .map(|(i, _)| i)
    }

    /// Every routine, or the innermost one that holds the root byte offset
    /// `root_offset`. `json` uses document version 1.
    pub fn render(
        &self,
        file: &Path,
        root_offset: Option<u32>,
        json: bool,
    ) -> Result<String, serde_json::Error> {
        let file = file.display().to_string();
        let selected = root_offset.and_then(|at| self.routine_at(at));
        let routines: Vec<&Routine> = self
            .routines
            .iter()
            .enumerate()
            .filter(|(i, _)| root_offset.is_none() || Some(*i) == selected)
            .map(|(_, routine)| routine)
            .collect();
        if !json {
            let text = Text {
                map: self,
                file: &file,
                routines: &routines,
            };
            return Ok(text.to_string());
        }
        let document = Document {
            version: 1,
            file: &file,
            coordinates: "file-lines",
            incomplete: &self.incomplete,
            routines,
        };
        serde_json::to_string_pretty(&document).map(|mut s| {
            s.push('\n');
            s
        })
    }
}
