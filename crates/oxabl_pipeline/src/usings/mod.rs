//! Organize USINGs: sort the `USING` statements of a file, remove those that
//! nothing uses, and add those that a name needs and that one class resolves
//! (`docs/design/code-actions.md`, "Organize USINGs").
//!
//! The edits are computed here, below every client, from the raw text of one
//! file. The language server turns them into a code action and `oxabl fix`
//! applies them to files.
//!
//! The rules fail closed. A `USING` is removed only when the file, its includes
//! and its macros write no word that it could bring, and when nothing in the
//! file can name a class that no word shows. Each `USING` that is kept for such a
//! doubt gets a reason.

mod block;
mod scan;
mod scopes;
mod types;

use std::cell::OnceCell;
use std::collections::HashSet;
use std::ops::Range;
use std::path::Path;

use oxabl_analyze::ExpandedFile;
use oxabl_common::{Deferred, catch_panic};
use oxabl_lexer::{Kind, tokenize};
use oxabl_parser::Parser;
use oxabl_workspace::FileSystem;

use self::block::{Block, Chunk};
use self::scan::{Filter, Hits, Scan, scan};
use self::scopes::{Scopes, hides};
use crate::completion::case::Case;
use crate::completion::tokens::TokenStream;
use crate::completion::types::{UsingFrom, builtin_listing};
use crate::completion::{ClassCatalog, ListedClasses};
use crate::fix::{TextEdit, UsingLookup, apply_edits, edits_keep_tokens, line_break, using_for};
use crate::{LintPipeline, PipelineConfig, ROOT_FILE_ID, RangeEdit, RawUnit, Refused};

/// The kind of the code action.
pub const KIND: &str = "source.organizeImports.oxabl";
/// The kind that editors ask for: `KIND` is its child.
pub const PARENT_KIND: &str = "source.organizeImports";
const TITLE: &str = "Organize USINGs";

/// What organizing a file reads.
pub struct OrganizeRequest<'a> {
    /// The text as written, with its tokens and tree.
    pub unit: &'a RawUnit,
    pub path: Option<&'a Path>,
    pub config: &'a PipelineConfig,
    pub fs: &'a dyn FileSystem,
    /// Whether the preprocessor expands the includes.
    pub preprocess: bool,
    /// The classes of the include paths. With none, no `USING` is added and a
    /// wildcard stays.
    pub catalog: Option<&'a dyn ClassCatalog>,
}

/// A `USING` that stays although nothing seems to use it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Kept {
    pub using: String,
    pub why: String,
}

/// The result of organizing one file.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Organized {
    pub edits: Vec<RangeEdit>,
    pub removed: Vec<String>,
    pub added: Vec<String>,
    /// The `USING`s that stay for a doubt, each with its reason.
    pub kept: Vec<Kept>,
    /// Other things that the person should know: a class that was not added.
    pub notes: Vec<String>,
}

impl Organized {
    /// The title of the code action. It says what was kept for a doubt.
    pub fn title(&self) -> String {
        let mut reasons: Vec<&str> = self.kept.iter().map(|k| k.why.as_str()).collect();
        reasons.sort_unstable();
        reasons.dedup();
        match (self.kept.len(), reasons.as_slice()) {
            (0, _) => TITLE.to_string(),
            (n, [one]) => format!("{TITLE} (keeps {n} that may be needed: {one})"),
            (n, _) => format!("{TITLE} (keeps {n} that may be needed, for several reasons)"),
        }
    }

    /// One line for each fact that the log or the command line reports.
    pub fn messages(&self) -> Vec<String> {
        let kept = self
            .kept
            .iter()
            .map(|k| format!("kept `USING {}`: {}", k.using, k.why));
        kept.chain(self.notes.iter().cloned()).collect()
    }
}

/// What the lint run and the expansion say.
struct Analysis {
    /// The simple names that a `NEW` writes and that no class of the search
    /// paths declares.
    missing: Vec<String>,
    /// What the expansion writes.
    expanded: Scan,
    /// Why the includes and macros may hide a use.
    uncertain: Option<&'static str>,
    /// A branch that is not taken defines a macro: another set of definitions
    /// can take it and make the macro a class name.
    untaken_define: bool,
}

/// Whether a branch that the preprocessor did not take holds a `{&name}` or
/// `{1}`: another set of definitions can take the branch and fill the reference
/// with a class name.
fn untaken_reference(expanded: &ExpandedFile) -> bool {
    expanded.skipped_text().iter().any(|skipped| {
        expanded.skipped_text_of(skipped).is_some_and(|text| {
            text.match_indices('{').any(|(at, _)| {
                text[at + 1..]
                    .chars()
                    .next()
                    .is_some_and(|c| c == '&' || c.is_ascii_digit())
            })
        })
    })
}

/// Whether a branch that the preprocessor did not take holds a `&GLOBAL-DEFINE`
/// or a `&SCOPED-DEFINE` (the abbreviations too).
fn untaken_define(expanded: &ExpandedFile) -> bool {
    expanded.skipped_text().iter().any(|skipped| {
        expanded.skipped_text_of(skipped).is_some_and(|text| {
            text.match_indices('&').any(|(at, _)| {
                let word = &text.as_bytes()[at + 1..];
                ["glob", "scop"].iter().any(|prefix| {
                    word.len() >= 4 && word[..4].eq_ignore_ascii_case(prefix.as_bytes())
                })
            })
        })
    })
}

/// The routines of the expansion: those of the unit when it is the same text.
fn expansion_scopes(
    request: &OrganizeRequest<'_>,
    expanded: &ExpandedFile,
    tokens: &[oxabl_lexer::Token],
) -> Scopes {
    if request.unit.serves(expanded) {
        return Scopes::of_program(request.unit.program());
    }
    let program = Parser::new(tokens, &expanded.text)
        .without_comments()
        .parse_program();
    Scopes::of_program(&program)
}

/// Why the expansion may not show all the text that the compiler reads.
fn uncertainty(expanded: &ExpandedFile) -> Option<&'static str> {
    if expanded.lost_include_text() {
        Some("an include did not resolve or could not be read")
    } else if !expanded.skipped_includes().is_empty() {
        Some("an include in a branch that is not taken may use it")
    } else if untaken_reference(expanded) {
        Some("a branch that is not taken uses a preprocessor reference")
    } else if !expanded.preprocessor_diagnostics().is_empty()
        || !expanded.nested_preprocessor_diagnostics().is_empty()
    {
        Some("the preprocessor reported a problem")
    } else {
        None
    }
}

/// The lowercase simple names of the classes directly in `package` (written
/// with its last `.`).
fn package_names(listed: &ListedClasses, package: &str) -> HashSet<String> {
    listed
        .lists
        .iter()
        .flat_map(|list| list.iter())
        .filter_map(|class| {
            let head = class.name.get(..package.len())?;
            let rest = &class.name[package.len()..];
            (head.eq_ignore_ascii_case(package) && !rest.is_empty() && !rest.contains('.'))
                .then(|| rest.to_lowercase())
        })
        .collect()
}

/// Run the expansion and the lint of `request`, and scan the expansion for the
/// words in `wants`.
fn analyse(request: &OrganizeRequest<'_>, wants: &HashSet<String>) -> Result<Analysis, Refused> {
    let text = request.unit.text();
    // The judgement below asks the request's catalog whether its listing is
    // whole before it adds a `USING`, so the findings are kept here.
    let run = LintPipeline::new(request.config, request.fs)
        .with_preprocess(request.preprocess)
        .with_branch_tracking(true)
        .with_deferred_class_listing();
    let in_file = request.path.map(|path| run.with_file(path));
    let handle = in_file.as_ref().unwrap_or(&run);
    let outcome = catch_panic(|| {
        let expansion = handle.expand(text);
        let expanded = expansion
            .expanded()
            .ok_or_else(|| Refused::state("the preprocessor failed on the file"))?;
        let result = handle.collect(&expansion);
        if result.preprocessing_failed() {
            return Err(Refused::state("the preprocessor failed on the file"));
        }
        let tokens = tokenize(&expanded.text);
        let scopes = expansion_scopes(request, expanded, &tokens);
        let seen = scan(&expanded.text, &tokens, Filter::All, &scopes, wants);
        // With no expansion an include is a name only.
        let unexpanded = (expanded.is_identity() && seen.includes)
            .then_some("includes were not expanded, so oxabl cannot read them");
        Ok(Analysis {
            missing: missing_names(&result),
            uncertain: uncertainty(expanded).or(unexpanded),
            untaken_define: untaken_define(expanded),
            expanded: seen,
        })
    });
    match outcome {
        Ok(analysis) => analysis,
        Err(panic) => Err(Refused::defect(format!("the analysis failed: {panic}"))),
    }
}

/// The simple names of the classes that the findings of `result` want a `USING`
/// for, each once.
fn missing_names(result: &crate::LintResult) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    for found in result.all() {
        if found.diagnostic.span.file != ROOT_FILE_ID {
            continue;
        }
        for fix in &found.diagnostic.fixes {
            if let Some(Deferred::AddUsing { name }) = &fix.deferred
                && !names.contains(name)
            {
                names.push(name.clone());
            }
        }
    }
    names
}

/// What a `USING` is judged to be.
enum Verdict {
    Used,
    Unused,
    Keep(String),
}

/// What the judgement reads.
struct Judge<'a> {
    raw: &'a Scan,
    expanded: &'a Scan,
    own: &'a Scan,
    uncertain: Option<&'static str>,
    untaken_define: bool,
    listed: &'a ListedClasses,
    block: &'a Block,
    resolver: OnceCell<Resolver>,
}

/// What resolves a type name with no help of the wildcard `USING` that is
/// judged.
struct Resolver {
    /// The simple names of the explicit imports.
    explicit: HashSet<String>,
    /// The qualified names of every listed class.
    listed: HashSet<String>,
    /// Each wildcard with the place of its statement and the classes that the
    /// listing finds directly in its package.
    wildcards: Vec<(usize, HashSet<String>)>,
    /// The class that the file declares, in lower case.
    own: Option<String>,
}

impl Resolver {
    fn new(block: &Block, listed: &ListedClasses, own: Option<&str>) -> Self {
        let chunks = block.groups.iter().flatten();
        Resolver {
            explicit: chunks
                .clone()
                .filter(|c| !c.wildcard())
                .map(|c| c.simple().to_lowercase())
                .collect(),
            listed: listed
                .lists
                .iter()
                .flat_map(|list| list.iter())
                .map(|class| class.name.to_lowercase())
                .collect(),
            wildcards: chunks
                .filter(|c| c.wildcard())
                .map(|c| (c.stmt.0, package_names(listed, c.simple())))
                .collect(),
            own: own.map(str::to_lowercase),
        }
    }

    /// Whether `name` (lower case) is a class that the file reaches with no
    /// help of the wildcard whose statement is at `at`. The compiler gives an
    /// explicit import the name whatever the order, and a wildcard the name
    /// before the unnamed package and `Progress.Lang`; it looks neither in the
    /// package of the file nor at the simple name of the class the file
    /// declares. So an undotted name resolves through an explicit import or an
    /// earlier wildcard that lists it (the first match wins).
    fn resolves(&self, name: &str, at: usize) -> bool {
        if name.contains('.') {
            return self.listed.contains(name)
                || name.starts_with("progress.lang.")
                || self.own.as_deref() == Some(name);
        }
        self.explicit.contains(name)
            || self
                .wildcards
                .iter()
                .any(|(pos, names)| *pos < at && names.contains(name))
    }
}

impl Judge<'_> {
    /// The words that the file writes, in code and in strings, among `names`.
    fn written(&self, names: &HashSet<String>) -> (Option<String>, Option<String>) {
        let (mut code, mut string) = (None, None);
        for name in names {
            let at = |scan: &Scan| scan.hits.get(name).copied().unwrap_or(Hits::default());
            let (raw, expanded, own) = (at(self.raw), at(self.expanded), at(self.own));
            if raw.code > 0 || expanded.code > own.code {
                code.get_or_insert_with(|| name.clone());
            }
            if raw.string > 0 || expanded.string > own.string {
                string.get_or_insert_with(|| name.clone());
            }
        }
        (code, string)
    }

    fn doubt(&self) -> Option<String> {
        let dynamic = self.raw.dynamic.or(self.expanded.dynamic);
        let glued = self.raw.glued || self.expanded.glued;
        dynamic
            .or(self.uncertain)
            .or(glued.then_some("a name is made by a preprocessor reference"))
            .map(str::to_string)
    }

    /// A type name that the file writes and that only a wildcard can resolve, for
    /// all the listing knows: the wildcard at `at` may supply it.
    fn unresolved(&self, at: usize) -> Option<String> {
        let own = self
            .raw
            .types
            .own
            .as_deref()
            .or(self.expanded.types.own.as_deref());
        let resolver = self
            .resolver
            .get_or_init(|| Resolver::new(self.block, self.listed, own));
        [self.raw, self.expanded].iter().find_map(|scan| {
            let types = &scan.types;
            // A declared name hides a class only where its declaration is visible.
            let hidden = |name: &str, used| {
                types
                    .declared
                    .get(name)
                    .is_some_and(|scopes| scopes.iter().any(|&scope| hides(scope, used)))
            };
            let receivers = types
                .receivers
                .iter()
                .filter(|(name, scope)| name.contains('.') || !hidden(name, *scope))
                .map(|(name, _)| name);
            types
                .written
                .iter()
                .chain(receivers)
                .find(|name| !resolver.resolves(name, at))
                .cloned()
        })
    }

    fn judge(&self, chunk: &Chunk) -> Verdict {
        let wildcard = chunk.wildcard();
        if wildcard && chunk.from == UsingFrom::Assembly {
            return Verdict::Keep("oxabl cannot list the types of a .NET assembly".into());
        }
        let names: HashSet<String> = if wildcard {
            package_names(self.listed, chunk.simple())
        } else {
            HashSet::from([chunk.simple().to_lowercase()])
        };
        let (code, string) = self.written(&names);
        if code.is_some() {
            return Verdict::Used;
        }
        if wildcard && (!self.listed.complete || names.is_empty()) {
            let why = if names.is_empty() {
                "no class of the package is listed"
            } else {
                "the class listing is not complete"
            };
            return Verdict::Keep(why.into());
        }
        if wildcard && let Some(name) = self.unresolved(chunk.stmt.0) {
            return Verdict::Keep(format!(
                "`{name}` is written and no explicit import or earlier wildcard gives it"
            ));
        }
        if wildcard && self.untaken_define {
            return Verdict::Keep(
                "a branch that is not taken defines a macro that can name a class".into(),
            );
        }
        if let Some(word) = string {
            return Verdict::Keep(format!("`{word}` is written in a string"));
        }
        self.doubt().map_or(Verdict::Unused, Verdict::Keep)
    }
}

/// One line of the new block: its sort key and its text.
struct Line {
    key: (String, u8),
    text: String,
    wildcard: bool,
    /// The simple name of the class, in lower case.
    simple: String,
}

/// The `USING`s to add, as lines, and where the block starts when the file has
/// none.
#[derive(Default)]
struct Adds {
    lines: Vec<Line>,
    at: Option<usize>,
}

/// What the new block is.
struct Planned {
    edits: Vec<RangeEdit>,
    /// The imports that the block holds after the edits, to check them.
    keys: Vec<(String, u8)>,
}

fn line_of(text: &str, chunk: &Chunk) -> Line {
    Line {
        key: chunk.key(),
        text: text[chunk.start..chunk.end].to_string(),
        wildcard: chunk.wildcard(),
        simple: chunk.simple().to_lowercase(),
    }
}

/// Per group, the lines that stay: each import once, none that nothing uses.
/// Fills the removals and the reasons of `result`.
fn judged_lines(
    text: &str,
    block: &Block,
    judge: &Judge<'_>,
    result: &mut Organized,
) -> Vec<Vec<Line>> {
    let mut seen: HashSet<(String, u8)> = HashSet::new();
    let mut groups = Vec::new();
    for group in &block.groups {
        let mut kept = Vec::new();
        for chunk in group {
            if !seen.insert(chunk.key()) {
                result.removed.push(chunk.name.clone());
                continue;
            }
            match judge.judge(chunk) {
                Verdict::Unused => result.removed.push(chunk.name.clone()),
                Verdict::Keep(why) => {
                    result.kept.push(Kept {
                        using: chunk.name.clone(),
                        why,
                    });
                    kept.push(line_of(text, chunk));
                }
                Verdict::Used => kept.push(line_of(text, chunk)),
            }
        }
        groups.push(kept);
    }
    groups
}

/// The `USING`s that the findings ask for and one class resolves. A class that
/// cannot be added gets a note.
fn additions(
    request: &OrganizeRequest<'_>,
    analysis: &Analysis,
    kept: &[Vec<Line>],
    block: &Block,
    result: &mut Organized,
) -> Adds {
    let mut adds = Adds::default();
    if analysis.missing.is_empty() {
        return adds;
    }
    let why = match (request.catalog, analysis.uncertain) {
        (None, _) => Some("no class listing is available"),
        (_, Some(doubt)) => Some(doubt),
        _ => None,
    };
    if let Some(why) = why {
        let names = analysis.missing.join("`, `");
        result
            .notes
            .push(format!("no USING added for `{names}`: {why}"));
        return adds;
    }
    let text = request.unit.text();
    let catalog = request.catalog.unwrap_or(&NO_CLASSES);
    let entries = request.config.class_listing_paths_for(request.path, text);
    let lookup = UsingLookup {
        catalog,
        entries: &entries,
    };
    let case = keyword_case(request, block);
    // A wildcard that stays may hold the class as r-code that the listing lacks,
    // and an explicit import would win over it.
    let wildcard = kept.iter().flatten().find(|line| line.wildcard);
    let existing: HashSet<&(String, u8)> = kept.iter().flatten().map(|l| &l.key).collect();
    for name in &analysis.missing {
        if let Some(wildcard) = wildcard {
            result.notes.push(format!(
                "no USING added for `{name}`: the wildcard `{}` may supply it",
                wildcard.key.0
            ));
            continue;
        }
        let Some(edit) = using_for(text, name, lookup) else {
            let why = if catalog.classes(&entries).complete {
                "no single class has that name"
            } else {
                "the class listing is not complete"
            };
            result
                .notes
                .push(format!("no USING added for `{name}`: {why}"));
            continue;
        };
        let key = (edit.qualified.to_lowercase(), 0);
        if existing.contains(&key) || adds.lines.iter().any(|l| l.key == key) {
            continue;
        }
        if block.groups.is_empty() {
            if edit.text.starts_with(['\n', '\r']) {
                result.notes.push(format!(
                    "no USING added for `{name}`: oxabl cannot tell where it goes"
                ));
                continue;
            }
            adds.at.get_or_insert(edit.at as usize);
        }
        adds.lines.push(Line {
            key,
            text: format!("{} {}.", case.apply("USING"), edit.qualified),
            wildcard: false,
            simple: name.to_lowercase(),
        });
        result.added.push(edit.qualified);
    }
    adds
}

/// A catalog that lists nothing, for the code that needs one and has none.
struct NoClasses;

impl ClassCatalog for NoClasses {
    fn classes(&self, _entries: &[std::path::PathBuf]) -> ListedClasses {
        ListedClasses::default()
    }
}

static NO_CLASSES: NoClasses = NoClasses;

/// The case of the keyword of a new `USING`: the style's, and with `Preserve`
/// the case of the first `USING` of the file.
fn keyword_case(request: &OrganizeRequest<'_>, block: &Block) -> Case {
    let text = request.unit.text();
    let first = block
        .groups
        .first()
        .and_then(|group| group.first())
        .and_then(|chunk| text.get(chunk.stmt.0..chunk.stmt.0 + "USING".len()))
        .unwrap_or("");
    Case::of(
        request.config.style.keyword_case,
        first,
        text,
        &TokenStream::from_slice(&[]),
        0,
    )
}

/// Sort the runs of explicit imports that lie between wildcards. The compiler
/// takes the first import that gives a name: two wildcards, a wildcard and an
/// explicit import, and two explicit imports of one simple name can each give
/// the same class a different meaning in another order. So no wildcard moves,
/// no import crosses one, and a run in which two imports share a simple name
/// stays as written.
fn arrange(lines: &mut [Line]) {
    let mut start = 0;
    while start < lines.len() {
        if lines[start].wildcard {
            start += 1;
            continue;
        }
        let end = lines[start..]
            .iter()
            .position(|line| line.wildcard)
            .map_or(lines.len(), |n| start + n);
        let run = &mut lines[start..end];
        let names: HashSet<&str> = run.iter().map(|line| line.simple.as_str()).collect();
        if names.len() == run.len() {
            run.sort_by(|a, b| a.key.cmp(&b.key));
        }
        start = end;
    }
}

/// The edits that make each group the sorted lines that stay, and the new
/// block when the file has none. A group with no line is deleted with the blank
/// lines after it.
fn block_edits(text: &str, block: &Block, kept: Vec<Vec<Line>>, mut adds: Adds) -> Planned {
    let lb = line_break(text);
    let last = block.groups.len().checked_sub(1);
    let mut planned = Planned {
        edits: Vec::new(),
        keys: Vec::new(),
    };
    for (index, (group, mut lines)) in block.groups.iter().zip(kept).enumerate() {
        if Some(index) == last {
            lines.append(&mut adds.lines);
        }
        arrange(&mut lines);
        planned.keys.extend(lines.iter().map(|l| l.key.clone()));
        let (from, to, broken) = match (group.first(), group.last()) {
            (Some(first), Some(last)) => (first.start, last.next, last.next > last.end),
            _ => continue,
        };
        let new: Vec<&str> = lines.iter().map(|l| l.text.as_str()).collect();
        let mut new = new.join(lb);
        if broken {
            new.push_str(lb);
        }
        if lines.is_empty() {
            planned.edits.push(RangeEdit {
                start: from,
                end: after_blank_lines(text, to),
                new_text: String::new(),
            });
        } else if new != text[from..to] {
            planned.edits.push(RangeEdit {
                start: from,
                end: to,
                new_text: new,
            });
        }
    }
    if block.groups.is_empty()
        && let Some(at) = adds.at
    {
        arrange(&mut adds.lines);
        planned
            .keys
            .extend(adds.lines.iter().map(|l| l.key.clone()));
        let mut new: String = adds
            .lines
            .iter()
            .map(|l| l.text.as_str())
            .collect::<Vec<_>>()
            .join(lb);
        new.push_str(lb);
        planned.edits.push(RangeEdit {
            start: at,
            end: at,
            new_text: new,
        });
    }
    planned
}

/// The byte after the blank lines that start at `next`, the start of a line.
fn after_blank_lines(text: &str, next: usize) -> usize {
    let mut at = next;
    while let Some(n) = text[at..].find('\n') {
        if !text[at..at + n].trim().is_empty() {
            break;
        }
        at += n + 1;
    }
    at
}

/// The edits change nothing but the block: the other tokens are the same, and
/// the new text holds exactly the imports that were planned.
fn verify(
    text: &str,
    edits: &[RangeEdit],
    block: &Block,
    planned: Vec<(String, u8)>,
) -> Result<(), Refused> {
    if edits.is_empty() {
        return Ok(());
    }
    if !edits_touch_only_usings(text, edits, block) {
        return Err(Refused::defect(
            "the USING block edit would remove text that is not a USING",
        ));
    }
    let tes: Vec<TextEdit<'_>> = edits
        .iter()
        .map(|e| TextEdit {
            start: e.start,
            end: e.end,
            new_text: &e.new_text,
        })
        .collect();
    let after = apply_edits(text, &tes).filter(|_| edits_keep_tokens(text, &tes));
    let reread = after
        .as_deref()
        .map(|after| block::read(after, &tokenize(after)));
    let mut got: Vec<(String, u8)> = reread
        .iter()
        .flat_map(|b| b.groups.iter().flatten())
        .map(Chunk::key)
        .collect();
    got.sort();
    let mut expected = planned.clone();
    expected.sort();
    let ordered = reread
        .as_ref()
        .is_some_and(|reread| keeps_order(block, reread, &planned));
    if reread.is_some() && got == expected && ordered {
        Ok(())
    } else {
        Err(Refused::defect(
            "the USING block could not be rewritten without changing the code",
        ))
    }
}

type Key = (String, u8);

/// An import of a block with the number of wildcards before it.
#[derive(Debug, PartialEq, Eq)]
struct Placed {
    key: Key,
    wildcard: bool,
    /// The simple name in lower case.
    simple: String,
    wildcards_before: usize,
}

/// The imports of `block` that `keeps` says to count, each key once at its
/// first place, with the wildcards before each.
fn placed(block: &Block, keeps: impl Fn(&Key) -> bool) -> Vec<Placed> {
    let mut seen: HashSet<Key> = HashSet::new();
    let mut wildcards = 0;
    let mut out = Vec::new();
    for chunk in block.groups.iter().flatten() {
        let key = chunk.key();
        if !keeps(&key) || !seen.insert(key.clone()) {
            continue;
        }
        out.push(Placed {
            key,
            wildcard: chunk.wildcard(),
            simple: chunk.simple().to_lowercase(),
            wildcards_before: wildcards,
        });
        wildcards += usize::from(chunk.wildcard());
    }
    out
}

/// Whether the new block keeps what the compiler's first-match rule reads
/// (`docs/design/code-actions.md`, "The order"): the wildcards in their order,
/// the imports of one simple name in their order, and each import between the
/// same two wildcards. The original block is the reference, never the plan: a
/// plan that crosses a wildcard must fail here.
fn keeps_order(original: &Block, reread: &Block, planned: &[Key]) -> bool {
    let planned: HashSet<&Key> = planned.iter().collect();
    let before = placed(original, |key| planned.contains(key));
    let known: HashSet<Key> = original.groups.iter().flatten().map(Chunk::key).collect();
    // An import that the action adds is no part of the comparison.
    let after = placed(reread, |key| known.contains(key));
    let names = |list: &[Placed], wildcard: bool| -> Vec<(String, Key)> {
        list.iter()
            .filter(|p| p.wildcard == wildcard)
            .map(|p| (p.simple.clone(), p.key.clone()))
            .collect()
    };
    let by_name = |list: &[Placed], simple: &str| -> Vec<Key> {
        list.iter()
            .filter(|p| !p.wildcard && p.simple == simple)
            .map(|p| p.key.clone())
            .collect()
    };
    names(&before, true) == names(&after, true)
        && before.len() == after.len()
        && before.iter().filter(|p| !p.wildcard).all(|p| {
            by_name(&before, &p.simple) == by_name(&after, &p.simple)
                && after
                    .iter()
                    .any(|q| q.key == p.key && q.wildcards_before == p.wildcards_before)
        })
}

/// Organize the `USING` statements of the file in `request`.
pub fn organize_usings(request: &OrganizeRequest<'_>) -> Result<Organized, Refused> {
    let text = request.unit.text();
    if request
        .path
        .is_some_and(oxabl_workspace::is_include_fragment)
    {
        return Err(Refused::state(
            "an include file has no USING of its own to organize",
        ));
    }
    if !request.unit.program().errors.is_empty() {
        return Err(Refused::state("the file does not parse"));
    }
    let block = block::read(text, request.unit.tokens());
    let entries = request.config.class_listing_paths_for(request.path, text);
    let mut listed = request
        .catalog
        .map(|catalog| catalog.classes(&entries))
        .unwrap_or_default();
    listed.lists.push(builtin_listing());
    let own: Vec<Range<usize>> = block
        .groups
        .iter()
        .flatten()
        .map(|chunk| chunk.stmt.0..chunk.stmt.1)
        .collect();
    let wants = wanted_words(&block, &listed);
    let analysis = analyse(request, &wants)?;
    let tokens = request.unit.tokens();
    let scopes = Scopes::of_program(request.unit.program());
    let raw = scan(text, tokens, Filter::Skip(&own), &scopes, &wants);
    let own_scan = scan(text, tokens, Filter::Only(&own), &scopes, &wants);
    let judge = Judge {
        raw: &raw,
        expanded: &analysis.expanded,
        own: &own_scan,
        uncertain: analysis.uncertain,
        untaken_define: analysis.untaken_define,
        listed: &listed,
        block: &block,
        resolver: OnceCell::new(),
    };
    let mut result = Organized::default();
    if let Some(why) = block.stopped {
        result.notes.push(format!(
            "USING statements after this were left alone: {why}"
        ));
    }
    let kept = judged_lines(text, &block, &judge, &mut result);
    let adds = additions(request, &analysis, &kept, &block, &mut result);
    let planned = block_edits(text, &block, kept, adds);
    result.edits = planned.edits;
    verify(text, &result.edits, &block, planned.keys)?;
    Ok(result)
}

/// The words whose use the scans count: the simple names of the imports and the
/// classes of each package.
fn wanted_words(block: &Block, listed: &ListedClasses) -> HashSet<String> {
    let mut wants = HashSet::new();
    for chunk in block.groups.iter().flatten() {
        if chunk.wildcard() {
            wants.extend(package_names(listed, chunk.simple()));
        } else {
            wants.insert(chunk.simple().to_lowercase());
        }
    }
    wants
}

/// Whether each token that an edit replaces or deletes belongs to a `USING`
/// statement that was read. The comments and the blanks of the block may go.
fn edits_touch_only_usings(text: &str, edits: &[RangeEdit], block: &Block) -> bool {
    edits.iter().all(|edit| {
        let Some(old) = text.get(edit.start..edit.end) else {
            return false;
        };
        tokenize(old)
            .iter()
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
            .all(|t| {
                let at = edit.start + t.start as usize;
                block
                    .groups
                    .iter()
                    .flatten()
                    .any(|chunk| (chunk.stmt.0..chunk.stmt.1).contains(&at))
            })
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read(text: &str) -> Block {
        block::read(text, &tokenize(text))
    }

    fn key(name: &str) -> (String, u8) {
        (name.to_lowercase(), 0)
    }

    #[test]
    fn a_block_edit_that_keeps_the_planned_imports_passes() {
        let text = "USING a.B.\nUSING a.A.\nDISPLAY 1.\n";
        let edit = RangeEdit {
            start: 0,
            end: 22,
            new_text: "USING a.A.\nUSING a.B.\n".into(),
        };
        let block = read(text);
        assert!(verify(text, &[edit], &block, vec![key("a.A"), key("a.B")]).is_ok());
    }

    #[test]
    fn an_edit_that_deletes_code_is_refused() {
        let text = "USING a.B.\nDISPLAY 1.\n";
        let edit = RangeEdit {
            start: 0,
            end: 22,
            new_text: String::new(),
        };
        let block = read(text);
        let refused = verify(text, &[edit], &block, Vec::new()).unwrap_err();
        assert!(refused.defect, "{refused}");
    }

    #[test]
    fn an_edit_that_writes_another_import_than_planned_is_refused() {
        let text = "USING a.B.\nDISPLAY 1.\n";
        let edit = RangeEdit {
            start: 0,
            end: 11,
            new_text: "USING a.C.\n".into(),
        };
        let block = read(text);
        assert!(verify(text, &[edit], &block, vec![key("a.B")]).is_err());
    }

    /// The edit that replaces the whole block of `text` (all `USING` lines).
    fn rewrite(text: &str, new: &str) -> RangeEdit {
        let end = text.rfind("USING").unwrap();
        let end = end + text[end..].find('\n').unwrap() + 1;
        RangeEdit {
            start: 0,
            end,
            new_text: new.to_string(),
        }
    }

    fn planned(text: &str) -> Vec<(String, u8)> {
        read(text).groups.iter().flatten().map(Chunk::key).collect()
    }

    #[test]
    fn a_plan_that_moves_a_wildcard_is_refused() {
        let text = "USING x.*.\nUSING y.*.\nDISPLAY 1.\n";
        let new = "USING y.*.\nUSING x.*.\n";
        let swapped = planned(new);
        let refused = verify(text, &[rewrite(text, new)], &read(text), swapped).unwrap_err();
        assert!(refused.defect, "{refused}");
    }

    #[test]
    fn a_plan_that_crosses_a_wildcard_is_refused() {
        let text = "USING b.B.\nUSING w.*.\nUSING a.A.\nDISPLAY 1.\n";
        let new = "USING a.A.\nUSING b.B.\nUSING w.*.\n";
        let all = planned(new);
        assert!(verify(text, &[rewrite(text, new)], &read(text), all).is_err());
    }

    #[test]
    fn a_plan_that_swaps_imports_of_one_simple_name_is_refused() {
        let text = "USING p.List.\nUSING q.List.\nDISPLAY 1.\n";
        let new = "USING q.List.\nUSING p.List.\n";
        let all = planned(new);
        assert!(verify(text, &[rewrite(text, new)], &read(text), all).is_err());
    }

    #[test]
    fn a_plan_that_sorts_a_run_between_wildcards_and_adds_an_import_passes() {
        let text = "USING b.B.\nUSING a.A.\nUSING w.*.\nUSING d.D.\nDISPLAY 1.\n";
        let new = "USING a.A.\nUSING b.B.\nUSING w.*.\nUSING c.C.\nUSING d.D.\n";
        let all = planned(new);
        assert!(verify(text, &[rewrite(text, new)], &read(text), all).is_ok());
    }

    #[test]
    fn a_wildcard_that_goes_may_let_the_runs_around_it_sort() {
        let text = "USING b.B.\nUSING w.*.\nUSING a.A.\nDISPLAY 1.\n";
        let new = "USING a.A.\nUSING b.B.\n";
        let all = planned(new);
        assert!(verify(text, &[rewrite(text, new)], &read(text), all).is_ok());
    }
}
