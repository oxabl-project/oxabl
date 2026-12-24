//! One file as the model reads it: its text as written or expanded, the tree of
//! that text, and the way back from an offset in it to a file and a line.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_ast::Span;
use oxabl_common::{FileId, SourceMap};
use oxabl_index::IncludeContext;
use oxabl_lexer::{Kind, Token, tokenize};
use oxabl_parser::{Parser, Program};
use oxabl_preprocessor::{ElidedKind, PreprocessedFile, Preprocessor, SpanNode};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::model::Place;
use crate::paths::Paths;

const ROOT_FILE: FileId = FileId::new(1);

/// A stretch of the view text that one file holds.
struct Segment {
    start: u32,
    len: u32,
    file: FileId,
    source_start: u32,
}

/// The text that one reference or include put into the view.
struct Splice {
    start: u32,
    end: u32,
    /// The include file; `None` for a `{&name}` or `{N}` value.
    path: Option<PathBuf>,
}

/// A reference that expanded to no text.
struct Elided {
    /// Where it stood in the view; `None` when no text is next to it.
    at: Option<u32>,
    is_include: bool,
    is_defined: bool,
}

struct SourceFile {
    name: String,
    text: Arc<str>,
    lines: SourceMap,
}

pub(crate) struct View {
    pub text: Arc<str>,
    pub tokens: Vec<Token>,
    pub program: Program,
    /// Empty when the view is the text as written.
    segments: Vec<Segment>,
    splices: Vec<Splice>,
    elided: Vec<Elided>,
    files: FxHashMap<FileId, SourceFile>,
    /// Each include of this expansion as (the file that names it, the file).
    pub includes: Vec<(PathBuf, PathBuf)>,
    /// The expansion failed as a whole, so the view is the text as written.
    pub not_expanded: bool,
}

impl View {
    /// Read the file at `path` with the text `source`.
    pub fn read(
        path: &Path,
        source: &Arc<str>,
        includes: &IncludeContext<'_>,
        paths: &Paths,
    ) -> View {
        let tokens = tokenize(source);
        if !has_reference(&tokens, source) {
            return View::as_written(path, source, tokens, paths);
        }
        let search = includes.paths_for(path, source);
        let processed = Preprocessor::new(includes.fs, &search)
            .with_predefined(includes.predefined)
            .with_define_record(true)
            .process(ROOT_FILE, source);
        match processed {
            Ok(processed) => View::expanded(path, source, &processed, paths),
            Err(_) => View {
                not_expanded: true,
                ..View::as_written(path, source, tokens, paths)
            },
        }
    }

    fn as_written(path: &Path, source: &Arc<str>, tokens: Vec<Token>, paths: &Paths) -> View {
        let program = Parser::new(&tokens, source).parse_program();
        let mut files = FxHashMap::default();
        files.insert(ROOT_FILE, source_file(paths.relative(path), source));
        View {
            text: Arc::clone(source),
            tokens,
            program,
            segments: Vec::new(),
            splices: Vec::new(),
            elided: Vec::new(),
            files,
            includes: Vec::new(),
            not_expanded: false,
        }
    }

    fn expanded(
        path: &Path,
        source: &Arc<str>,
        processed: &PreprocessedFile,
        paths: &Paths,
    ) -> View {
        let text: Arc<str> = processed.to_text().into();
        let tokens = tokenize(&text);
        let program = Parser::new(&tokens, &text).parse_program();
        let mut walk = Walk {
            file_paths: FxHashMap::default(),
            root: path,
            at: 0,
            segments: Vec::new(),
            splices: Vec::new(),
            includes: Vec::new(),
        };
        walk.nodes(&processed.tree, path);
        let mut files = FxHashMap::default();
        files.insert(ROOT_FILE, source_file(paths.relative(path), source));
        for (id, file) in &walk.file_paths {
            if let Some(text) = processed.source(*id) {
                files.insert(*id, source_file(paths.relative(file), text));
            }
        }
        let elided = elided(processed, &walk.segments);
        View {
            text,
            tokens,
            program,
            segments: walk.segments,
            splices: walk.splices,
            elided,
            files,
            includes: walk.includes,
            not_expanded: false,
        }
    }

    /// The file and offset that hold the byte at `offset` of the view.
    fn source_of(&self, offset: u32) -> (FileId, u32) {
        if self.segments.is_empty() {
            return (ROOT_FILE, offset);
        }
        let after = self.segments.partition_point(|s| s.start <= offset);
        match self.segments.get(after.saturating_sub(1)) {
            Some(s) => (s.file, s.source_start + (offset - s.start).min(s.len)),
            None => (ROOT_FILE, 0),
        }
    }

    pub fn place(&self, offset: u32) -> Place {
        let (file, at) = self.source_of(offset);
        // A value of `{&name}` has no file of its own: the place is where the
        // text around it is.
        let (file, at) = match self.files.contains_key(&file) {
            true => (file, at),
            false => self.before_splice(offset),
        };
        let source = &self.files[&file];
        let mut at = (at as usize).min(source.text.len());
        while !source.text.is_char_boundary(at) {
            at -= 1;
        }
        let (line, byte_column) = source.lines.lookup(at);
        let line_start = at + 1 - byte_column;
        let column = source.text[line_start..at].chars().count() + 1;
        Place {
            file: source.name.clone(),
            line: u32::try_from(line).unwrap_or(u32::MAX),
            column: u32::try_from(column).unwrap_or(u32::MAX),
        }
    }

    /// The last place before `offset` that a file holds.
    fn before_splice(&self, offset: u32) -> (FileId, u32) {
        let after = self.segments.partition_point(|s| s.start <= offset);
        self.segments[..after]
            .iter()
            .rev()
            .find(|s| self.files.contains_key(&s.file))
            .map_or((ROOT_FILE, 0), |s| (s.file, s.source_start + s.len))
    }

    /// Whether a part of `span`, but not all of it, came from a reference or an
    /// include.
    pub fn is_built_from_reference(&self, span: Span) -> bool {
        self.splices.iter().any(|s| {
            let overlaps = s.start < span.end && span.start < s.end;
            // An include that holds all of `span` wrote it as it stands. One
            // that is no longer than `span` is a part of a declaration.
            let holds = s.path.is_some()
                && s.start <= span.start
                && s.end >= span.end
                && (s.start, s.end) != (span.start, span.end);
            overlaps && !holds && !self.only_modifiers(s.start, s.end)
        })
    }

    /// The last token that starts before `at` and the first that does not,
    /// comments left out.
    fn around(&self, at: u32) -> (Option<&Token>, Option<&Token>) {
        let next = self.tokens.partition_point(|t| t.start < at);
        let code = |t: &&Token| t.kind != Kind::Comment;
        (
            self.tokens[..next].iter().rev().find(code),
            self.tokens[next..].iter().find(code),
        )
    }

    /// Whether the tokens that start in `start..end` are modifier words and at
    /// least one: the text gives no name, type or parameter. A value that is
    /// glued to the text before it starts no token.
    fn only_modifiers(&self, start: u32, end: u32) -> bool {
        let from = self.tokens.partition_point(|t| t.start < start);
        let mut inside = self.tokens[from..]
            .iter()
            .take_while(|t| t.start < end && t.kind != Kind::Eof)
            .peekable();
        inside.peek().is_some() && inside.all(|t| is_modifier(t.kind))
    }

    /// Whether the reference that stood at `at` was before a modifier word, on
    /// its own: it could only give more of them.
    fn in_modifier_position(&self, at: u32) -> bool {
        let (before, after) = self.around(at);
        before.is_none_or(|t| t.end <= at)
            && after.is_some_and(|t| t.start > at && is_modifier(t.kind))
    }

    /// Whether the text that stood at `at` could be a whole declaration: a
    /// statement can start there, and what follows is not part of it.
    fn can_hold_declaration(&self, at: u32) -> bool {
        let (before, after) = self.around(at);
        if before.is_some_and(|t| t.end > at || !matches!(t.kind, Kind::Period | Kind::Colon)) {
            return false;
        }
        match after {
            None => true,
            Some(t) if matches!(t.kind, Kind::Period | Kind::Eof | Kind::Define) => true,
            Some(t) => {
                let between = self.text.get(at as usize..t.start as usize);
                t.kind != Kind::StringLiteral && between.is_some_and(|text| text.contains('\n'))
            }
        }
    }

    /// The include files whose text is in the view, with where each starts.
    pub fn included(&self) -> impl Iterator<Item = (u32, &Path)> {
        self.splices
            .iter()
            .filter_map(|s| Some((s.start, s.path.as_deref()?)))
    }

    /// Whether a `{...}` in `span` expanded to nothing: (some include, some
    /// name with a definition, some name with none).
    pub fn elided_in(&self, span: Span) -> (bool, bool, bool) {
        let mut found = (false, false, false);
        for e in &self.elided {
            let inside = e.at.is_some_and(|at| {
                at > span.start && at < span.end && (e.is_include || !self.in_modifier_position(at))
            });
            if inside {
                found.0 |= e.is_include;
                found.1 |= !e.is_include && e.is_defined;
                found.2 |= !e.is_include && !e.is_defined;
            }
        }
        found
    }

    /// Whether a `{...}` outside every range of `bodies` expanded to nothing:
    /// (an include, a name with no definition that could be a declaration).
    /// One with no known position counts, since it may be anywhere.
    pub fn elided_outside(&self, bodies: &[Span]) -> (bool, bool) {
        let mut found = (false, false);
        for e in &self.elided {
            let inside =
                e.at.is_some_and(|at| bodies.iter().any(|b| at > b.start && at < b.end));
            if !inside {
                found.0 |= e.is_include;
                found.1 |= !e.is_include
                    && !e.is_defined
                    && e.at.is_none_or(|at| self.can_hold_declaration(at));
            }
        }
        found
    }

    /// Whether the text that a file holds between the two ends of `span` has
    /// an `&IF`.
    pub fn has_condition(&self, span: Span) -> bool {
        if self.segments.is_empty() || span.end <= span.start {
            return false;
        }
        let (first, from) = self.source_of(span.start);
        let (last, to) = self.source_of(span.end - 1);
        if first != last {
            return false;
        }
        let Some(source) = self.files.get(&first) else {
            return false;
        };
        let range = source.text.get(from as usize..to as usize);
        range.is_some_and(|text| tokenize(text).iter().any(|t| t.kind == Kind::PreprocIf))
    }

    /// The tokens of the view that start in `span`.
    pub fn tokens_in(&self, span: Span) -> impl Iterator<Item = &Token> {
        let from = self.tokens.partition_point(|t| t.start < span.start);
        self.tokens[from..]
            .iter()
            .take_while(move |t| t.start < span.end && t.kind != Kind::Eof)
            .filter(|t| t.kind != Kind::Comment)
    }
}

/// A word of a definition that is no name, type or parameter of it: a modifier,
/// or the kind of the object.
fn is_modifier(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Define
            | Kind::Variable
            | Kind::New
            | Kind::Global
            | Kind::Shared
            | Kind::Public
            | Kind::Private
            | Kind::Protected
            | Kind::PackagePrivate
            | Kind::PackageProtected
            | Kind::KwStatic
            | Kind::Serializable
            | Kind::NonSerializable
            | Kind::Abstract
            | Kind::Override
            | Kind::Final
            | Kind::TempTable
            | Kind::WorkTable
            | Kind::Buffer
            | Kind::Dataset
            | Kind::DataSource
            | Kind::Stream
            | Kind::Query
    )
}

fn source_file(name: String, text: &Arc<str>) -> SourceFile {
    SourceFile {
        name,
        text: Arc::clone(text),
        lines: SourceMap::new(text),
    }
}

/// Whether a `{...}` that the preprocessor expands stands in the text.
fn has_reference(tokens: &[Token], source: &str) -> bool {
    tokens.iter().any(|t| {
        let text = t.slice(source);
        text.starts_with('{')
            || (t.kind == Kind::StringLiteral
                && oxabl_preprocessor::string_references(text).next().is_some())
            || matches!(
                t.kind,
                Kind::PreprocIf | Kind::PreprocGlobalDefine | Kind::PreprocScopedDefine
            )
    })
}

struct Walk<'a> {
    file_paths: FxHashMap<FileId, PathBuf>,
    root: &'a Path,
    at: u32,
    segments: Vec<Segment>,
    splices: Vec<Splice>,
    includes: Vec<(PathBuf, PathBuf)>,
}

impl Walk<'_> {
    /// Recursion is bounded by the preprocessor's include depth.
    fn nodes(&mut self, nodes: &[SpanNode], parent: &Path) {
        for node in nodes {
            match node {
                SpanNode::Chunk { file, start, end } => {
                    self.segments.push(Segment {
                        start: self.at,
                        len: end - start,
                        file: *file,
                        source_start: *start,
                    });
                    self.at += end - start;
                }
                SpanNode::Include {
                    site,
                    path,
                    children,
                } => {
                    let from = self.at;
                    let next_parent = match path {
                        Some(path) => {
                            // Its own chunks give the id of its text.
                            for child in children {
                                if let SpanNode::Chunk { file, .. } = child {
                                    self.file_paths.insert(*file, path.clone());
                                }
                            }
                            let written_by = match self.file_paths.get(&site.file) {
                                Some(path) => path.clone(),
                                None if site.file == ROOT_FILE => self.root.to_path_buf(),
                                None => parent.to_path_buf(),
                            };
                            self.includes.push((written_by, path.clone()));
                            path.as_path()
                        }
                        None => parent,
                    };
                    self.nodes(children, next_parent);
                    self.splices.push(Splice {
                        start: from,
                        end: self.at,
                        path: path.clone(),
                    });
                }
            }
        }
    }
}

/// Each reference that expanded to nothing, with where it stood in the view.
fn elided(processed: &PreprocessedFile, segments: &[Segment]) -> Vec<Elided> {
    if processed.elided.is_empty() {
        return Vec::new();
    }
    let mut ends = FxHashMap::default();
    let mut starts = FxHashMap::default();
    for s in segments {
        starts.insert((s.file, s.source_start), s.start);
        ends.insert((s.file, s.source_start + s.len), s.start + s.len);
    }
    let defined: FxHashSet<String> = processed
        .defines
        .iter()
        .map(|d| d.name.to_ascii_lowercase())
        .collect();
    processed
        .elided
        .iter()
        .map(|e| {
            let at = ends
                .get(&(e.site.file, e.site.span.start))
                .or_else(|| starts.get(&(e.site.file, e.site.span.end)))
                .copied();
            let written = processed
                .source(e.site.file)
                .and_then(|text| text.get(e.site.span.start as usize..e.site.span.end as usize));
            let name = written
                .and_then(|w| w.strip_prefix("{&"))
                .and_then(|w| w.strip_suffix('}'));
            Elided {
                at,
                is_include: e.kind == ElidedKind::Include,
                is_defined: name.is_some_and(|n| defined.contains(&n.trim().to_ascii_lowercase())),
            }
        })
        .collect()
}
